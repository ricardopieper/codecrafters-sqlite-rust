mod parser;

use anyhow::{Result, bail};
use nom::HexDisplay;
use nom_language::error::convert_error;
use std::cell;
use std::fs::File;
use std::io::Read;
use std::ops::{Add, Index};
use std::os::unix::fs::FileExt;
use std::slice::IterMut;

use crate::Value::Boolean;
use crate::parser::{AstSQL, TableLayout, unwrap_or_print_error};
use crate::parser::{SQLExpr, parse_sql_create_table};
use crate::parser::{parse_sql_expr, parse_sql_select};

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
enum PageType {
    InteriorIndexBTree,
    InteriorTableBTree,
    LeafIndexBTree,
    LeafTableBTree,
}

impl PageType {
    fn new(raw: u8) -> PageType {
        match raw {
            0x02 => PageType::InteriorIndexBTree,
            0x05 => PageType::InteriorTableBTree,
            0x0A => PageType::LeafIndexBTree,
            0x0D => PageType::LeafTableBTree,
            _ => panic!("Invalid page type raw: {raw}"),
        }
    }
}

struct Page {
    header: PageHeader,
    db_header: DbHeader,
    bytes: Vec<u8>,
}

impl Page {
    fn new(header: PageHeader, db_header: DbHeader, bytes: Vec<u8>) -> Self {
        Page {
            header,
            db_header,
            bytes,
        }
    }

    fn read_varint(&self, at: PageOffset) -> (Varint, BytesRead) {
        Varint::parse(&self.bytes, at)
    }

    fn parse_page(&self) -> ParsedPage {
        fn read_cell_pointers(
            start_of_cell_ptr_arr: &[u8],
            num_cells: NumberOfCells,
        ) -> Vec<PageOffset> {
            let mut cell_ptrs = vec![];
            for i in 0..num_cells.0 {
                let offset = (i * 2) as usize;
                cell_ptrs.push(PageOffset(u16::from_be_bytes([
                    start_of_cell_ptr_arr[0 + offset],
                    start_of_cell_ptr_arr[1 + offset],
                ])));
            }
            cell_ptrs
        }
        let ptrs = read_cell_pointers(
            &self[self.header.cell_pointer_array_ptr..],
            self.header.number_of_cells,
        );
        //println!("{:?}", self.header);
        let cell_data;
        if self.header.page_type == PageType::LeafTableBTree {
            let mut cells = vec![];

            for offset in ptrs.iter() {
                let (payload_size, read_bytes) = self.read_varint(*offset);
                let rowid_offset = offset + read_bytes;
                let (rowid, read_bytes_after_rowid) = self.read_varint(rowid_offset);

                let usable_page_size =
                    self.db_header.page_size - self.db_header.reserved_space_in_pages as u16;
                let mut bytes_not_overflown = payload_size.0 as u16;
                //this is the entire magic described in the docs - idk what this means yet.
                let x = usable_page_size - 35;
                if payload_size.0 as u16 > x {
                    let m = ((usable_page_size - 12) * 32 / 255) - 23;
                    let k = m + ((payload_size.0 as u16 - m) % (usable_page_size - 4));
                    bytes_not_overflown = if k <= x || k <= m { k } else { m }
                }
                if bytes_not_overflown != payload_size.0 as u16 {
                    panic!("Page cell overflows - unsupported");
                }

                let payload_begin = rowid_offset + read_bytes_after_rowid;
                let (header_size_in_bytes, header_size_bytes_read) =
                    self.read_varint(payload_begin);

                let mut current_record_column_type = payload_begin + header_size_bytes_read;

                let mut cell_types = vec![];
                loop {
                    //would read past the header
                    if current_record_column_type.0
                        >= (payload_begin.0 + header_size_in_bytes.0 as u16) as u16
                    {
                        break;
                    }
                    let (cell_type, read) = self.read_varint(current_record_column_type);
                    current_record_column_type = current_record_column_type + read;

                    let parsed = CellType::parse(cell_type.0);
                    cell_types.push(parsed);
                }
                let mut current_cell_content_offset = current_record_column_type;

                let mut cell_values = vec![];
                for ty in cell_types {
                    let read_size = ty.size();

                    cell_values.push(CellValuePointer {
                        cell_type: ty,
                        positioned_at: current_cell_content_offset,
                    });
                    current_cell_content_offset =
                        PageOffset(current_cell_content_offset.0 + read_size as u16);
                }
                cells.push(TableBTreeLeafCell {
                    offset: *offset,
                    amount_stored_inline: payload_size.0 as u16,
                    overflows: false,
                    values: cell_values,
                    rowid,
                });
            }
            cell_data = CellLayouts::TableBTreeLeaf(cells);
        } else if self.header.page_type == PageType::InteriorTableBTree {
            let mut cells = vec![];

            for offset in ptrs.iter() {
                let left_child_ptr = u32::from_be_bytes(
                    self.bytes[offset.0 as usize..(offset.0 + 4) as usize]
                        .try_into()
                        .unwrap(),
                );
                let (key, _) = self.read_varint(offset + 4);
                cells.push(TableBTreeInteriorCell {
                    left_child_ptr,
                    key,
                })
            }
            cell_data = CellLayouts::TableBTreeInterior(cells);
        } else {
            panic!("Invalid page type: {:?}", self.header.page_type)
        }
        ParsedPage {
            db_header: self.db_header,
            header: self.header,
            cells: cell_data,
        }
    }
}

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct CellValuePointer {
    cell_type: CellType,
    positioned_at: PageOffset,
}

impl CellValuePointer {
    fn read(&self, page: &Page) -> (CellValue, BytesRead) {
        self.cell_type.parse_value(page, self.positioned_at)
    }
}

#[derive(Debug, Clone)]
struct TableBTreeLeafCell {
    offset: PageOffset,
    overflows: bool,
    amount_stored_inline: u16,
    values: Vec<CellValuePointer>,
    rowid: Varint,
}

#[derive(Debug, Clone)]
struct TableBTreeInteriorCell {
    left_child_ptr: u32, //Page
    key: Varint,
}

#[derive(Debug, Clone)]
pub enum CellLayouts {
    TableBTreeLeaf(Vec<TableBTreeLeafCell>),
    TableBTreeInterior(Vec<TableBTreeInteriorCell>),
}

#[derive(Debug, Clone)]
struct ParsedPage {
    header: PageHeader,
    db_header: DbHeader,
    cells: CellLayouts,
}

impl Index<PageOffset> for Page {
    type Output = u8;

    fn index(&self, index: PageOffset) -> &Self::Output {
        &self.bytes[index.0 as usize]
    }
}

impl Index<std::ops::RangeFrom<PageOffset>> for Page {
    type Output = [u8];
    fn index(&self, range: std::ops::RangeFrom<PageOffset>) -> &Self::Output {
        &self.bytes[range.start.0 as usize..]
    }
}

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct FirstFreeblockOffset(u16);

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct NumberOfCells(u16);

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct FragmentedFreeBytes(u8);

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct StartOfCellContentArea(u16);

impl StartOfCellContentArea {
    fn get_offset(&self) -> u32 {
        return if self.0 == 0 { 65536u32 } else { self.0 as u32 };
    }
}

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct Pointer(u32);

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct PageHeader {
    page_number: u32,
    page_type: PageType,
    first_freeblock: FirstFreeblockOffset,
    number_of_cells: NumberOfCells,
    cell_content_start: StartOfCellContentArea,
    fragmented_free_bytes: FragmentedFreeBytes,
    rightmost_ptr: Option<Pointer>,
    cell_pointer_array_ptr: PageOffset,
}

impl PageHeader {
    //Returns an offset to the start of the cell pointer array
    pub fn new(page: &[u8], contains_db_header: bool, page_num: u32) -> PageHeader {
        let page_type = PageType::new(page[0]);
        PageHeader {
            page_number: page_num,
            page_type: page_type,
            first_freeblock: FirstFreeblockOffset(u16::from_be_bytes([page[1], page[2]])),
            number_of_cells: NumberOfCells(u16::from_be_bytes([page[3], page[4]])),
            cell_content_start: StartOfCellContentArea(u16::from_be_bytes([page[5], page[6]])),
            fragmented_free_bytes: FragmentedFreeBytes(page[7]),
            rightmost_ptr: match page_type {
                PageType::InteriorTableBTree | PageType::InteriorIndexBTree => {
                    Some(Pointer(u32::from_be_bytes([
                        page[8], page[9], page[10], page[11],
                    ])))
                }
                _ => None,
            },
            cell_pointer_array_ptr: PageOffset(
                (match page_type {
                    //in these cases there is some extra data there, consult docs
                    PageType::InteriorTableBTree | PageType::InteriorIndexBTree => 12,
                    _ => 8,
                }) + (if contains_db_header { 100 } else { 0 }), //skip the db header
            ),
        }
    }
}

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct PageOffset(u16);

impl Add<BytesRead> for PageOffset {
    type Output = PageOffset;

    fn add(self, rhs: BytesRead) -> Self::Output {
        PageOffset(self.0 + rhs.0)
    }
}

impl Add<&BytesRead> for PageOffset {
    type Output = PageOffset;

    fn add(self, rhs: &BytesRead) -> Self::Output {
        PageOffset(self.0 + rhs.0)
    }
}

impl Add<&BytesRead> for &PageOffset {
    type Output = PageOffset;

    fn add(self, rhs: &BytesRead) -> Self::Output {
        PageOffset(self.0 + rhs.0)
    }
}

impl Add<BytesRead> for &PageOffset {
    type Output = PageOffset;

    fn add(self, rhs: BytesRead) -> Self::Output {
        PageOffset(self.0 + rhs.0)
    }
}

impl Add<u64> for &PageOffset {
    type Output = PageOffset;

    fn add(self, rhs: u64) -> Self::Output {
        PageOffset(self.0 + rhs as u16)
    }
}

impl Add<&u64> for &PageOffset {
    type Output = PageOffset;

    fn add(self, rhs: &u64) -> Self::Output {
        PageOffset(self.0 + *rhs as u16)
    }
}

#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct BytesRead(u16);

// varint is between 1 and 9 bytes in length.
// The varint consists of either zero or more bytes which have the high-order bit set
// followed by a single byte with the high-order bit clear, or nine bytes, whichever is shorter.
// The lower seven bits of each of the first eight bytes and all 8 bits of the ninth byte are
// used to reconstruct the 64-bit twos-complement integer.
// Varints are big-endian: bits taken from the earlier byte of the varint are more significant
// than bits taken from the later bytes.
#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
struct Varint(i64);

impl Varint {
    pub fn parse(page_bytes: &[u8], offset: PageOffset) -> (Varint, BytesRead) {
        let highest_bit_mask = 0b10000000u8;
        let mut acc = 0u64;
        let mut last_c = 0;
        for (c, byte) in (page_bytes[offset.0 as usize..]).iter().enumerate() {
            if c >= 9 {
                //9th byte accepted, 10th+ byte ignored
                break;
            };
            last_c = c;

            //false if not 9th byte
            let is_9th_byte = (c == 8) as u8;

            acc <<= 7 + is_9th_byte;
            //if is 9th byte, we dont clean the first bit (mask = 0b11111111)
            //if is not 9th byte, we clean the first bit  (mask = 0b01111111)
            let last_bit_mask = 0xff >> (is_9th_byte ^ 1);
            acc |= *byte as u64 & last_bit_mask as u64;

            if *byte & highest_bit_mask == 0 {
                //on the 9th byte this is not a continuation bit anymore, but from 1st to 8th it is.
                //turns out this just works.
                break;
            }
        }
        (Varint(acc as i64), BytesRead(last_c as u16 + 1))
    }
}
#[derive(Debug, Clone, Copy, Ord, PartialOrd, Eq, PartialEq)]
enum CellType {
    Null,
    Int(u8),
    Float64,
    BooleanFalse,
    BooleanTrue,
    Reserved,
    Blob(u32),
    String(u32),
}

impl CellType {
    fn parse(n: i64) -> Self {
        match n {
            0 => CellType::Null,
            1 => CellType::Int(1),
            2 => CellType::Int(2),
            3 => CellType::Int(3),
            4 => CellType::Int(4),
            5 => CellType::Int(6),
            6 => CellType::Int(8),
            7 => CellType::Float64,
            8 => CellType::BooleanFalse,
            9 => CellType::BooleanTrue,
            10 | 11 => CellType::Reserved,
            n if n % 2 == 0 => CellType::Blob((n as u32 - 12) / 2 as u32),
            n if n % 2 != 0 => CellType::String((n as u32 - 13) / 2 as u32),
            _ => unreachable!(),
        }
    }

    fn size(&self) -> usize {
        match self {
            CellType::Null => 0,
            CellType::Int(bytes) => *bytes as usize,
            CellType::Float64 => 8,
            CellType::BooleanFalse => 0,
            CellType::BooleanTrue => 0,
            CellType::Reserved => panic!("Reserved unsupported"),
            CellType::Blob(bytes) => *bytes as usize,
            CellType::String(bytes) => *bytes as usize,
        }
    }

    fn parse_value(&self, page: &Page, offset: PageOffset) -> (CellValue, BytesRead) {
        let page_at = &page[offset..];
        //let bytes: [u8; 2] = page_at.try_into().unwrap();
        match self {
            CellType::Null => (CellValue::Null, BytesRead(0)),
            CellType::Int(bytes) => match bytes {
                1 => (CellValue::Int(page_at[0] as i64), BytesRead(1)),
                2 => (
                    CellValue::Int(i16::from_be_bytes([page_at[0], page_at[1]]) as i64),
                    BytesRead(2),
                ),
                3 => (
                    CellValue::Int(
                        i32::from_be_bytes([0, page_at[0], page_at[1], page_at[2]]) as i64
                    ),
                    BytesRead(3),
                ),
                4 => (
                    CellValue::Int(i32::from_be_bytes([
                        page_at[0], page_at[1], page_at[2], page_at[3],
                    ]) as i64),
                    BytesRead(4),
                ),
                6 => (
                    CellValue::Int(i64::from_be_bytes([
                        0, 0, page_at[0], page_at[1], page_at[2], page_at[3], page_at[4],
                        page_at[5],
                    ])),
                    BytesRead(6),
                ),
                8 => (
                    CellValue::Int(i64::from_be_bytes([
                        page_at[0], page_at[1], page_at[2], page_at[3], page_at[4], page_at[5],
                        page_at[6], page_at[7],
                    ])),
                    BytesRead(8),
                ),
                _ => unreachable!(),
            },
            CellType::Float64 => (
                CellValue::Float64(f64::from_be_bytes(page_at.try_into().unwrap())),
                BytesRead(8),
            ),
            CellType::BooleanFalse => (CellValue::Boolean(false), BytesRead(0)),
            CellType::BooleanTrue => (CellValue::Boolean(true), BytesRead(0)),
            CellType::Reserved => unimplemented!(),
            CellType::Blob(size) => (
                CellValue::Blob(page_at[0..*size as usize].to_vec()),
                BytesRead(*size as u16),
            ),
            CellType::String(size) => (
                CellValue::String(String::from_utf8(page_at[0..*size as usize].to_vec()).unwrap()),
                BytesRead(*size as u16),
            ),
        }
    }
}

#[derive(Debug, Clone)]
enum CellValue {
    Null,
    Int(i64),
    Float64(f64),
    Boolean(bool),
    //for now we copy, but it could be simply an address + size
    Blob(Vec<u8>),
    //for now we copy, but it could be simply an address + size
    String(String),
}

impl Eq for CellValue {}
impl PartialEq for CellValue {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == std::cmp::Ordering::Equal
    }
}
impl PartialOrd for CellValue {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for CellValue {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        match self {
            CellValue::Null => match other {
                CellValue::Null => std::cmp::Ordering::Equal,
                _ => std::cmp::Ordering::Less,
            },
            CellValue::Int(i) => match other {
                CellValue::Null => std::cmp::Ordering::Greater,
                CellValue::Int(o) => i.cmp(o),
                CellValue::Float64(o) => compare_floats(*i as f64, *o),
                CellValue::Boolean(b) => (*i).cmp(&(*b as i64)),
                CellValue::Blob(_) => std::cmp::Ordering::Less,
                CellValue::String(_) => std::cmp::Ordering::Less,
            },
            CellValue::Float64(f) => match other {
                CellValue::Null => std::cmp::Ordering::Greater,
                CellValue::Int(o) => compare_floats(*f, *o as f64),
                CellValue::Float64(o) => compare_floats(*f, *o),
                CellValue::Boolean(b) => compare_floats(*f, *b as i64 as f64),
                CellValue::Blob(_) => std::cmp::Ordering::Less,
                CellValue::String(_) => std::cmp::Ordering::Less,
            },
            CellValue::Boolean(b) => match other {
                CellValue::Null => std::cmp::Ordering::Greater,
                CellValue::Int(o) => (*b as i64).cmp(o),
                CellValue::Float64(o) => compare_floats(*b as i64 as f64, *o),
                CellValue::Boolean(o) => b.cmp(o),
                CellValue::Blob(_) => std::cmp::Ordering::Less,
                CellValue::String(_) => std::cmp::Ordering::Less,
            },
            CellValue::Blob(i) => match other {
                CellValue::Null => std::cmp::Ordering::Greater,
                CellValue::Int(_) => std::cmp::Ordering::Greater,
                CellValue::Float64(_) => std::cmp::Ordering::Greater,
                CellValue::Boolean(_) => std::cmp::Ordering::Greater,
                CellValue::Blob(o) => i.cmp(o),
                CellValue::String(_) => std::cmp::Ordering::Less,
            },
            CellValue::String(i) => match other {
                CellValue::Null => std::cmp::Ordering::Greater,
                CellValue::Int(_) => std::cmp::Ordering::Greater,
                CellValue::Float64(_) => std::cmp::Ordering::Greater,
                CellValue::Boolean(_) => std::cmp::Ordering::Greater,
                CellValue::Blob(_) => std::cmp::Ordering::Greater,
                CellValue::String(o) => i.cmp(o),
            },
        }
    }
}

#[derive(Debug, Clone)]
enum Value {
    Null,
    Int(i64),
    Float64(f64),
    Boolean(bool),
    Blob(Vec<u8>),
    String(std::rc::Rc<str>),
}

impl Eq for Value {}
impl PartialEq for Value {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == std::cmp::Ordering::Equal
    }
}
impl PartialOrd for Value {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}
impl Ord for Value {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        match self {
            Value::Null => match other {
                Value::Null => std::cmp::Ordering::Equal,
                _ => std::cmp::Ordering::Less,
            },
            Value::Int(i) => match other {
                Value::Null => std::cmp::Ordering::Greater,
                Value::Int(o) => i.cmp(o),
                Value::Float64(o) => compare_floats(*i as f64, *o),
                Value::Boolean(b) => (*i).cmp(&(*b as i64)),
                Value::Blob(_) => std::cmp::Ordering::Less,
                Value::String(_) => std::cmp::Ordering::Less,
            },
            Value::Float64(f) => match other {
                Value::Null => std::cmp::Ordering::Greater,
                Value::Int(o) => compare_floats(*f, *o as f64),
                Value::Float64(o) => compare_floats(*f, *o),
                Value::Boolean(b) => compare_floats(*f, *b as i64 as f64),
                Value::Blob(_) => std::cmp::Ordering::Less,
                Value::String(_) => std::cmp::Ordering::Less,
            },
            Value::Boolean(b) => match other {
                Value::Null => std::cmp::Ordering::Greater,
                Value::Int(o) => (*b as i64).cmp(o),
                Value::Float64(o) => compare_floats(*b as i64 as f64, *o),
                Value::Boolean(o) => b.cmp(o),
                Value::Blob(_) => std::cmp::Ordering::Less,
                Value::String(_) => std::cmp::Ordering::Less,
            },
            Value::Blob(i) => match other {
                Value::Null => std::cmp::Ordering::Greater,
                Value::Int(_) => std::cmp::Ordering::Greater,
                Value::Float64(_) => std::cmp::Ordering::Greater,
                Value::Boolean(_) => std::cmp::Ordering::Greater,
                Value::Blob(o) => i.cmp(o),
                Value::String(_) => std::cmp::Ordering::Less,
            },
            Value::String(i) => match other {
                Value::Null => std::cmp::Ordering::Greater,
                Value::Int(_) => std::cmp::Ordering::Greater,
                Value::Float64(_) => std::cmp::Ordering::Greater,
                Value::Boolean(_) => std::cmp::Ordering::Greater,
                Value::Blob(_) => std::cmp::Ordering::Greater,
                Value::String(o) => i.cmp(o),
            },
        }
    }
}

fn compare_floats(i: f64, o: f64) -> std::cmp::Ordering {
    let partial = i.partial_cmp(&o);
    match partial {
        Some(p) => p,
        None => {
            // Yeah....
            if i > o {
                std::cmp::Ordering::Greater
            } else if i < o {
                std::cmp::Ordering::Less
            } else {
                std::cmp::Ordering::Equal
            }
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct DbHeader {
    page_size: u16,
    reserved_space_in_pages: u8,
}

#[derive(Debug, Clone)]
struct TableSchema {
    name: String,
    rootpage: u32,
    layout: TableLayout,
}

impl TableSchema {
    fn first_page(&self, file: &File, db_header: DbHeader) -> Page {
        let mut bytes = vec![0; db_header.page_size as usize];
        file.read_exact_at(
            &mut bytes,
            (self.rootpage as u64 - 1) * db_header.page_size as u64,
        )
        .unwrap();
        let table_header = PageHeader::new(&bytes, false, self.rootpage);
        Page::new(table_header, db_header, bytes)
    }
}

#[derive(Debug, Clone)]
struct DatabaseSchemas {
    tables: Vec<TableSchema>,
}

impl DatabaseSchemas {
    fn read(page: &Page) -> DatabaseSchemas {
        let parsed = page.parse_page();

        let mut schemas = DatabaseSchemas { tables: vec![] };
        let CellLayouts::TableBTreeLeaf(cells) = parsed.cells else {
            panic!("Database schema for now only supports reading table btrees")
        };
        for cell in cells {
            let table_name_val = &cell.values[1];

            let (CellValue::String(table_name), _) = table_name_val.read(&page) else {
                panic!("Unexpected read while trying to fetch tables")
            };

            let (CellValue::Int(rootpage), _) = cell.values[3].read(&page) else {
                panic!("Rootpage not found")
            };
            let (CellValue::String(sql), _) = cell.values[4].read(&page) else {
                panic!("SQL not found")
            };
            let parsed_create_table = parse_sql_create_table(&sql);
            let (remaining, table_layout) = match parsed_create_table {
                Ok(r) => r,
                Err(e) => match e {
                    nom::Err::Incomplete(needed) => panic!("Needed: {needed:?}"),
                    nom::Err::Error(e) | nom::Err::Failure(e) => {
                        let err_dbg = format!("{e:?}");
                        let human_readable = convert_error(sql.as_str(), e);
                        panic!("Failed to parse sql statement!\n{human_readable}\n{err_dbg}");
                    }
                },
            };
            assert_eq!(remaining, "");
            schemas.tables.push(TableSchema {
                name: table_name,
                rootpage: rootpage as u32,
                layout: table_layout,
            });
        }
        schemas
    }
}

struct Cursor {
    page_number: u32,
    cell_number: u16,
}

struct QueryRunner<'db_file> {
    cursor: Cursor,
    file: &'db_file File,
    db_schema: DatabaseSchemas,
    db_header: DbHeader,
    current_leaf_page: Option<QueryCursorPageNode>,
}

struct QueryCursorPageNode {
    is_page_root: bool,
    parent_page: u32,
    next: usize, //next index on pages_to_visit that we need to visit,
    page: Page,
    parsed: ParsedPage,
    already_visited_rightmost: bool,
    is_rightmost: bool,
}

#[derive(Eq, PartialEq)]
pub enum QueryCursorStage {
    IteratingOnTableLeaf { num_cells: usize },
    //EndingIteratingOnTableLeaf,
    TopLevelLogic,
}
struct QueryCursor<'db_file> {
    selectors: Vec<Run>,
    where_expr: Run,
    page_stack: Vec<QueryCursorPageNode>,
    runner: QueryRunner<'db_file>,
    stage: QueryCursorStage,
}

impl<'db_file> QueryRunner<'db_file> {
    fn new(
        file: &'db_file File,
        db_schema: DatabaseSchemas,
        db_header: DbHeader,
    ) -> QueryRunner<'db_file> {
        QueryRunner {
            cursor: Cursor {
                page_number: 0,
                cell_number: 0,
            },
            file,
            db_schema,
            db_header,
            current_leaf_page: None,
        }
    }

    fn start(mut self, sql: AstSQL) -> QueryCursor<'db_file> {
        let AstSQL::Select {
            fields,
            from,
            where_expr,
        } = sql;
        let table_schema = self
            .db_schema
            .tables
            .iter()
            .find(|x| x.name == from)
            .unwrap();
        self.cursor = Cursor {
            page_number: table_schema.rootpage,
            cell_number: 0,
        };
        let where_expr: Run = match where_expr {
            Some(sql_expr) => QueryPlanner::compile_expr(&self.db_schema, &from, &sql_expr),
            None => Box::new(|_| Boolean(true)),
        };
        let result_columns: Vec<_> = fields.clone();

        let current_page = table_schema.first_page(self.file, self.db_header);

        let selectors = result_columns
            .iter()
            .map(|f| {
                QueryPlanner::compile_expr(&self.db_schema, &from, &SQLExpr::Identifier(f.clone()))
            })
            .collect::<Vec<_>>();

        QueryCursor::new(self, selectors, where_expr, current_page)
    }

    fn get_current_cell(&self) -> &TableBTreeLeafCell {
        let Some(node) = &self.current_leaf_page else {
            panic!("No query running to get data");
        };
        let CellLayouts::TableBTreeLeaf(cells) = &node.parsed.cells else {
            panic!("cannot get row for interior btree table cell")
        };
        &cells[self.cursor.cell_number as usize]
    }
    fn get_data_at_current_row(&self, index: usize) -> CellValuePointer {
        let cell = self.get_current_cell();
        cell.values[index]
    }

    fn get_current_page(&self) -> &Page {
        let Some(node) = &self.current_leaf_page else {
            panic!("No query running to get data");
        };
        return &node.page;
    }
}

impl<'db_file> QueryCursor<'db_file> {
    pub fn new(
        runner: QueryRunner<'db_file>,
        selectors: Vec<Run>,
        where_expr: Run,
        first_page: Page,
    ) -> QueryCursor<'db_file> {
        let parsed_page = first_page.parse_page();
        QueryCursor {
            selectors: selectors,
            where_expr: where_expr,
            page_stack: vec![QueryCursorPageNode {
                parent_page: 0,
                next: 0,
                already_visited_rightmost: false,
                page: first_page,
                parsed: parsed_page,
                is_rightmost: false,
                is_page_root: true,
            }],
            runner,
            stage: QueryCursorStage::TopLevelLogic,
        }
    }

    fn is_end_of_leaf(&self, expected_leaf_size: usize) -> bool {
        self.runner.cursor.cell_number as usize > expected_leaf_size - 1
    }
}

impl<'db_file> Iterator for QueryCursor<'db_file> {
    type Item = Vec<Value>;

    fn next(&mut self) -> Option<Self::Item> {
        while !self.page_stack.is_empty() || self.runner.current_leaf_page.is_some() {
            if let QueryCursorStage::IteratingOnTableLeaf { num_cells } = self.stage {
                if self.is_end_of_leaf(num_cells) {
                    let is_right = self.runner.current_leaf_page.as_ref().unwrap().is_rightmost;
                    let Some(parent_node) = self.page_stack.last_mut() else {
                        if !self.runner.current_leaf_page.as_ref().unwrap().is_page_root {
                            panic!(
                                "End of leaf iteration on non-root leaf page and it does not have a parent"
                            )
                        } else {
                            //end of iteration on a root page
                            return None;
                        }
                    };
                    let CellLayouts::TableBTreeInterior(_) = parent_node.parsed.cells else {
                        panic!("Expected parent to be an interior btree node");
                    };
                    if is_right {
                        parent_node.already_visited_rightmost = true;
                    }
                    parent_node.next += 1;
                    self.stage = QueryCursorStage::TopLevelLogic;
                    self.runner.current_leaf_page = None;
                    continue;
                } else {
                    //skip all cases where the where statement would return false
                    while !self.is_end_of_leaf(num_cells)
                        && let Value::Boolean(false) = (self.where_expr)(&self.runner)
                    {
                        self.runner.cursor.cell_number += 1;
                    }
                    if !self.is_end_of_leaf(num_cells) {
                        let mut record = vec![];
                        for expr in self.selectors.iter() {
                            record.push((expr)(&self.runner))
                        }
                        self.runner.cursor.cell_number += 1;

                        return Some(record);
                    } else {
                        //end of leaf, reevaluate end condition
                        continue;
                    }
                }
            }

            let node = self.page_stack.pop().unwrap();
            if node.already_visited_rightmost {
                continue;
            }
            let node_page = node.parsed.header.page_number;

            //if it's an interior table btree node, check if we already processed every node
            if let CellLayouts::TableBTreeInterior(cells) = &node.parsed.cells {
                self.runner.current_leaf_page = None;
                //next would put the pointer beyond the cells
                let is_beyond_cells = cells.len() > 0 && node.next > cells.len() - 1;

                let (page_ptr_to_read, is_rightmost) = if is_beyond_cells {
                    (node.parsed.header.rightmost_ptr.unwrap().0, true)
                } else {
                    (cells[node.next].left_child_ptr, false)
                };

                let mut buf = vec![0; self.runner.db_header.page_size as usize];
                self.runner
                    .file
                    .read_exact_at(
                        &mut buf,
                        (page_ptr_to_read - 1) as u64 * self.runner.db_header.page_size as u64,
                    )
                    .unwrap();
                let header = PageHeader::new(&buf, false, page_ptr_to_read);
                let page = Page::new(header, self.runner.db_header, buf);
                let parsed = page.parse_page();
                //re-stack the node, it hasn't been consumed yet
                self.page_stack.push(node);
                self.page_stack.push(QueryCursorPageNode {
                    parent_page: node_page,
                    next: 0,
                    already_visited_rightmost: false,
                    page,
                    parsed,
                    is_rightmost: is_rightmost,
                    is_page_root: false,
                });
            } else if let CellLayouts::TableBTreeLeaf(_) = &node.parsed.cells {
                self.runner.current_leaf_page = Some(node);
                let Some(node) = self.runner.current_leaf_page.as_ref() else {
                    unreachable!();
                };
                //println!("Visiting page {}", ref_page_parsed.header.page_number);

                self.runner.cursor.cell_number = 0;
                self.runner.cursor.page_number = node.parsed.header.page_number;
                let CellLayouts::TableBTreeLeaf(cells) = &node.parsed.cells else {
                    unreachable!("This is just a re-borrow of the same data")
                };
                //re-stack the node, it hasn't been consumed yet
                //self.page_stack.push(node);
                self.stage = QueryCursorStage::IteratingOnTableLeaf {
                    num_cells: cells.len(),
                };
            } else {
                unimplemented!("Cell layout not implemented yet.")
            }
        }

        return None;
    }
}

type Run = Box<dyn Fn(&QueryRunner) -> Value>;

struct QueryPlanner;
impl QueryPlanner {
    fn compile_expr(db_schema: &DatabaseSchemas, table_name: &str, sql_expr: &SQLExpr) -> Run {
        match sql_expr {
            SQLExpr::StringLiteral(l) => {
                let cloned: std::rc::Rc<str> = std::rc::Rc::from(l.as_str());
                return Box::new(move |_| Value::String(cloned.clone()));
            }
            SQLExpr::IntegerLiteral(l) => {
                let copied = *l;
                return Box::new(move |_| Value::Int(copied));
            }
            SQLExpr::BooleanLiteral(l) => {
                let copied = *l;
                return Box::new(move |_| Value::Boolean(copied));
            }
            SQLExpr::Identifier(id) => {
                let table = db_schema
                    .tables
                    .iter()
                    .find(|t| t.name == table_name)
                    .expect("table not found");
                let index_of_field = table
                    .layout
                    .fields
                    .iter()
                    .position(|f| &f.name == id)
                    .expect("field not found");

                let field = &table.layout.fields[index_of_field];
                if field.is_pk && field.field_type.eq_ignore_ascii_case("integer") {
                    return Box::new(|qr| {
                        let table_btree_cell = qr.get_current_cell();
                        Value::Int(table_btree_cell.rowid.0)
                    });
                }
                return Box::new(move |qr| {
                    let col: CellValuePointer = qr.get_data_at_current_row(index_of_field);

                    let (col, _) = col.read(qr.get_current_page());
                    match col {
                        CellValue::Null => Value::Null,
                        CellValue::Int(i) => Value::Int(i),
                        CellValue::Float64(f) => Value::Float64(f),
                        CellValue::Boolean(b) => Value::Boolean(b),
                        CellValue::Blob(items) => Value::Blob(items),
                        CellValue::String(s) => Value::String(std::rc::Rc::from(s)),
                    }
                });
            }
            SQLExpr::Equals(lhs, rhs) => {
                let compiled_lhs = QueryPlanner::compile_expr(db_schema, table_name, lhs);
                let compiled_rhs = QueryPlanner::compile_expr(db_schema, table_name, rhs);
                return Box::new(move |r| {
                    let lhs = compiled_lhs(r);
                    let rhs = compiled_rhs(r);

                    Value::Boolean(lhs == rhs)
                });
            }
        }
    }
}

fn main() -> Result<()> {
    // Parse arguments
    let args = std::env::args().collect::<Vec<_>>();
    match args.len() {
        0 | 1 => bail!("Missing <database path> and <command>"),
        2 => bail!("Missing <command>"),
        _ => {}
    }

    let file = File::open(&args[1])?;
    let mut first_page = [0; 100];
    file.read_exact_at(&mut first_page, 0)?;

    // The page size is stored at the 16th byte offset, using 2 bytes in big-endian order
    #[allow(unused_variables)]
    let page_size = u16::from_be_bytes([first_page[16], first_page[17]]);

    // You can use print statements as follows for debugging, they'll be visible when running tests.
    //eprintln!("Logs from your program will appear here!");

    let reserved_space_in_pages = first_page[20];
    if reserved_space_in_pages > 0 {
        eprintln!("Reserved space in pages not supported yet - assumed 0");
    }

    let db_header = DbHeader {
        page_size,
        reserved_space_in_pages,
    };

    let mut first_page = vec![0; page_size as usize];
    file.read_exact_at(&mut first_page, 0)?;
    let first_page_header = PageHeader::new(&first_page[100..], true, 0);

    if first_page_header.page_type != PageType::LeafTableBTree {
        panic!("Unsupported page type");
    }

    let schemas = DatabaseSchemas::read(&Page::new(first_page_header, db_header, first_page));

    // Parse command and act accordingly
    let command = &args[2];
    match command.as_str() {
        ".dbinfo" => {
            // TODO: Uncomment the code below to pass the first stage
            println!("database page size: {}", page_size);

            println!("number of tables: {}", first_page_header.number_of_cells.0);
        }
        ".tables" => {
            for table in schemas.tables.iter() {
                let table_name_val = &table.name;
                println!("{}", table_name_val)
            }
        }
        query => {
            let parse_result = parse_sql_select(query);
            let parsed_sql = unwrap_or_print_error(query, parse_result);
            let AstSQL::Select {
                fields,
                from,
                where_expr,
            } = parsed_sql.clone();
            let table_schema = schemas.tables.iter().find(|x| x.name == from).unwrap();

            if fields.len() == 1 && fields[0] == "count(*)" && where_expr.is_none() {
                //@TODO fix: Only returns size of first page
                let table_page = table_schema.first_page(&file, db_header);
                println!("{}", table_page.header.number_of_cells.0);
            } else {
                if fields[0] == "count(*)" {
                    panic!("count only supported without where and by itself")
                }

                let query_runner = QueryRunner::new(&file, schemas, db_header);
                for row in query_runner.start(parsed_sql) {
                    let mut string_reps = vec![];

                    for cell_value in row {
                        string_reps.push(match cell_value {
                            Value::Null => "<NULL>".to_string(),
                            Value::Int(i) => i.to_string(),
                            Value::Float64(f) => f.to_string(),
                            Value::Boolean(b) => b.to_string(),
                            Value::Blob(items) => items.to_hex(64),
                            Value::String(s) => s.to_string(),
                        })
                    }
                    println!("{}", string_reps.join("|"))
                }
            }
        }
        _ => bail!("Missing or invalid command passed: {}", command),
    }

    Ok(())
}

#[cfg(test)]
mod test {
    use crate::{PageOffset, Varint};

    #[test]
    fn test_2bytes_varint() {
        let target: i64 = 0b1110010_1101001;
        let bytes = [0b11110010, 0b01101001];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }

    #[test]
    fn test_0xffff_varint() {
        let target: i64 = 0b1111111111111111;
        let bytes = [0b10000011, 0b11111111, 0b01111111];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }

    #[test]
    fn test_0xff_varint() {
        let target: i64 = 0b11111111;
        let bytes = [0b10000001, 0b01111111];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }

    #[test]
    fn test_max_u64_varint() {
        let target: i64 = 0x7fffffffffffffff;
        let bytes = [0b10111111, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff];
        let (result, bytes) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(9, bytes.0)
    }

    #[test]
    fn test_min_u64_varint() {
        let target: i64 = -9_223_372_036_854_775_808i64;
        let bytes = [0b11000000, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x00];
        let (result, bytes) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(9, bytes.0)
    }

    #[test]
    fn test_max_8byte_representable() {
        let target: i64 = 0xff_ff_ff_ff_ff_ff_ff;
        let bytes = [0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0x7f];
        let (result, bytes) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(8, bytes.0)
    }

    #[test]
    fn test_9bytes_varint() {
        let target: i64 =
            0b0100011_1101101_1100011_1001110_1111100_1100111_0010100_0111001_01101001;
        let bytes = [
            0b10100011u8,
            0b11101101,
            0b11100011,
            0b11001110,
            0b11111100,
            0b11100111,
            0b10010100,
            0b10111001,
            0b01101001,
        ];
        let (result, bytes) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(9, bytes.0)
    }

    #[test]
    fn test_9bytes_varint_last_8_bits_start_with_1() {
        let target: i64 =
            0b0100011_1101101_1100011_1001110_1111100_1100111_0010100_0111001_11101001;
        let bytes = [
            0b10100011u8,
            0b11101101,
            0b11100011,
            0b11001110,
            0b11111100,
            0b11100111,
            0b10010100,
            0b10111001,
            0b11101001,
        ];
        let (result, bytes) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(9, bytes.0)
    }

    #[test]
    fn test_8bytes_varint() {
        let target: i64 = 0b1011010_1011010_1111000_1010011_1001110_0101000_1110010_1101001;
        let bytes = [
            0b11011010, 0b11011010, 0b11111000, 0b11010011, 0b11001110, 0b10101000, 0b11110010,
            0b01101001,
        ];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }

    #[test]
    fn test_7bytes_varint() {
        let target: i64 = 0b1011010_1111000_1010011_1001110_0101000_1110010_1101001;
        let bytes = [
            0b11011010, 0b11111000, 0b11010011, 0b11001110, 0b10101000, 0b11110010, 0b01101001,
        ];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }

    #[test]
    fn test_6bytes_varint() {
        let target: i64 = 0b1111000_1010011_1001110_0101000_1110010_1101001;
        let bytes = [
            0b11111000, 0b11010011, 0b11001110, 0b10101000, 0b11110010, 0b01101001,
        ];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }

    #[test]
    fn test_5bytes_varint() {
        let target: i64 = 0b1010011_1001110_0101000_1110010_1101001;
        let bytes = [0b11010011, 0b11001110, 0b10101000, 0b11110010, 0b01101001];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }

    #[test]
    fn test_4bytes_varint() {
        let target: i64 = 0b1001110_0101000_1110010_1101001;
        let bytes = [0b11001110, 0b10101000, 0b11110010, 0b01101001];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }

    #[test]
    fn test_3bytes_varint() {
        let target: i64 = 0b0101000_1110010_1101001;
        let bytes = [0b10101000, 0b11110010, 0b01101001];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }

    #[test]
    fn test_1byte_varint() {
        let target: i64 = 0b01101001;
        let bytes = [0b01101001];
        let (result, bytes_read) = Varint::parse(&bytes, PageOffset(0));
        println!("result: {:64b}", result.0);
        println!("target: {:64b}", target);
        assert_eq!(target, result.0);
        assert_eq!(bytes.len(), bytes_read.0 as usize)
    }
}
