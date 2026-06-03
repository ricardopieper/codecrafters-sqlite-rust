use anyhow::{Result, bail};
use nom::AsChar;
use nom::HexDisplay;
use nom::IResult;
use nom::Parser;
use nom::branch::alt;
use nom::bytes::tag_no_case;
use nom::bytes::take_while1;
use nom::character::complete::alphanumeric1;
use nom::character::complete::multispace0;
use nom::character::streaming::alpha1;
use nom::character::streaming::alphanumeric0;
use nom::character::streaming::multispace1;
use nom::combinator::opt;
use nom::combinator::recognize;
use nom::error::Error;
use nom::error::ParseError;
use nom::error::context;
use nom::multi::many0;
use nom::multi::many0_count;
use nom::multi::many1;
use nom::multi::separated_list0;
use nom::multi::separated_list1;
use nom::sequence;
use nom::sequence::delimited;
use nom::sequence::preceded;
use nom::sequence::separated_pair;
use nom::sequence::terminated;
use nom_language::error::VerboseError;
use nom_language::error::convert_error;
use std::fs::File;
use std::io::prelude::*;
use std::num::NonZeroU64;
use std::ops::{Add, Index};
use std::os::unix::fs::FileExt;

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
        let mut cells = vec![];
        for offset in ptrs.iter() {
            let (payload_size, read_bytes) = self.read_varint(*offset);
            let rowid_offset = offset + read_bytes;
            let (_rowid, read_bytes_after_rowid) = self.read_varint(rowid_offset);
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
            let (header_size_in_bytes, header_size_bytes_read) = self.read_varint(payload_begin);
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
            cells.push(Cell {
                offset: *offset,
                amount_stored_inline: payload_size.0 as u16,
                overflows: false,
                values: cell_values,
            });
        }
        ParsedPage {
            db_header: self.db_header,
            header: self.header,
            cells,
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

struct Cell {
    offset: PageOffset,
    overflows: bool,
    amount_stored_inline: u16,
    values: Vec<CellValuePointer>,
}

struct ParsedPage {
    header: PageHeader,
    db_header: DbHeader,
    cells: Vec<Cell>,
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
    pub fn new(page: &[u8], contains_db_header: bool) -> PageHeader {
        let page_type = PageType::new(page[0]);
        PageHeader {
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
    Blob(usize),
    String(usize),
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
            n if n % 2 == 0 => CellType::Blob((n as usize - 12) / 2 as usize),
            n if n % 2 != 0 => CellType::String((n as usize - 13) / 2 as usize),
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
                    CellValue::Int(i16::from_be_bytes(page_at.try_into().unwrap()) as i64),
                    BytesRead(2),
                ),
                3 => (
                    CellValue::Int(
                        i32::from_be_bytes([0, page_at[0], page_at[1], page_at[2]]) as i64
                    ),
                    BytesRead(3),
                ),
                4 => (
                    CellValue::Int(i32::from_be_bytes(page_at.try_into().unwrap()) as i64),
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
                    CellValue::Int(i64::from_be_bytes(page_at.try_into().unwrap())),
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
                CellValue::Blob(page_at[0..*size].to_vec()),
                BytesRead(*size as u16),
            ),
            CellType::String(size) => (
                CellValue::String(String::from_utf8(page_at[0..*size].to_vec()).unwrap()),
                BytesRead(*size as u16),
            ),
        }
    }
}

#[derive(Debug, Clone, PartialOrd, PartialEq)]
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

#[derive(Debug, Clone, Copy)]
struct DbHeader {
    page_size: u16,
    reserved_space_in_pages: u8,
}

struct TableSchema {
    name: String,
    rootpage: u32,
    sql_create_table: String,
}

impl TableSchema {
    fn read(&self, file: &File, db_header: DbHeader) -> Page {
        let mut bytes = vec![0; db_header.page_size as usize];
        file.read_exact_at(
            &mut bytes,
            (self.rootpage as u64 - 1) * db_header.page_size as u64,
        )
        .unwrap();
        let table_header = PageHeader::new(&bytes, false);
        Page::new(table_header, db_header, bytes)
    }
}

struct DatabaseSchemas {
    tables: Vec<TableSchema>,
}

impl DatabaseSchemas {
    fn read(page: &Page) -> DatabaseSchemas {
        let parsed = page.parse_page();

        let mut schemas = DatabaseSchemas { tables: vec![] };
        for cell in parsed.cells.iter() {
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
            schemas.tables.push(TableSchema {
                name: table_name,
                rootpage: rootpage as u32,
                sql_create_table: sql,
            });
        }
        schemas
    }
}

#[derive(Eq, PartialEq, Debug, Clone)]
enum AstSQL {
    Select { fields: Vec<String>, from: String },
}

#[derive(Eq, PartialEq, Debug, Clone)]
struct AstTableField {
    name: String,
    field_type: String,
    is_pk: bool,
    is_autoincrement: bool,
    is_not_null: bool,
}

#[derive(Eq, PartialEq, Debug, Clone)]
struct AstCreateTable {
    table_name: String,
    fields: Vec<AstTableField>,
}

pub use nom::bytes::complete::tag;
use nom::combinator::value;

fn parse_sql_select(input: &str) -> IResult<&str, AstSQL> {
    let field = preceded(multispace0, alt((tag_no_case("count(*)"), alphanumeric1)));

    let fields_parser = separated_list1(tag(","), field);

    preceded(
        (multispace0, tag("select")),
        separated_pair(
            fields_parser,
            (multispace1, tag("from"), multispace1),
            alphanumeric1,
        ),
    )
    .map(|(fields, table)| AstSQL::Select {
        fields: fields.into_iter().map(|x: &str| x.to_string()).collect(),
        from: table.to_string(),
    })
    .parse(input)
}

pub fn ws<'a, O, E: ParseError<&'a str>, F>(inner: F) -> impl Parser<&'a str, Output = O, Error = E>
where
    F: Parser<&'a str, Output = O, Error = E>,
{
    delimited(multispace0, inner, multispace0)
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
    let first_page_header = PageHeader::new(&first_page[100..], true);

    if first_page_header.page_type != PageType::LeafTableBTree {
        panic!("Unsupported page type");
    }
    // Parse command and act accordingly
    let command = &args[2];
    match command.as_str() {
        ".dbinfo" => {
            // TODO: Uncomment the code below to pass the first stage
            println!("database page size: {}", page_size);

            println!("number of tables: {}", first_page_header.number_of_cells.0);
        }
        ".tables" => {
            let page = Page::new(first_page_header, db_header, first_page);
            let parsed = page.parse_page();
            for cell in parsed.cells.iter() {
                let table_name_val = &cell.values[1];

                let (CellValue::String(table_name), _) = table_name_val.read(&page) else {
                    panic!("Unexpected read while trying to fetch tables")
                };
                println!("{}", table_name)
            }
        }
        query => {
            let (_, parsed_sql) = parse_sql_select(query).unwrap();
            let AstSQL::Select { fields, from } = parsed_sql;
            let page = Page::new(first_page_header, db_header, first_page);
            let schemas = DatabaseSchemas::read(&page);
            let table_schema = schemas.tables.iter().find(|x| x.name == from).unwrap();

            if fields.len() == 1 && fields[0] == "count(*)" {
                let table_page = table_schema.read(&file, db_header);
                println!("{}", table_page.header.number_of_cells.0);
            } else {
                let parsed_create_table = parse_sql_create_table(&table_schema.sql_create_table);
                let (_, table_layout) = match parsed_create_table {
                    Ok(r) => r,
                    Err(e) => match e {
                        nom::Err::Incomplete(needed) => panic!("Needed: {needed:?}"),
                        nom::Err::Error(e) | nom::Err::Failure(e) => {
                            let err_dbg = format!("{e:?}");
                            let human_readable =
                                convert_error(table_schema.sql_create_table.as_str(), e);
                            panic!("Failed to parse sql statement!\n{human_readable}\n{err_dbg}");
                        }
                    },
                };

                let mut result: Vec<Vec<String>> = vec![];
                let indices_on_records: Vec<_> = fields
                    .iter()
                    .map(|f| {
                        let pos = table_layout.fields.iter().position(|layout_field| {
                            layout_field.name.to_lowercase() == f.to_lowercase()
                        });
                        match pos {
                            Some(i) => i,
                            None => {
                                panic!("Field not found: {}", f)
                            }
                        }
                    })
                    .collect();

                let table_page = table_schema.read(&file, db_header);
                let parsed = table_page.parse_page();
                for cell in parsed.cells.iter() {
                    let mut string_reps = vec![];
                    let cell_values = indices_on_records.iter().map(|i| cell.values[*i]);
                    for cell_value in cell_values {
                        let (value, _) = cell_value.read(&table_page);
                        string_reps.push(match value {
                            CellValue::Null => "<NULL>".to_string(),
                            CellValue::Int(i) => i.to_string(),
                            CellValue::Float64(f) => f.to_string(),
                            CellValue::Boolean(b) => b.to_string(),
                            CellValue::Blob(items) => items.to_hex(64),
                            CellValue::String(s) => s,
                        })
                    }
                    result.push(string_reps);
                }
                for r in result {
                    println!("{}", r.join(","))
                }
            }
        }
        _ => bail!("Missing or invalid command passed: {}", command),
    }

    Ok(())
}

fn parse_sql_create_table(input: &str) -> IResult<&str, AstCreateTable, VerboseError<&str>> {
    fn identifier(input: &str) -> IResult<&str, &str, VerboseError<&str>> {
        recognize((
            alt((alpha1, tag("_"))),
            many0(alt((alphanumeric1, tag("_")))),
        ))
        .parse(input)
    }

    let create_table_prefix = (tag_no_case("create"), multispace1, tag_no_case("table"));
    let create_table = ws(create_table_prefix);

    let create_table_with_name = context("table name", preceded(create_table, identifier));

    let field = (
        context("field name", preceded(multispace0, identifier)),
        context("field type", opt(preceded(multispace1, identifier))),
        context(
            "field primary key",
            opt(preceded(
                multispace1,
                value(
                    (),
                    (tag_no_case("primary"), multispace1, tag_no_case("key")),
                ),
            )),
        ),
        context(
            "field autoincrement",
            opt(value(
                (),
                preceded(multispace1, tag_no_case("autoincrement")),
            )),
        ),
        context(
            "field not null",
            opt(preceded(
                multispace1,
                alt((
                    value(true, (tag_no_case("not"), multispace1, tag_no_case("null"))),
                    value(false, tag_no_case("null")),
                )),
            )),
        ),
    );

    let table_parse = separated_pair(
        create_table_with_name,
        (multispace0, tag("("), multispace0),
        context("table fields", separated_list0(ws(tag(",")), field)),
    );

    let end_parse = terminated(table_parse, (multispace0, tag(")"), multispace0));

    end_parse
        .map(|(table_name, table)| AstCreateTable {
            table_name: table_name.to_string(),
            fields: table
                .iter()
                .map(|(field, ty, pk, autoinc, nullability)| AstTableField {
                    name: field.to_string(),
                    field_type: ty.unwrap_or("BLOB").to_string(),
                    is_pk: pk.is_some(),
                    is_autoincrement: autoinc.is_some(),
                    is_not_null: nullability.to_owned().unwrap_or(false),
                })
                .collect(),
        })
        .parse(input)
}

#[cfg(test)]
mod test {
    use nom_language::error::convert_error;

    use crate::{
        AstCreateTable, AstSQL, AstTableField, PageOffset, Varint, parse_sql_create_table,
        parse_sql_select,
    };

    #[test]
    fn test_sql_parse_create_table_oranges() {
        let input = "CREATE TABLE oranges (
	id integer primary key autoincrement,
	name text,
	description text
)";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    AstCreateTable {
                        table_name: "oranges".to_string(),
                        fields: vec![
                            AstTableField {
                                name: "id".to_string(),
                                field_type: "integer".to_string(),
                                is_pk: true,
                                is_autoincrement: true,
                                is_not_null: false
                            },
                            AstTableField {
                                name: "name".to_string(),
                                field_type: "text".to_string(),
                                is_pk: false,
                                is_autoincrement: false,
                                is_not_null: false
                            },
                            AstTableField {
                                name: "description".to_string(),
                                field_type: "text".to_string(),
                                is_pk: false,
                                is_autoincrement: false,
                                is_not_null: false
                            }
                        ]
                    }
                )
            }
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn test_sql_parse_create_table_apples() {
        let input = "CREATE TABLE apples(
	id integer primary key autoincrement,
	name text,
	color text)";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    AstCreateTable {
                        table_name: "apples".to_string(),
                        fields: vec![
                            AstTableField {
                                name: "id".to_string(),
                                field_type: "integer".to_string(),
                                is_pk: true,
                                is_autoincrement: true,
                                is_not_null: false
                            },
                            AstTableField {
                                name: "name".to_string(),
                                field_type: "text".to_string(),
                                is_pk: false,
                                is_autoincrement: false,
                                is_not_null: false
                            },
                            AstTableField {
                                name: "color".to_string(),
                                field_type: "text".to_string(),
                                is_pk: false,
                                is_autoincrement: false,
                                is_not_null: false
                            }
                        ]
                    }
                )
            }
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn test_sql_parse_create_table_one_field_only_inline() {
        let input = "CREATE TABLE apples(id integer primary key autoincrement)";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    AstCreateTable {
                        table_name: "apples".to_string(),
                        fields: vec![AstTableField {
                            name: "id".to_string(),
                            field_type: "integer".to_string(),
                            is_pk: true,
                            is_autoincrement: true,
                            is_not_null: false
                        }]
                    }
                )
            }
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn test_sql_parse_create_table_no_fields() {
        let input = "CREATE TABLE apples()";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    AstCreateTable {
                        table_name: "apples".to_string(),
                        fields: vec![]
                    }
                )
            }
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn test_sql_parse_create_table_no_field_types() {
        let input = "CREATE TABLE sqlite_sequence(name,seq)";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    AstCreateTable {
                        table_name: "sqlite_sequence".to_string(),
                        fields: vec![
                            AstTableField {
                                name: "name".to_string(),
                                field_type: "BLOB".to_string(),
                                is_pk: false,
                                is_autoincrement: false,
                                is_not_null: false
                            },
                            AstTableField {
                                name: "seq".to_string(),
                                field_type: "BLOB".to_string(),
                                is_pk: false,
                                is_autoincrement: false,
                                is_not_null: false
                            }
                        ]
                    }
                )
            }
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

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
    /**
     * 0b10000001
     * 0b00000001
     * acc = 0
     * acc << 7 = 0
     *
     */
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

    #[test]
    fn test_sql_parsing() {
        let (leftover_input, output) = parse_sql_select("select field from table").unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            AstSQL::Select {
                fields: vec!["field".to_string()],
                from: "table".to_string()
            }
        )
    }

    #[test]
    fn test_sql_parsing_many_fields() {
        let (leftover_input, output) =
            parse_sql_select("select field1, field2 from table").unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            AstSQL::Select {
                fields: vec!["field1".to_string(), "field2".to_string()],
                from: "table".to_string()
            }
        )
    }
}
