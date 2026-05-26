use anyhow::{Result, bail};
use std::fs::File;
use std::io::prelude::*;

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
}

impl PageHeader {
    pub fn new(page: &[u8]) -> PageHeader {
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

    // Parse command and act accordingly
    let command = &args[2];
    match command.as_str() {
        ".dbinfo" => {
            let mut file = File::open(&args[1])?;
            let mut page = [0; 4096];
            file.read_exact(&mut page)?;

            // The page size is stored at the 16th byte offset, using 2 bytes in big-endian order
            #[allow(unused_variables)]
            let page_size = u16::from_be_bytes([page[16], page[17]]);

            // You can use print statements as follows for debugging, they'll be visible when running tests.
            //eprintln!("Logs from your program will appear here!");

            // TODO: Uncomment the code below to pass the first stage
            println!("database page size: {}", page_size);

            let header = PageHeader::new(&page[100..]);
            println!("number of tables: {}", header.number_of_cells.0);
        }
        _ => bail!("Missing or invalid command passed: {}", command),
    }

    Ok(())
}
