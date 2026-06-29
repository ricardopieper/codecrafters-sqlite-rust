use std::{fs::File, os::unix::fs::FileExt};

use crate::{
    CellLayouts, CellValue, CellValuePointer, DatabaseSchemas, DbHeader, DbIterator,
    IndexBTreeLeafCell, Page, PageHeader, QueryCursorPageNode, QueryCursorStage, Row, RowReader,
    Run, RunBoundExpr, Selector, TableBTreeLeafCell, Value,
    seq_scan::{BasicCursor, SeqScanCursorNew},
};

pub struct IndexScanCursorNew<'db_file> {
    where_expr: RunBoundExpr,
    index_expr: RunBoundExpr,
    cursor: BasicCursor<'db_file>,
    done: bool,
    search_done: bool,
    tuple_fetcher: SeqScanCursorNew<'db_file>,
}

impl<'db_file> IndexScanCursorNew<'db_file> {
    pub fn new(
        where_expr: RunBoundExpr,
        index_expr: RunBoundExpr,
        basic_cursor: BasicCursor<'db_file>,
        tuple_fetcher: SeqScanCursorNew<'db_file>,
    ) -> Self {
        Self {
            where_expr: where_expr,
            cursor: basic_cursor,
            done: false,
            search_done: false,
            index_expr,
            tuple_fetcher,
        }
    }

    fn internal_get(&self, field: usize) -> Value {
        let col = self.get_cell(field);
        let (col, _) = col.read(&self.get_current_page().page);

        cellval_to_value(col)
    }

    fn internal_num_fields(&self) -> u16 {
        self.get_current_cell().values.len() as u16
    }

    fn finished_iterating_on_this_page(&self) -> bool {
        let total_page_cells = self.get_current_page().parsed.cells.size();
        self.get_current_page().current_cell > total_page_cells - 1
    }

    pub fn get_current_cell(&self) -> &IndexBTreeLeafCell {
        let node = self.get_current_page();
        let CellLayouts::IndexBTreeLeaf(cells) = &node.parsed.cells else {
            panic!("cannot get row for interior btree table cell")
        };
        &cells[node.current_cell as usize]
    }

    pub fn get_current_page(&self) -> &QueryCursorPageNode {
        let Some(node) = self.cursor.page_stack.last() else {
            panic!("No query running to get data");
        };
        return node;
    }

    pub fn get_current_page_mut(&mut self) -> &mut QueryCursorPageNode {
        let Some(node) = self.cursor.page_stack.last_mut() else {
            panic!("No query running to get data");
        };
        return node;
    }

    pub fn get_cell(&self, index: usize) -> CellValuePointer {
        let cell = self.get_current_cell();
        cell.values[index]
    }
}

fn cellval_to_value(cell: CellValue) -> Value {
    match cell {
        CellValue::Null => Value::Null,
        CellValue::Int(i) => Value::Int(i),
        CellValue::Float64(f) => Value::Float64(f),
        CellValue::Boolean(b) => Value::Boolean(b),
        CellValue::Blob(items) => Value::Blob(std::rc::Rc::from(items)),
        CellValue::String(s) => Value::String(std::rc::Rc::from(s)),
    }
}

impl<'db_file> RowReader for IndexScanCursorNew<'db_file> {
    fn get(&self, field: usize) -> Value {
        self.tuple_fetcher.get(field)
    }

    fn rowid(&self) -> i64 {
        self.tuple_fetcher.rowid()
    }

    fn num_fields(&self) -> u16 {
        self.tuple_fetcher.num_fields()
    }
}

impl<'db_file> DbIterator for IndexScanCursorNew<'db_file> {
    fn next(&mut self) -> Option<&dyn RowReader> {
        if self.search_done {
            self.done = true;
        }
        if self.done {
            return None;
        }
        while !self.cursor.page_stack.is_empty() {
            {
                let page = self.get_current_page_mut();
                page.current_cell = page.next_cell;
            }
            if self.finished_iterating_on_this_page() {
                //if finished, pop
                let just_finished = self.cursor.page_stack.pop().unwrap();

                let Some(parent_node) = self.cursor.page_stack.last_mut() else {
                    if !just_finished.is_page_root {
                        panic!(
                            "End of leaf iteration on non-root leaf page and it does not have a parent"
                        )
                    } else {
                        //end of iteration on a root page
                        return None;
                    }
                };
                let CellLayouts::IndexBTreeInterior(_) = parent_node.parsed.cells else {
                    panic!("Expected parent to be an interior btree node");
                };

                parent_node.next_cell += 1;
                self.cursor.stage = QueryCursorStage::TopLevelLogic;

                continue;
            }
            if let QueryCursorStage::IteratingOnTableLeaf = self.cursor.stage {
                //skip all cases where the where statement would return false
                let target_index_key = (self.index_expr)(self);

                //todo implement other operators
                loop {
                    if self.finished_iterating_on_this_page() {
                        break;
                    }
                    let index_leaf_key = self.internal_get(0);

                    //exact index value found, let's fetch it
                    if target_index_key == index_leaf_key {
                        break;
                    }
                    let page = self.get_current_page_mut();
                    if index_leaf_key > target_index_key {
                        //reading past the target range, finish the whole iteration
                        page.next_cell = page.parsed.cells.size();
                        page.current_cell = page.parsed.cells.size();

                        self.search_done = true;
                        return None;
                    }

                    page.current_cell += 1;
                }
                if !self.finished_iterating_on_this_page() {
                    let page = self.get_current_page_mut();
                    page.next_cell = page.current_cell + 1;

                    let id_found = self.internal_get(1);
                    //println!("Found ID {id_found:?}");
                    self.tuple_fetcher.reset();
                    let Value::Int(x) = id_found else {
                        panic!("Index has non-integer pointer: {id_found:?}")
                    };
                    //println!("Submitting fetch for {x} during leaf iteration");
                    self.tuple_fetcher.desired_rowid = Some(x as u64);
                    let result = self.tuple_fetcher.next();
                    if let Some(_) = result {
                        //                        println!("Found result, continuing.")
                    } else {
                        panic!("Row {x} not found");
                    }
                    return Some(&self.tuple_fetcher);
                } else {
                    //end of leaf, reevaluate end condition
                    let page = self.get_current_page_mut();
                    //maybe navigated the whole page and could not find anything, force skip
                    page.next_cell = page.parsed.cells.size();
                    continue;
                }
            }

            //partial borrow. self.get_current_page() borrows the entire self
            let page = self.cursor.page_stack.last().unwrap();
            //let node = self.get_current_page();
            let page_num = page.parsed.header.page_number;

            //if it's an interior table btree node, check if we already processed every node
            if let CellLayouts::IndexBTreeInterior(cells) = &page.parsed.cells {
                let mut current_cell_index = page.next_cell as usize;
                let target_index_key = (self.index_expr)(self);
                let mut visit_first = None;
                for cell_idx in page.next_cell..cells.len() {
                    current_cell_index = cell_idx;
                    let cell = &cells[current_cell_index];
                    if cell.is_rightmost {
                        break;
                    }
                    let mut iterator = cell.values.iter().map(|v| v.read(&page.page));
                    let index_key = iterator.next();
                    let index_value = iterator.next();
                    let Some((loaded_key, _)) = index_key else {
                        panic!("Page index key next return None")
                    };
                    let loaded_key = cellval_to_value(loaded_key);
                    let Some((loaded_val, _)) = index_value else {
                        panic!("Page index value next return None")
                    };
                    let loaded_val = cellval_to_value(loaded_val);

                    if loaded_key == target_index_key {
                        visit_first = Some(loaded_val);
                        break;
                    }

                    //println!("Eval {loaded_key:?} {:?} >= {target_index_val:?}", current_cell_index);
                    if loaded_key > target_index_key {
                        //println!("Breaking!");
                        break;
                    }
                }

                let page_ptr_to_read = cells[current_cell_index].left_child_ptr;

                let page = Page::read(self.cursor.file, self.cursor.db_header, page_ptr_to_read);
                let parsed = page.parse_page();
                //re-stack the node, it hasn't been consumed yet
                //self.page_stack.push(node);
                self.get_current_page_mut().next_cell = current_cell_index;
                self.get_current_page_mut().current_cell = current_cell_index;
                self.cursor.page_stack.push(QueryCursorPageNode {
                    parent_page: page_num,
                    next_cell: 0,
                    current_cell: 0,
                    page,
                    parsed,
                    is_page_root: false,
                });
                if let Some(val) = visit_first {
                    self.tuple_fetcher.reset();
                    let Value::Int(x) = val else {
                        panic!("Index has non-integer pointer: {val:?}")
                    };
                    //println!("Submitting fetch for {x} during internal iteration");

                    self.tuple_fetcher.desired_rowid = Some(x as u64);
                    let result = self.tuple_fetcher.next();
                    if let Some(_) = result {
                        //                        println!("Found result, continuing.")
                    } else {
                        panic!("Row {x} not found");
                    }
                    return Some(&self.tuple_fetcher);
                }
            } else if let CellLayouts::IndexBTreeLeaf(_) = &page.parsed.cells {
                //println!("Visiting page {}", ref_page_parsed.header.page_number);

                //re-stack the node, it hasn't been consumed yet
                //self.page_stack.push(node);
                self.cursor.stage = QueryCursorStage::IteratingOnTableLeaf;
            } else {
                unimplemented!("Cell layout not implemented yet.")
            }
        }
        self.done = true;
        return None;
    }
    fn peek(&self) -> Option<&dyn RowReader> {
        if self.done {
            return None;
        }
        return Some(self);
    }
}
