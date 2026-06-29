use std::{fs::File, os::unix::fs::FileExt};

use crate::{
    CellLayouts, CellValue, CellValuePointer, DatabaseSchemas, DbHeader, DbIterator, Page,
    PageHeader, QueryCursorPageNode, QueryCursorStage, Row, RowReader, Run, RunBoundExpr, Selector,
    TableBTreeLeafCell, Value,
};

pub struct BasicCursor<'db_file> {
    pub rootpage: u32,
    pub page_stack: Vec<QueryCursorPageNode>,
    pub stage: QueryCursorStage,
    pub file: &'db_file File,
    pub db_header: DbHeader,
}

pub struct SeqScanCursorNew<'db_file> {
    where_expr: RunBoundExpr,
    cursor: BasicCursor<'db_file>,
    done: bool,
    pub desired_rowid: Option<u64>,
    found_desired_row: bool,
}

impl<'db_file> SeqScanCursorNew<'db_file> {
    pub fn new(
        where_expr: RunBoundExpr,
        basic_cursor: BasicCursor<'db_file>,
        desired_rowid: Option<u64>,
    ) -> SeqScanCursorNew<'db_file> {
        SeqScanCursorNew {
            where_expr: where_expr,
            cursor: basic_cursor,
            done: false,
            desired_rowid,
            found_desired_row: false,
        }
    }

    pub fn reset(&mut self) {
        while self.cursor.page_stack.len() > 1 {
            self.cursor.page_stack.pop();
        }
        let page = self.get_current_page_mut();
        page.current_cell = 0;
        page.next_cell = 0;
        self.cursor.stage = QueryCursorStage::TopLevelLogic;
        self.done = false;
        self.found_desired_row = false;
    }

    fn finished_iterating_on_this_page(&self) -> bool {
        let total_page_cells = self.get_current_page().parsed.cells.size();
        self.get_current_page().current_cell > total_page_cells - 1
    }

    pub fn get_current_cell(&self) -> &TableBTreeLeafCell {
        let node = self.get_current_page();
        let CellLayouts::TableBTreeLeaf(cells) = &node.parsed.cells else {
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

impl<'db_file> RowReader for SeqScanCursorNew<'db_file> {
    fn get(&self, field: usize) -> Value {
        let col = self.get_cell(field);
        let (col, _) = col.read(&self.get_current_page().page);

        match col {
            CellValue::Null => Value::Null,
            CellValue::Int(i) => Value::Int(i),
            CellValue::Float64(f) => Value::Float64(f),
            CellValue::Boolean(b) => Value::Boolean(b),
            CellValue::Blob(items) => Value::Blob(std::rc::Rc::from(items)),
            CellValue::String(s) => Value::String(std::rc::Rc::from(s)),
        }
    }

    fn rowid(&self) -> i64 {
        self.get_current_cell().rowid.0
    }

    fn num_fields(&self) -> u16 {
        self.get_current_cell().values.len() as u16
    }
}

impl<'db_file> DbIterator for SeqScanCursorNew<'db_file> {
    fn next(&mut self) -> Option<&dyn RowReader> {
        if let Some(_) = self.desired_rowid
            && self.found_desired_row
        {
            self.done = true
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
                let CellLayouts::TableBTreeInterior(_) = parent_node.parsed.cells else {
                    panic!("Expected parent to be an interior btree node");
                };

                parent_node.next_cell += 1;
                self.cursor.stage = QueryCursorStage::TopLevelLogic;

                continue;
            }
            if let QueryCursorStage::IteratingOnTableLeaf = self.cursor.stage {
                //skip all cases where the where statement would return false

                if let Some(desired_rowid) = self.desired_rowid {
                    while !self.finished_iterating_on_this_page()
                      && self.rowid() != desired_rowid as i64
                    {
                        let page = self.get_current_page_mut();
                        page.current_cell += 1;
                    }
                    if !self.finished_iterating_on_this_page() {
                        let page = self.get_current_page_mut();
                        page.next_cell = page.current_cell + 1;
                        self.found_desired_row = true;
                        return Some(self);
                    } else {
                        let page = self.get_current_page_mut();
                        page.next_cell = page.parsed.cells.size();
                        //end of leaf, reevaluate end condition
                        continue;
                    }
                } else {
                    while !self.finished_iterating_on_this_page()
                      && let Value::Boolean(false) = (self.where_expr)(self)
                    {
                        let page = self.get_current_page_mut();
                        page.current_cell += 1;
                    }
                    if !self.finished_iterating_on_this_page() {
                        let page = self.get_current_page_mut();
                        page.next_cell = page.current_cell + 1;

                        return Some(self);
                    } else {
                        //end of leaf, reevaluate end condition
                        let page = self.get_current_page_mut();
                        //maybe navigated the whole page and could not find anything, force skip
                        page.next_cell = page.parsed.cells.size();
                        continue;
                    }
                }


            }

            //partial borrow. self.get_current_page() borrows the entire self
            let page = self.cursor.page_stack.last().unwrap();
            //let node = self.get_current_page();
            let page_num = page.parsed.header.page_number;

            //if it's an interior table btree node, check if we already processed every node
            if let CellLayouts::TableBTreeInterior(cells) = &page.parsed.cells {
                let mut current_cell_index = page.next_cell as usize;

                if let Some(target_rowid) = self.desired_rowid {
                    for cell_idx in page.next_cell..cells.len() {
                        current_cell_index = cell_idx;
                        let cell = &cells[current_cell_index];
                        if cell.is_rightmost {
                            break;
                        }
                        if cell.key.0 as u64 >= target_rowid {
                            break;
                        }
                    }
                }

                let page_ptr_to_read = cells[current_cell_index].left_child_ptr;

                let page = Page::read(self.cursor.file, self.cursor.db_header, page_ptr_to_read);
                let parsed = page.parse_page();
                //re-stack the node, it hasn't been consumed yet
                //self.page_stack.push(node);
                self.cursor.page_stack.push(QueryCursorPageNode {
                    parent_page: page_num,
                    next_cell: 0,
                    current_cell: 0,
                    page,
                    parsed,
                    is_page_root: false,
                });
            } else if let CellLayouts::TableBTreeLeaf(_) = &page.parsed.cells {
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
