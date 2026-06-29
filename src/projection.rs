use crate::{DbIterator, RowReader, RunBoundExpr, Value};

pub struct ProjectionCursor<'db_file> {
    iterator: Box<dyn DbIterator + 'db_file>,
    select: Vec<RunBoundExpr>,
    done: bool,
}

impl<'db_file> ProjectionCursor<'db_file> {
    pub fn new(select: Vec<RunBoundExpr>, iterator: Box<dyn DbIterator + 'db_file>) -> Self {
        Self {
            select,
            iterator,
            done: false,
        }
    }
}

impl<'db_file> RowReader for ProjectionCursor<'db_file> {
    fn get(&self, field: usize) -> Value {
        let Some(reader) = self.iterator.peek() else {
            panic!("Iterator finished already")
        };
        let expr = &self.select[field];
        (expr)(reader)
    }

    fn rowid(&self) -> i64 {
        let Some(reader) = self.iterator.peek() else {
            panic!("Iterator finished already")
        };
        reader.rowid()
    }

    fn num_fields(&self) -> u16 {
        self.select.len() as u16
    }
}

impl<'db_file> DbIterator for ProjectionCursor<'db_file> {
    fn next(&mut self) -> Option<&dyn RowReader> {
        let next = self.iterator.next();
        next?;
        Some(self)
    }

    fn peek(&self) -> Option<&dyn RowReader> {
        if self.done { None } else { Some(self) }
    }
}
