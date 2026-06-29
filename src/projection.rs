use std::collections::HashMap;

use crate::{
    DbIterator, Row, RowReader, Run, RunBoundExpr, Selector, Value,
    parser::ASTSQLExpr,
    query_planner::{Aggregator, AggregatorType},
};

pub struct CompiledAggregator {
    pub agg_type: AggregatorType,
    pub expr: Vec<RunBoundExpr>,
}

struct Aggregation {
    state: HashMap<Vec<Value>, Value>,
}

impl Aggregation {
    fn evolve(&mut self, row: &dyn RowReader, key: &[RunBoundExpr], agg: &CompiledAggregator) {
        let key_values = key.iter().map(|f| (f)(row)).collect::<Vec<_>>();
        let agg_value = (&agg.expr[0])(row);
        match agg.agg_type {
            AggregatorType::Count => {
                if agg_value == Value::Null {
                    return;
                }
                match self.state.get_mut(&key_values) {
                    Some(current_state) => match current_state {
                        Value::Int(i) => *i = *i + 1i64,
                        _ => {}
                    },
                    None => {
                        self.state.insert(key_values.clone(), Value::Int(1));
                    }
                };
            }
            /*crate::query_planner::AggregatorType::Max => todo!(),
            crate::query_planner::AggregatorType::Min => todo!(),
            crate::query_planner::AggregatorType::Average => todo!(),
            crate::query_planner::AggregatorType::Sum => todo!(),*/
            _ => {}
        };
    }
}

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
        return self.select.len() as u16;
    }
}

impl<'db_file> DbIterator for ProjectionCursor<'db_file> {
    fn next(&mut self) -> Option<&dyn RowReader> {
        let next = self.iterator.next();
        if next.is_none() {
            return None;
        }
        return Some(self);
    }

    fn peek(&self) -> Option<&dyn RowReader> {
        if self.done { None } else { Some(self) }
    }
}
