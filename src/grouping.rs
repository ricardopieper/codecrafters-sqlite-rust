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

pub struct GroupingCursor<'db_file> {
    aggregators: Vec<CompiledAggregator>,
    iterator: Box<dyn DbIterator + 'db_file>,
    key: Vec<RunBoundExpr>,
    started: bool,
    current_row: usize,
    final_result: Vec<Vec<Value>>,
    done: bool,
}

impl<'db_file> GroupingCursor<'db_file> {
    pub fn new(
        key: Vec<RunBoundExpr>,
        aggregators: Vec<CompiledAggregator>,
        iterator: Box<dyn DbIterator + 'db_file>,
    ) -> Self {
        Self {
            aggregators,
            iterator,
            started: false,
            current_row: 0,
            final_result: vec![],
            key,
            done: false,
        }
    }

    pub fn run(&mut self) {
        if self.started {
            return;
        };
        self.current_row = 0;
        self.started = true;
        //let agg_selectors = self.aggregators;

        let mut agg_states = self
            .aggregators
            .iter()
            .map(|_| Aggregation {
                state: HashMap::new(),
            })
            .collect::<Vec<_>>();

        //let mut first_row = None;

        while let Some(row) = self.iterator.next() {
            for (index_in_state, agg_state) in agg_states.iter_mut().enumerate() {
                let agg = &mut self.aggregators[index_in_state];

                agg_state.evolve(row, &self.key, &agg);
            }
        }

        let mut full_result: Vec<Vec<Value>> = vec![];
        //build the end result. Find all different keys that got computed. Each one will become a row

        /*for agg in agg_states {
            for k in agg.state.keys() {
                all_keys.push((agg.column_index, k.clone()));
            }
        }*/

        for agg in agg_states.iter() {
            //1 - try to find the row for this key
            for (k, v) in agg.state.iter() {
                let row = full_result.iter_mut().find(|r| &r[0..k.len()] == k);
                //if we found the row
                if let Some(r) = row {
                    r.push(v.clone());
                    //replace the placeholder value
                    //let mut cloned_row = first_row.clone();
                    /*r.selected_results[agg.column_index] = v.clone();
                    for (field_in_projection, field_in_groupby) in
                        where_projection_matches_groupby.iter()
                    {
                        r.selected_results[*field_in_projection] = k[*field_in_groupby].clone()
                    }*/
                } else {
                    /*let mut cloned_row = first_row.clone();
                    cloned_row.selected_results[agg.column_index] = v.clone();
                    for (field_in_projection, field_in_groupby) in
                        where_projection_matches_groupby.iter()
                    {
                        cloned_row.selected_results[*field_in_projection] =
                            k[*field_in_groupby].clone()
                    }*/
                    let mut row = k.clone();
                    row.push(v.clone());
                    full_result.push(row)
                }
            }
        }

        self.final_result = full_result;
    }
}

impl<'db_file> RowReader for GroupingCursor<'db_file> {
    fn get(&self, field: usize) -> Value {
        self.final_result[self.current_row][field].clone()
    }

    fn rowid(&self) -> i64 {
        panic!("No rowid on GroupingCursor")
    }

    fn num_fields(&self) -> u16 {
        if self.final_result.len() == 0 {
            return 0;
        }
        self.final_result[self.current_row].len() as u16
    }
}

impl<'db_file> DbIterator for GroupingCursor<'db_file> {
    fn next(&mut self) -> Option<&dyn RowReader> {
        if self.done {
            return None;
        }
        let was_started = self.started;
        self.run();
        if was_started {
            self.current_row += 1;
        };
        if self.current_row > self.final_result.len() - 1 {
            self.done = true;
            return None;
        }
        return Some(self);
    }

    fn peek(&self) -> Option<&dyn RowReader> {
        if self.done {
            return None;
        }
        return Some(self);
    }
}
