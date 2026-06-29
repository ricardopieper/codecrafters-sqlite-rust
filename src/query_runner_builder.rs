use std::fs::File;

use crate::{
    DatabaseSchemas, DbHeader, DbIterator, Page, QueryCursorPageNode, QueryCursorStage,
    QueryExprCompiler, Run, RunBoundExpr, RunnableMeta, Selector,
    Value::{self, Boolean},
    grouping::{CompiledAggregator, GroupingCursor},
    index_scan::IndexScanCursorNew,
    parser::{ASTSQLExpr, AstSQL},
    projection::ProjectionCursor,
    query_planner::{BoundExpr, NodeOutput, Operator, PlanNode, QueryPlanner},
    seq_scan::{BasicCursor, SeqScanCursorNew},
};

pub struct QueryRunnerBuilder<'db_file> {
    pub file: &'db_file File,
    pub db_schema: DatabaseSchemas,
    pub db_header: DbHeader,
}

impl<'db_file> QueryRunnerBuilder<'db_file> {
    pub fn new(file: &'db_file File, db_schema: DatabaseSchemas, db_header: DbHeader) -> Self {
        Self {
            file,
            db_schema,
            db_header,
        }
    }

    fn compile_bound_expr(sql_expr: &BoundExpr) -> RunBoundExpr {
        match sql_expr {
            BoundExpr::StringLiteral(l) => {
                let cloned: std::rc::Rc<str> = std::rc::Rc::from(l.as_str());
                return Box::new(move |_| { Value::String(cloned.clone())});
            }
            BoundExpr::IntegerLiteral(l) => {
                let copied = *l;
                return Box::new(move |_| Value::Int(copied));
            }
            BoundExpr::BooleanLiteral(l) => {
                let copied = *l;
                return Box::new(move |_| Value::Boolean(copied));
            }
            BoundExpr::Identifier(id) => {

                let copied = id.0 as usize;

                return Box::new(move |qr| { qr.get(copied) } );
            }
            BoundExpr::BinOp(lhs, op, rhs) => {
                let compiled_lhs = QueryRunnerBuilder::compile_bound_expr(lhs);
                let compiled_rhs = QueryRunnerBuilder::compile_bound_expr(rhs);
                let op_copy = *op;
                return Box::new(move |r| {
                    let lhs = compiled_lhs(r);
                    let rhs = compiled_rhs(r);
                    if op_copy != Operator::Equals {
                        unimplemented!()
                    }
                    Value::Boolean(lhs == rhs)
                });
            }
            BoundExpr::Rowid(_) => {
                return Box::new(move |qr| Value::Int(qr.rowid()));
            }
            BoundExpr::Asterisk => {
                //TODO properly implement asterisk
                return Box::new(move |_| Value::Int(1));
            },
            _ => unimplemented!("{sql_expr:?}"),
        }
    }

    fn compile_bound_expr_for_projection(
        sql_expr: &BoundExpr,
        source: &NodeOutput,
    ) -> RunBoundExpr {
        match sql_expr {
            BoundExpr::StringLiteral(l) => {
                let cloned: std::rc::Rc<str> = std::rc::Rc::from(l.as_str());
                return Box::new(move |_| Value::String(cloned.clone()));
            }
            BoundExpr::IntegerLiteral(l) => {
                let copied = *l;
                return Box::new(move |_| Value::Int(copied));
            }
            BoundExpr::BooleanLiteral(l) => {
                let copied = *l;
                return Box::new(move |_| Value::Boolean(copied));
            }
            BoundExpr::Identifier(id) => {
                let copied = id.0 as usize;
                return Box::new(move |qr| qr.get(copied));
            }
            BoundExpr::BinOp(lhs, op, rhs) => {
                let compiled_lhs =
                    QueryRunnerBuilder::compile_bound_expr_for_projection(lhs, source);
                let compiled_rhs =
                    QueryRunnerBuilder::compile_bound_expr_for_projection(rhs, source);
                let op_copy = *op;
                return Box::new(move |r| {
                    let lhs = compiled_lhs(r);
                    let rhs = compiled_rhs(r);
                    if op_copy != Operator::Equals {
                        unimplemented!()
                    }
                    Value::Boolean(lhs == rhs)
                });
            }
            BoundExpr::Rowid(_) => {
                return Box::new(move |qr| Value::Int(qr.rowid()));
            }
            sql_expr => {
                let as_str = sql_expr.to_string(source);

                //HACK:
                //try to find a column with this exact string rep
                if let Some((index, _)) = source.find(&as_str) {
                    let copied = index.0 as usize;

                    return Box::new(move |qr| qr.get(copied));
                } else {
                    unimplemented!("{sql_expr:?}")
                }
            }
        }
    }

    pub fn build(&self, plan: &PlanNode) -> Box<dyn DbIterator + 'db_file> {
        match plan {
            PlanNode::SeqScan {
                table_schema,
                condition,
                rootpage,
                desired_rowid,
                ..
            } => {
                let condition_compiled = QueryRunnerBuilder::compile_bound_expr(condition);
                let page = table_schema.first_page(self.file, self.db_header);
                let parsed = page.parse_page();
                let basic_cursor = BasicCursor {
                    rootpage: *rootpage,
                    page_stack: vec![QueryCursorPageNode {
                        parent_page: 0,
                        next_cell: 0,
                        current_cell: 0,
                        page: page,
                        parsed: parsed,
                        is_page_root: true,
                    }],
                    stage: QueryCursorStage::TopLevelLogic,
                    file: self.file,
                    db_header: self.db_header,
                };
                return Box::new(SeqScanCursorNew::new(
                    condition_compiled,
                    basic_cursor,
                    *desired_rowid,
                ));
            }
            PlanNode::IndexScan {
                table_schema,
                index_expr,
                recheck_condition,
                index_rootpage,
                table_rootpage,
                ..
            } => {
                let condition_compiled = QueryRunnerBuilder::compile_bound_expr(recheck_condition);
                let index_compiled = QueryRunnerBuilder::compile_bound_expr(index_expr);
                let table_page = table_schema.first_page(self.file, self.db_header);
                let table_parsed = table_page.parse_page();

                let table_basic_cursor = BasicCursor {
                    rootpage: *table_rootpage,
                    page_stack: vec![QueryCursorPageNode {
                        parent_page: 0,
                        next_cell: 0,
                        current_cell: 0,
                        page: table_page,
                        parsed: table_parsed,
                        is_page_root: true,
                    }],
                    stage: QueryCursorStage::TopLevelLogic,
                    file: self.file,
                    db_header: self.db_header,
                };
                let index_page = Page::read(self.file, self.db_header, *index_rootpage);
                let index_parsed = index_page.parse_page();

                let index_basic_cursor = BasicCursor {
                    rootpage: *index_rootpage,
                    page_stack: vec![QueryCursorPageNode {
                        parent_page: 0,
                        next_cell: 0,
                        current_cell: 0,
                        page: index_page,
                        parsed: index_parsed,
                        is_page_root: true,
                    }],
                    stage: QueryCursorStage::TopLevelLogic,
                    file: self.file,
                    db_header: self.db_header,
                };

                return Box::new(IndexScanCursorNew::new(
                    Box::new(|_| Value::Boolean(true)),
                    index_compiled,
                    index_basic_cursor,
                    SeqScanCursorNew::new(condition_compiled, table_basic_cursor, None),
                ));
            }
            PlanNode::GroupBy {
                base,
                key,
                aggregators,
                ..
            } => {
                let compiled_base = self.build(base);
                let key: Vec<RunBoundExpr> = key
                    .iter()
                    .map(|k| QueryRunnerBuilder::compile_bound_expr(k))
                    .collect();

                let aggs = aggregators
                    .iter()
                    .map(|a| CompiledAggregator {
                        agg_type: a.agg_type,
                        expr: a
                            .expr
                            .iter()
                            .map(|k| QueryRunnerBuilder::compile_bound_expr(k))
                            .collect(),
                    })
                    .collect();

                return Box::new(GroupingCursor::new(key, aggs, compiled_base));
            }
            PlanNode::Projection {
                base, projector, ..
            } => {
                let base_output = base.get_output();
                let compiled_base = self.build(base);
                let select: Vec<RunBoundExpr> = projector
                    .iter()
                    .map(|k| QueryRunnerBuilder::compile_bound_expr_for_projection(k, base_output))
                    .collect();

                return Box::new(ProjectionCursor::new(select, compiled_base));
            }
        }
    }
}
