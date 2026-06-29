use std::fs::File;

use crate::{
    DatabaseSchemas, DbHeader, DbIterator, QueryCursorPageNode, QueryCursorStage,
    QueryExprCompiler, Row, Run, RunnableMeta, Selector,
    Value::Boolean,
    grouping::GroupingCursor,
    parser::{ASTSQLExpr, AstSQL},
    seq_scan::{BasicCursor, SeqScanCursor},
};

pub struct QueryRunner<'db_file> {
    pub file: &'db_file File,
    pub db_schema: DatabaseSchemas,
    pub db_header: DbHeader,
}

impl<'db_file> QueryRunner<'db_file> {
    pub fn new(
        file: &'db_file File,
        db_schema: DatabaseSchemas,
        db_header: DbHeader,
    ) -> QueryRunner<'db_file> {
        QueryRunner {
            file,
            db_schema,
            db_header,
        }
    }

    pub fn start(self, sql: AstSQL) -> Box<dyn DbIterator + 'db_file> {
        let AstSQL::Select {
            fields,
            from,
            where_expr,
            group_by,
        } = sql;
        let table_schema = self
            .db_schema
            .tables
            .iter()
            .find(|x| x.name == from)
            .unwrap();
        let where_expr: Run = match where_expr {
            Some(sql_expr) => QueryExprCompiler::compile_expr(&self.db_schema, &from, &sql_expr),
            None => (
                RunnableMeta {
                    expr: ASTSQLExpr::BooleanLiteral(true),
                    row_index: -1,
                },
                Box::new(|_| Boolean(true)),
            ),
        };
        let result_columns: Vec<_> = fields.clone();

        let current_page = table_schema.first_page(self.file, self.db_header);

        let mut has_groupings = false;
        let selectors = result_columns
            .iter()
            /*.filter(|f| match f {
                SQLExpr::FunctionCall(s, _) if s.eq_ignore_ascii_case("count") => false,
                _ => true,
            }) */
            .enumerate()
            .map(|(i, f)| match f {
                ASTSQLExpr::FunctionCall(s, _) if s.eq_ignore_ascii_case("count") => {
                    //let runner = QueryPlanner::compile_expr(&self.db_schema, &from, &f);
                    //hack
                    has_groupings = true;
                    Selector::Aggregator(f.clone(), i)
                }
                f => {
                    Selector::Runnable(QueryExprCompiler::compile_expr(&self.db_schema, &from, &f))
                }
            })
            .collect::<Vec<_>>();

        let selectors_for_grouping = result_columns
            .iter()
            .enumerate()
            .map(|(i, f)| match &f {
                ASTSQLExpr::FunctionCall(s, _) if s.eq_ignore_ascii_case("count") => {
                    //hack
                    has_groupings = true;
                    Selector::Aggregator(f.clone(), i)
                }
                f => {
                    Selector::Runnable(QueryExprCompiler::compile_expr(&self.db_schema, &from, &f))
                }
            })
            .collect::<Vec<_>>();

        let key_selectors = group_by
            .iter()
            /*.filter(|f| match f {
                SQLExpr::FunctionCall(s, _) if s.eq_ignore_ascii_case("count") => false,
                _ => true,
            }) */
            .map(|f| QueryExprCompiler::compile_expr(&self.db_schema, &from, f))
            .collect::<Vec<_>>();

        let key_selectors_for_grouping = group_by
            .iter()
            .filter(|f| match f {
                ASTSQLExpr::FunctionCall(s, _) if s.eq_ignore_ascii_case("count") => false,
                _ => true,
            })
            .map(|f| QueryExprCompiler::compile_expr(&self.db_schema, &from, f))
            .collect::<Vec<_>>();
        let parsed_page = current_page.parse_page();
        let base = BasicCursor {
            rootpage: 0,
            page_stack: vec![QueryCursorPageNode {
                parent_page: 0,
                next_cell: 0,
                page: current_page,
                parsed: parsed_page,
                is_page_root: true,
            }],
            file: self.file,
            db_header: self.db_header,
            stage: QueryCursorStage::TopLevelLogic,
        };
        let base = SeqScanCursor::new(where_expr, base);

        if has_groupings {
            let grouping = GroupingCursor::new(vec![], Box::new(base), key_selectors_for_grouping);
            return Box::new(grouping);
        } else {
            return Box::new(base);
        }
    }
}
