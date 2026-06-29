use std::{collections::HashSet, fs::File};

use crate::{
    DatabaseSchemas, DbHeader, DbIterator, PageHeader, QueryCursorPageNode, QueryCursorStage,
    QueryExprCompiler, Row, Run, RunnableMeta, Selector, TableSchema,
    Value::Boolean,
    grouping::GroupingCursor,
    parser::{
        ASTSQLExpr::{self, Equals},
        AstSQL,
    },
    query_planner::BoundExpr::{
        BinOp, BooleanLiteral, FunctionCall, Identifier, IntegerLiteral, StringLiteral,
    },
    seq_scan::BasicCursor,
};

#[derive(Clone, Copy, PartialEq, PartialOrd, Ord, Eq, Debug)]
pub enum Operator {
    Equals,
    Gt,
    Gte,
    Lt,
    Lte,
    Plus,
    Minus,
    Multiply,
    Divide,
}

impl Operator {
    fn to_string(&self) -> String {
        match self {
            Operator::Equals => format!("="),
            Operator::Gt => format!(">"),
            Operator::Gte => format!(">="),
            Operator::Lt => format!("<"),
            Operator::Lte => format!("<="),
            Operator::Plus => format!("+"),
            Operator::Minus => format!("-"),
            Operator::Multiply => format!("*"),
            Operator::Divide => format!("/"),
        }
    }
}

#[derive(Clone, Copy, PartialEq, PartialOrd, Ord, Eq, Debug)]
pub struct NodeOutputIndex(pub u16);

#[derive(Clone, PartialEq, PartialOrd, Ord, Eq, Debug)]
pub enum BoundExpr {
    StringLiteral(String),
    IntegerLiteral(i64),
    BooleanLiteral(bool),
    Identifier(NodeOutputIndex),
    BinOp(Box<BoundExpr>, Operator, Box<BoundExpr>),
    FunctionCall(String, Vec<BoundExpr>),
    Aggregator(AggregatorType, Vec<BoundExpr>),
    Asterisk,
    Rowid(NodeOutputIndex),
}

impl BoundExpr {
    pub fn to_string(&self, node_output: &NodeOutput) -> String {
        match self {
            StringLiteral(s) => format!("'{}'", s),
            IntegerLiteral(i) => i.to_string(),
            BooleanLiteral(b) => b.to_string(),
            BoundExpr::Rowid(i) | Identifier(i) => node_output.name_of(*i).to_string(),
            BinOp(lhs, op, rhs) => format!(
                "{} {} {}",
                lhs.to_string(node_output),
                op.to_string(),
                rhs.to_string(node_output)
            ),
            FunctionCall(f, args) => {
                let args_str = args.iter().map(|f: &BoundExpr| f.to_string(node_output));
                format!("{}({})", f, args_str.collect::<Vec<_>>().join(", "))
            }
            BoundExpr::Aggregator(agg_type, args) => {
                let f = match agg_type {
                    AggregatorType::Count => "count",
                    AggregatorType::Max => "max",
                    AggregatorType::Min => "min",
                    AggregatorType::Average => "avg",
                    AggregatorType::Sum => "sum",
                };
                let args_str = args.iter().map(|f: &BoundExpr| f.to_string(node_output));
                format!("{}({})", f, args_str.collect::<Vec<_>>().join(", "))
            }
            BoundExpr::Asterisk => format!("*"),
        }
    }
}

#[derive(Clone, Copy, Eq, PartialEq, Debug)]
pub enum TypeAffinity {
    String,
    Float,
    Integer,
    Boolean,
}

#[derive(Clone, Eq, PartialEq, Debug)]
pub struct NodeOutputColumn {
    pub name: String,
    pub affinity: TypeAffinity,
    pub reads_from_rowid: bool,
}

#[derive(Clone, Eq, PartialEq, Debug)]
pub struct NodeOutput(pub Vec<NodeOutputColumn>);

impl NodeOutput {
    pub fn find(&self, field: &str) -> Option<(NodeOutputIndex, &NodeOutputColumn)> {
        let pos = self
            .0
            .iter()
            .enumerate()
            .find(|(_, NodeOutputColumn { name, .. })| name == field);
        pos.map(|(pos, out)| (NodeOutputIndex(pos as u16), out))
    }

    fn name_of(&self, NodeOutputIndex(idx): NodeOutputIndex) -> &str {
        &self.0[idx as usize].name
    }
    /*fn affinity_of(&self, NodeOutputIndex(idx): NodeOutputIndex) -> TypeAffinity {
        self.0[idx as usize].affinity
    }
    fn reads_from_rowid(&self, NodeOutputIndex(idx): NodeOutputIndex) -> bool {
        self.0[idx as usize].reads_from_rowid
    }*/
}

#[derive(Clone, Copy, PartialEq, PartialOrd, Ord, Eq, Debug)]
pub enum AggregatorType {
    Count,
    Max,
    Min,
    Average,
    Sum,
}

impl AggregatorType {
    fn from_str(s: &str) -> Option<Self> {
        match s.to_lowercase().as_str() {
            "count" => Some(Self::Count),
            "max" => Some(Self::Max),
            "min" => Some(Self::Min),
            "average" => Some(Self::Average),
            "sum" => Some(Self::Sum),
            _ => None,
        }
    }
}

#[derive(Debug)]
pub struct Aggregator {
    pub agg_type: AggregatorType,
    pub expr: Vec<BoundExpr>,
}

#[derive(Debug)]
pub enum PlanNode {
    SeqScan {
        table_schema: TableSchema,
        condition: BoundExpr,
        output: NodeOutput,
        rootpage: u32,
        desired_rowid: Option<u64>,
    },
    IndexScan {
        table_schema: TableSchema,
        index_expr: BoundExpr,
        recheck_condition: BoundExpr,
        output: NodeOutput,
        index_rootpage: u32,
        table_rootpage: u32,
    },
    GroupBy {
        base: Box<PlanNode>,
        key: Vec<BoundExpr>,
        aggregators: Vec<Aggregator>,
        output: NodeOutput,
    },
    Projection {
        base: Box<PlanNode>,
        projector: Vec<BoundExpr>,
        output: NodeOutput,
    },
}

impl PlanNode {
    pub fn get_output(&self) -> &NodeOutput {
        match self {
            PlanNode::IndexScan { output, .. } => output,
            PlanNode::SeqScan { output, .. } => output,
            PlanNode::GroupBy { output, .. } => output,
            PlanNode::Projection { output, .. } => output,
        }
    }

    pub fn explain(&self) -> String {
        self.explain_inner("")
    }

    fn explain_inner(&self, indent: &str) -> String {
        match self {
            PlanNode::SeqScan {
                table_schema,
                condition,
                output,
                rootpage,
                desired_rowid,
                ..
            } => {
                let returns: Vec<_> = output.0.iter().map(|r| r.name.to_string()).collect();

                format!(
                    "{indent}Seq Scan on {} Condition = {} for RowId {:?} Returning {}",
                    table_schema.name,
                    condition.to_string(output),
                    desired_rowid,
                    returns.join(", ")
                )
            }
            PlanNode::GroupBy {
                base,
                key,
                aggregators,
                output,
            } => {
                let base_output = base.get_output();
                let returns: Vec<_> = output.0.iter().map(|r| r.name.to_string()).collect();
                let keys = key
                    .iter()
                    .map(|k| k.to_string(base_output))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!(
                    "{indent}Group by {keys} Returning {} \n{}",
                    returns.join(", "),
                    base.explain_inner(&format!("{indent}    "))
                )
            }
            PlanNode::Projection {
                base,
                projector,
                output,
            } => {
                // let returns: Vec<_> = output.0.iter().map(|r| r.name.to_string()).collect();
                let base_output = base.get_output();
                let keys = projector
                    .iter()
                    .map(|k| k.to_string(base_output))
                    .collect::<Vec<_>>()
                    .join(", ");
                format!(
                    "{indent}Project {keys}\n{}",
                    base.explain_inner(&format!("{indent}    "))
                )
            }
            PlanNode::IndexScan {
                table_schema,
                index_expr,
                recheck_condition,
                output,
                table_rootpage,
                index_rootpage,
            } => {
                let returns: Vec<_> = output.0.iter().map(|r| r.name.to_string()).collect();

                format!(
                    "{indent}Index Scan on {} Condition = {} Recheck = {} Returning {}",
                    table_schema.name,
                    index_expr.to_string(output),
                    recheck_condition.to_string(output),
                    returns.join(", ")
                )
            }
        }
    }
}

pub struct QueryPlanner {
    pub db_schema: DatabaseSchemas,
    pub db_header: DbHeader,
}

fn compile_bound_expr(node_output: &NodeOutput, expr: &ASTSQLExpr) -> BoundExpr {
    match expr {
        ASTSQLExpr::StringLiteral(s) => BoundExpr::StringLiteral(s.to_string()),
        ASTSQLExpr::IntegerLiteral(i) => BoundExpr::IntegerLiteral(*i),
        ASTSQLExpr::BooleanLiteral(b) => BoundExpr::BooleanLiteral(*b),
        ASTSQLExpr::Identifier(i) => {
            let (idx, output) = node_output.find(i).unwrap();
            if output.reads_from_rowid {
                return BoundExpr::Rowid(idx);
            }
            BoundExpr::Identifier(idx)
        }
        ASTSQLExpr::Equals(lhs, rhs) => {
            let lhs = compile_bound_expr(node_output, lhs);
            let rhs = compile_bound_expr(node_output, rhs);
            BoundExpr::BinOp(lhs.into(), Operator::Equals, rhs.into())
        }
        ASTSQLExpr::FunctionCall(f, astsqlexprs) => {
            let agg = AggregatorType::from_str(f.as_str());
            let exprs = astsqlexprs
                .iter()
                .map(|e| compile_bound_expr(node_output, e))
                .collect::<Vec<_>>();
            if let Some(agg) = agg {
                BoundExpr::Aggregator(agg, exprs)
            } else {
                BoundExpr::FunctionCall(f.to_string(), exprs)
            }
        }
        ASTSQLExpr::Asterisk => BoundExpr::Asterisk,
    }
}

impl QueryPlanner {
    pub fn new(db_schema: DatabaseSchemas, db_header: DbHeader) -> Self {
        Self {
            db_schema,
            db_header,
        }
    }

    fn convert_table_to_node_output(table: &TableSchema) -> NodeOutput {
        let mut output = vec![];

        for f in &table.layout.fields {
            let affinity = match f.field_type.as_str() {
                "integer" | "int" => TypeAffinity::Integer,
                "number" | "numeric" | "decimal" | "float" => TypeAffinity::Float,
                "boolean" => TypeAffinity::Boolean,
                _ => TypeAffinity::String,
            };
            //has to be exactly integer, mere affinity doesn't work, int doesnt work
            let reads_from_rowid = f.is_pk && f.field_type.eq_ignore_ascii_case("integer");
            output.push(NodeOutputColumn {
                name: f.name.to_string(),
                affinity,
                reads_from_rowid,
            });
        }

        NodeOutput(output)
    }

    pub fn compile(&self, select: AstSQL) -> PlanNode {
        let AstSQL::Select {
            fields,
            from,
            where_expr,
            group_by,
        } = select;

        let base_table = self
            .db_schema
            .tables
            .iter()
            .find(|t| t.name == from)
            .unwrap();

        let node_output = QueryPlanner::convert_table_to_node_output(base_table);

        let compiled_projection: Vec<_> = fields
            .iter()
            .map(|e| compile_bound_expr(&node_output, e))
            .collect();

        let all_keys_compiled: Vec<_> = group_by
            .iter()
            .map(|e| compile_bound_expr(&node_output, e))
            .collect();

        let condition = if let Some(where_expr) = &where_expr {
            compile_bound_expr(&node_output, where_expr)
        } else {
            BoundExpr::BooleanLiteral(true)
        };

        //try to find an index compatible expression.
        //For now only = supported, only one field
        let index_expr = if let Some(ASTSQLExpr::Equals(lhs, rhs)) = &where_expr {
            match (&**lhs, &**rhs) {
                (ASTSQLExpr::Identifier(id), ASTSQLExpr::StringLiteral(s)) => {
                    let found_index = base_table
                        .indices
                        .iter()
                        .find(|f| f.fields == &[id.as_str()]);
                    if let Some(index) = found_index {
                        Some((
                            compile_bound_expr(&node_output, &ASTSQLExpr::StringLiteral(s.clone())),
                            index,
                        ))
                    } else {
                        None
                    }
                }
                _ => None,
            }
        } else {
            None
        };

        let desired_rowid = match &condition {
            BinOp(lhs, operator, rhs) => match (&**lhs, *operator, &**rhs) {
                (BoundExpr::Rowid(_), Operator::Equals, BoundExpr::IntegerLiteral(i)) => {
                    Some(*i as u64)
                }
                _ => None,
            },
            _ => None,
        };

        let mut base_node = if let Some((index_expr, index)) = index_expr {
            PlanNode::IndexScan {
                table_schema: base_table.clone(),
                index_expr: index_expr,
                recheck_condition: condition,
                output: node_output,
                index_rootpage: index.rootpage,
                table_rootpage: base_table.rootpage,
            }
        } else {
            PlanNode::SeqScan {
                table_schema: base_table.clone(),
                condition: condition,
                desired_rowid,
                output: node_output,
                rootpage: base_table.rootpage,
            }
        };

        let is_any_agg_used = compiled_projection.iter().any(|f| match f {
            BoundExpr::Aggregator(_, _) => true,
            _ => false,
        });

        if is_any_agg_used {
            base_node = self.stack_group_by(base_node, &all_keys_compiled, &compiled_projection)
        }

        let new_output = base_node.get_output();

        //compile the projection

        //recompile the selectors
        let mut recompiled_projectors = vec![];
        let mut projection_output: Vec<NodeOutputColumn> = vec![];
        for f in fields.iter() {
            match f {
                ASTSQLExpr::StringLiteral(_) => {
                    projection_output.push(NodeOutputColumn {
                        name: f.to_string(),
                        affinity: TypeAffinity::String,
                        reads_from_rowid: false,
                    });
                    recompiled_projectors.push(compile_bound_expr(&new_output, f));
                }
                ASTSQLExpr::IntegerLiteral(_) => {
                    projection_output.push(NodeOutputColumn {
                        name: f.to_string(),
                        affinity: TypeAffinity::Integer,
                        reads_from_rowid: false,
                    });
                    recompiled_projectors.push(compile_bound_expr(&new_output, f));
                }
                ASTSQLExpr::BooleanLiteral(_) => {
                    projection_output.push(NodeOutputColumn {
                        name: f.to_string(),
                        affinity: TypeAffinity::Boolean,
                        reads_from_rowid: false,
                    });
                    recompiled_projectors.push(compile_bound_expr(&new_output, f));
                }
                ASTSQLExpr::Identifier(i) => {
                    let (_, found) = new_output.find(i).expect("field to exist");
                    projection_output.push(found.clone());
                    recompiled_projectors.push(compile_bound_expr(&new_output, f));
                }
                Equals(lhs, rhs) => {
                    let compiled_lhs = compile_bound_expr(&new_output, lhs);
                    let compiled_rhs = compile_bound_expr(&new_output, rhs);
                    let bound = BoundExpr::BinOp(
                        compiled_lhs.into(),
                        Operator::Equals,
                        compiled_rhs.into(),
                    );

                    projection_output.push(NodeOutputColumn {
                        name: bound.to_string(&new_output),
                        affinity: TypeAffinity::String,
                        reads_from_rowid: false,
                    });
                    recompiled_projectors.push(bound);
                }
                ASTSQLExpr::FunctionCall(_, _) => {
                    let compiled = compile_bound_expr(&new_output, f);
                    projection_output.push(NodeOutputColumn {
                        name: compiled.to_string(&new_output),
                        affinity: TypeAffinity::String,
                        reads_from_rowid: false,
                    });
                    recompiled_projectors.push(compiled);
                }
                ASTSQLExpr::Asterisk => {
                    todo!()
                }
            }
        }

        PlanNode::Projection {
            base: base_node.into(),
            projector: recompiled_projectors,
            output: NodeOutput(projection_output),
        }
    }

    fn stack_group_by(
        &self,
        base: PlanNode,
        key: &[BoundExpr],
        selectors: &[BoundExpr],
    ) -> PlanNode {
        let base_output = base.get_output();

        let mut key_and_selectors = key.to_vec();
        key_and_selectors.extend(selectors.to_vec());

        let unique_exprs = unique_expressions(&key_and_selectors, true);
        drop(key_and_selectors);

        let mut outputs = vec![];

        let mut aggs = vec![];
        for selector in unique_exprs {
            match selector {
                BoundExpr::Aggregator(aggregator_type, ref bound_exprs) => {
                    aggs.push(Aggregator {
                        agg_type: aggregator_type,
                        expr: bound_exprs.to_vec(),
                    });
                    outputs.push(NodeOutputColumn {
                        name: selector.to_string(base_output),
                        affinity: TypeAffinity::String, //@TODO infer expr of type, not too important in sqlite
                        reads_from_rowid: false,        //the groupby result is fully materialized
                    });
                }
                BoundExpr::Identifier(id) => {
                    let output = &base_output.0[id.0 as usize];

                    outputs.push(NodeOutputColumn {
                        name: output.name.to_string(),
                        affinity: output.affinity,
                        reads_from_rowid: false, //the groupby result is fully materialized
                    });
                }
                _ => {}
            }
        }

        PlanNode::GroupBy {
            base: base.into(),
            key: key.to_vec(),
            aggregators: aggs,
            output: NodeOutput(outputs),
        }
    }
}

fn unique_expressions(expr: &[BoundExpr], allow_aggregates: bool) -> Vec<BoundExpr> {
    let mut result: Vec<BoundExpr> = vec![];

    for e in expr {
        match e {
            BoundExpr::BinOp(lhs, _, rhs) => {
                let exprs = [*lhs.clone(), *rhs.clone()];
                let unique = unique_expressions(&exprs, allow_aggregates);
                for u in unique {
                    if !result.contains(&u) {
                        result.push(u);
                    }
                }
            }
            f @ BoundExpr::Aggregator(_, args) => {
                if !allow_aggregates {
                    panic!("aggregates not allowed inside other aggregates")
                }
                let unique = unique_expressions(&args, false);
                for u in unique {
                    if !result.contains(&u) {
                        result.push(u);
                    }
                }
                if !result.contains(f) {
                    result.push(f.clone());
                }
            }
            f @ BoundExpr::FunctionCall(_, astsqlexprs) => {
                let unique = unique_expressions(&astsqlexprs, true);
                for u in unique {
                    if !result.contains(&u) {
                        result.push(u);
                    }
                }
                if !result.contains(f) {
                    result.push(f.clone());
                }
            }
            _ => {
                if !result.contains(&e) {
                    result.push(e.clone());
                }
            }
        }
    }
    result
}
