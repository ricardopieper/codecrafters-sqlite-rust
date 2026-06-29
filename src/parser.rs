use anyhow::{Result, bail};
use nom::AsBytes;
use nom::AsChar;
use nom::HexDisplay;
use nom::IResult;
use nom::Parser;
use nom::branch::alt;
use nom::bytes::complete::tag;
use nom::bytes::complete::tag_no_case;
use nom::bytes::complete::take_while;
use nom::bytes::complete::take_while1;
use nom::character::complete::alpha1;
use nom::character::complete::alphanumeric1;
use nom::character::complete::digit1;
use nom::character::complete::multispace0;
use nom::character::complete::multispace1;
use nom::character::complete::space1;
use nom::combinator::opt;
use nom::combinator::recognize;
use nom::combinator::value;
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

use crate::parser::ASTSQLExpr::Asterisk;
use crate::parser::ASTSQLExpr::BooleanLiteral;
use crate::parser::ASTSQLExpr::Equals;
use crate::parser::ASTSQLExpr::FunctionCall;
use crate::parser::ASTSQLExpr::Identifier;
use crate::parser::ASTSQLExpr::IntegerLiteral;
use crate::parser::ASTSQLExpr::StringLiteral;

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum ASTSQLExpr {
    StringLiteral(String),
    IntegerLiteral(i64),
    BooleanLiteral(bool),
    Identifier(String),
    Equals(Box<ASTSQLExpr>, Box<ASTSQLExpr>),
    FunctionCall(String, Vec<ASTSQLExpr>),
    Asterisk,
}

impl ASTSQLExpr {
    pub fn to_string(&self) -> String {
        match self {
            StringLiteral(s) => format!("'{}'", s),
            IntegerLiteral(i) => i.to_string(),
            BooleanLiteral(b) => b.to_string(),
            Identifier(i) => i.to_string(),
            Equals(lhs, rhs) => format!("{} = {}", lhs.to_string(), rhs.to_string()),
            FunctionCall(f, args) => {
                let args_str = args.iter().map(|f: &ASTSQLExpr| f.to_string());
                format!("{}({})", f, args_str.collect::<Vec<_>>().join(", "))
            }
            Asterisk => format!("*"),
        }
    }
}

#[derive(Eq, PartialEq, Debug, Clone)]
pub enum AstSQL {
    Select {
        fields: Vec<ASTSQLExpr>,
        from: String,
        where_expr: Option<ASTSQLExpr>,
        group_by: Vec<ASTSQLExpr>,
    },
}

#[derive(Eq, PartialEq, Debug, Clone)]
pub struct FieldDefinition {
    pub name: String,
    pub field_type: String,
    pub is_pk: bool,
    pub is_autoincrement: bool,
    pub is_not_null: bool,
}

#[derive(Eq, PartialEq, Debug, Clone)]
pub struct TableDeclaration {
    pub table_name: String,
    pub fields: Vec<FieldDefinition>,
}

#[derive(Eq, PartialEq, Debug, Clone)]
pub struct IndexDeclaration {
    pub index_name: String,
    pub table_name: String,
    pub fields: Vec<String>,
}

fn identifier(input: &str) -> IResult<&str, &str, VerboseError<&str>> {
    alt((
        recognize((
            alt((alpha1, tag("_"))),
            many0(alt((alphanumeric1, tag("_")))),
        )),
        delimited(
            tag("\""),
            recognize((
                alt((alpha1, tag("_"))),
                many0(alt((alphanumeric1, tag("_"), space1))),
            )),
            tag("\""),
        ),
    ))
    .parse(input)
}

pub fn parse_sql_select(input: &str) -> IResult<&str, AstSQL, VerboseError<&str>> {
    //let field = preceded(multispace0, alt((tag_no_case("count(*)"), identifier)));

    let fields_parser = separated_list1(tag(","), parse_sql_expr);

    preceded(
        (multispace0, tag_no_case("select")),
        separated_pair(
            fields_parser,
            (multispace1, tag_no_case("from"), multispace1),
            identifier,
        ),
    )
    .and(opt(((multispace1, tag_no_case("where")), parse_sql_expr)))
    .and(opt((
        (multispace1, tag_no_case("group by")),
        separated_list1(tag(","), parse_sql_expr),
    )))
    .map(|(((fields, table), where_exp), groupby)| AstSQL::Select {
        fields: fields.into_iter().collect(),
        from: table.to_string(),
        where_expr: match where_exp {
            Some(((_, _), expr)) => Some(expr),
            None => None,
        },
        group_by: match groupby {
            Some(((_, _), expr)) => expr,
            None => vec![],
        },
    })
    .parse(input)
}

pub fn parse_sql_create_table(input: &str) -> IResult<&str, TableDeclaration, VerboseError<&str>> {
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
        .map(|(table_name, table)| TableDeclaration {
            table_name: table_name.to_string(),
            fields: table
                .iter()
                .map(|(field, ty, pk, autoinc, nullability)| FieldDefinition {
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

pub enum DataDefinition {
    Table(TableDeclaration),
    Index(IndexDeclaration),
}

pub fn parse_sql_ddl(input: &str) -> IResult<&str, DataDefinition, VerboseError<&str>> {
    alt((
        parse_sql_create_table.map(|t| DataDefinition::Table(t)),
        parse_sql_create_index.map(|i| DataDefinition::Index(i)),
    ))
    .parse(input)
}

pub fn value_expr<'a>(input: &str) -> IResult<&str, ASTSQLExpr, VerboseError<&str>> {
    let integer_literal = digit1.map(|digits: &str| IntegerLiteral(digits.parse::<i64>().unwrap()));

    let string_literal = delimited(tag("'"), take_while(|c| c != '\''), tag("'"))
        .map(|p: &str| StringLiteral(p.to_string()));

    let identifier_or_bools = recognize((
        alt((alpha1, tag("_"))),
        many0(alt((alphanumeric1, tag("_")))),
    ))
    .map(|p: &str| match p.to_lowercase().as_str() {
        "true" => BooleanLiteral(true),
        "false" => BooleanLiteral(false),
        _ => Identifier(p.to_string()),
    });

    let mut values = preceded(
        multispace0,
        alt((string_literal, identifier_or_bools, integer_literal)),
    );

    return values.parse(input);
}

pub fn unwrap_or_print_error<'a, T>(
    query: &str,
    result: IResult<&'a str, T, VerboseError<&str>>,
) -> T
where
    T: std::fmt::Debug,
{
    match result {
        Ok((leftover_input, output)) => {
            if leftover_input.trim() != "" {
                panic!(
                    "Leftover from parsing \"{query}\": \"{leftover_input}\". Parsed: {output:?}"
                )
            }
            output
        }
        Err(e) => match e {
            nom::Err::Incomplete(needed) => panic!("Needed: {needed:?}"),
            nom::Err::Error(e) | nom::Err::Failure(e) => {
                let err_dbg = format!("{e:?}");
                let human_readable = convert_error(query, e);
                panic!("Failed!\n{human_readable}\n{err_dbg}")
            }
        },
    }
}

pub fn parse_sql_expr(input: &str) -> IResult<&str, ASTSQLExpr, VerboseError<&str>> {
    let binop_eq = separated_pair(value_expr, preceded(multispace0, tag("=")), parse_sql_expr)
        .map(|(lhs, rhs): (ASTSQLExpr, ASTSQLExpr)| Equals(Box::new(lhs), Box::new(rhs)));

    let fcall = terminated(
        preceded(multispace0, identifier).and(preceded(
            ws(tag("(")),
            separated_list0(ws(tag(",")), parse_sql_expr),
        )),
        preceded(multispace0, tag(")")),
    )
    .map(|(fname, args)| FunctionCall(fname.to_string(), args));

    let asterisk = value(Asterisk, ws(tag("*")));

    let mut alternatives = preceded(multispace0, alt((binop_eq, fcall, value_expr, asterisk)));

    return alternatives.parse(input);
}

pub fn ws<'a, O, E: ParseError<&'a str>, F>(inner: F) -> impl Parser<&'a str, Output = O, Error = E>
where
    F: Parser<&'a str, Output = O, Error = E>,
{
    delimited(multispace0, inner, multispace0)
}

pub fn parse_sql_create_index(input: &str) -> IResult<&str, IndexDeclaration, VerboseError<&str>> {
    let create_index_prefix = (tag_no_case("create"), multispace1, tag_no_case("index"));
    let create_index = ws(create_index_prefix);

    let create_index_with_name = context(
        "index name",
        preceded(create_index, preceded(multispace0, identifier)),
    );
    let create_index_with_name_and_table_name = separated_pair(
        preceded(multispace0, create_index_with_name),
        preceded(multispace1, tag_no_case("on")),
        preceded(multispace1, identifier),
    );

    let table_parse = separated_pair(
        create_index_with_name_and_table_name,
        (multispace0, tag("("), multispace0),
        context("index fields", separated_list0(ws(tag(",")), identifier)),
    );

    let end_parse = terminated(table_parse, (multispace0, tag(")"), multispace0));

    end_parse
        .map(|((index_name, table_name), fields)| IndexDeclaration {
            index_name: index_name.to_string(),
            table_name: table_name.to_string(),
            fields: fields.iter().map(|x| x.to_string()).collect(),
        })
        .parse(input)
}

#[cfg(test)]
mod test {

    use nom_language::error::convert_error;

    use crate::parser::{
        ASTSQLExpr::{self, *},
        AstSQL::{self, Select},
        FieldDefinition, IndexDeclaration, TableDeclaration, identifier, parse_sql_create_index,
        parse_sql_create_table, parse_sql_expr, parse_sql_select, unwrap_or_print_error,
    };

    #[test]
    fn parse_binop_call() {
        let text = "sum(1 = 1)";
        let result = parse_sql_expr(text);

        assert_eq!(
            unwrap_or_print_error(text, result),
            FunctionCall(
                "sum".to_string(),
                vec![Equals(IntegerLiteral(1).into(), IntegerLiteral(1).into())]
            )
        )
    }

    #[test]
    fn parse_call() {
        let text = "count()";
        let result = parse_sql_expr(text);

        assert_eq!(
            unwrap_or_print_error(text, result),
            FunctionCall("count".to_string(), vec![])
        )
    }

    #[test]
    fn parse_call_with_arg() {
        let text = "count(1)";
        let result = parse_sql_expr(text);

        assert_eq!(
            unwrap_or_print_error(text, result),
            FunctionCall("count".to_string(), vec![IntegerLiteral(1)])
        )
    }

    #[test]
    fn parse_call_with_asterisk() {
        let text = "count(*)";
        let result = parse_sql_expr(text);

        assert_eq!(
            unwrap_or_print_error(text, result),
            FunctionCall("count".to_string(), vec![Asterisk])
        )
    }

    #[test]
    fn test_sql_parse_create_index_companies() {
        let input = "CREATE INDEX idx_companies_country on companies (country)";
        let result = parse_sql_create_index(input);

        assert_eq!(
            unwrap_or_print_error(input, result),
            IndexDeclaration {
                index_name: "idx_companies_country".to_string(),
                table_name: "companies".to_string(),
                fields: vec!["country".to_string()]
            }
        );
    }

    #[test]
    fn test_sql_expr_parsing() {
        let (leftover_input, output) = parse_sql_select("select count(1) from table").unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            Select {
                fields: vec![FunctionCall("count".to_string(), vec![IntegerLiteral(1)])],
                from: "table".to_string(),
                where_expr: None,
                group_by: vec![]
            }
        )
    }

    #[test]
    fn test_sql_expr_binop_fcall_parsing() {
        let (leftover_input, output) = parse_sql_select("select count(1 = 1) from table").unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            Select {
                fields: vec![FunctionCall(
                    "count".to_string(),
                    vec![Equals(IntegerLiteral(1).into(), IntegerLiteral(1).into())]
                )],
                from: "table".to_string(),
                where_expr: None,
                group_by: vec![]
            }
        )
    }

    #[test]
    fn test_sql_parsing() {
        let (leftover_input, output) = parse_sql_select("select field from table").unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            Select {
                fields: vec![Identifier("field".to_string())],
                from: "table".to_string(),
                where_expr: None,
                group_by: vec![]
            }
        )
    }

    #[test]
    fn test_sql_parsing_fields_underscore() {
        let (leftover_input, output) =
            parse_sql_select("select eye_color from superheroes").unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            Select {
                fields: vec![Identifier("eye_color".to_string())],
                from: "superheroes".to_string(),
                where_expr: None,
                group_by: vec![]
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
            Select {
                fields: vec![
                    Identifier("field1".to_string()),
                    Identifier("field2".to_string())
                ],
                from: "table".to_string(),
                where_expr: None,
                group_by: vec![]
            }
        )
    }

    #[test]
    fn test_sql_parsing_many_fields_with_where() {
        let (leftover_input, output) =
            parse_sql_select("select field1, field2 from table where field1 = 'test'").unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            Select {
                fields: vec![
                    Identifier("field1".to_string()),
                    Identifier("field2".to_string())
                ],
                from: "table".to_string(),
                where_expr: Some(Equals(
                    Identifier("field1".into()).into(),
                    StringLiteral("test".into()).into()
                )),
                group_by: vec![]
            }
        )
    }

    #[test]
    fn test_sql_parsing_many_fields_with_where_and_group() {
        let (leftover_input, output) = parse_sql_select(
            "select field1, field2 from table where field1 = 'test' group by field2",
        )
        .unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            Select {
                fields: vec![
                    Identifier("field1".to_string()),
                    Identifier("field2".to_string())
                ],
                from: "table".to_string(),
                where_expr: Some(Equals(
                    Identifier("field1".into()).into(),
                    StringLiteral("test".into()).into()
                )),
                group_by: vec![Identifier("field2".into())]
            }
        )
    }

    #[test]
    fn test_sql_parsing_many_fields_without_where_and_with_group() {
        let (leftover_input, output) =
            parse_sql_select("select field1, field2 from table group by field2").unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            Select {
                fields: vec![
                    Identifier("field1".to_string()),
                    Identifier("field2".to_string())
                ],
                from: "table".to_string(),
                where_expr: None,
                group_by: vec![Identifier("field2".into())]
            }
        )
    }

    #[test]
    fn parse_expr_compare_field_to_str() {
        let text = "field='test'";
        let result = parse_sql_expr(text);

        assert_eq!(
            unwrap_or_print_error(text, result),
            Equals(
                Identifier("field".to_string()).into(),
                StringLiteral("test".to_string()).into()
            )
        )
    }

    #[test]
    fn parse_expr_compare_field_to_str_with_spaces() {
        let text = " field = 'test' ";
        let result = parse_sql_expr(text);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, " ");
                //assert_eq!(output, "=")
                assert_eq!(
                    output,
                    Equals(
                        Identifier("field".to_string()).into(),
                        StringLiteral("test".to_string()).into()
                    )
                )
            }
            Err(e) => match e {
                nom::Err::Incomplete(needed) => panic!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(text, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn parse_expr_recursive() {
        let text = " field = 'test' = 'test2' ";
        let result = parse_sql_expr(text);

        assert_eq!(
            unwrap_or_print_error(text, result),
            Equals(
                Identifier("field".to_string()).into(),
                Equals(
                    StringLiteral("test".to_string()).into(),
                    StringLiteral("test2".to_string()).into()
                )
                .into()
            )
        )
    }

    #[test]
    fn test_sql_parse_create_table_oranges() {
        let input = "CREATE TABLE oranges (
	id integer primary key autoincrement,
	name text,
	description text
)";
        let result = parse_sql_create_table(input);

        assert_eq!(
            unwrap_or_print_error(input, result),
            TableDeclaration {
                table_name: "oranges".to_string(),
                fields: vec![
                    FieldDefinition {
                        name: "id".to_string(),
                        field_type: "integer".to_string(),
                        is_pk: true,
                        is_autoincrement: true,
                        is_not_null: false
                    },
                    FieldDefinition {
                        name: "name".to_string(),
                        field_type: "text".to_string(),
                        is_pk: false,
                        is_autoincrement: false,
                        is_not_null: false
                    },
                    FieldDefinition {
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

    #[test]
    fn test_sql_parse_create_table_apples() {
        let input = "CREATE TABLE apples(
	id integer primary key autoincrement,
	name text,
	color text)";
        let result = parse_sql_create_table(input);

        assert_eq!(
            unwrap_or_print_error(input, result),
            TableDeclaration {
                table_name: "apples".to_string(),
                fields: vec![
                    FieldDefinition {
                        name: "id".to_string(),
                        field_type: "integer".to_string(),
                        is_pk: true,
                        is_autoincrement: true,
                        is_not_null: false
                    },
                    FieldDefinition {
                        name: "name".to_string(),
                        field_type: "text".to_string(),
                        is_pk: false,
                        is_autoincrement: false,
                        is_not_null: false
                    },
                    FieldDefinition {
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

    #[test]
    fn test_sql_parse_create_table_one_field_only_inline() {
        let input = "CREATE TABLE apples(id integer primary key autoincrement)";
        let result = parse_sql_create_table(input);

        assert_eq!(
            unwrap_or_print_error(input, result),
            TableDeclaration {
                table_name: "apples".to_string(),
                fields: vec![FieldDefinition {
                    name: "id".to_string(),
                    field_type: "integer".to_string(),
                    is_pk: true,
                    is_autoincrement: true,
                    is_not_null: false
                }]
            }
        )
    }

    #[test]
    fn test_sql_parse_create_table_no_fields() {
        let input = "CREATE TABLE apples()";
        let result = parse_sql_create_table(input);

        assert_eq!(
            unwrap_or_print_error(input, result),
            TableDeclaration {
                table_name: "apples".to_string(),
                fields: vec![]
            }
        )
    }

    #[test]
    fn test_sql_parse_create_table_no_field_types() {
        let input = "CREATE TABLE sqlite_sequence(name,seq)";
        let result = parse_sql_create_table(input);

        assert_eq!(
            unwrap_or_print_error(input, result),
            TableDeclaration {
                table_name: "sqlite_sequence".to_string(),
                fields: vec![
                    FieldDefinition {
                        name: "name".to_string(),
                        field_type: "BLOB".to_string(),
                        is_pk: false,
                        is_autoincrement: false,
                        is_not_null: false
                    },
                    FieldDefinition {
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

    #[test]
    fn test_sql_parse_create_table_superheroes() {
        let input = "CREATE TABLE \"superheroes\" (id integer primary key autoincrement, name text not null, eye_color text)";
        let result = parse_sql_create_table(input);

        assert_eq!(
            unwrap_or_print_error(input, result),
            TableDeclaration {
                table_name: "superheroes".to_string(),
                fields: vec![
                    FieldDefinition {
                        name: "id".to_string(),
                        field_type: "integer".to_string(),
                        is_pk: true,
                        is_autoincrement: true,
                        is_not_null: false
                    },
                    FieldDefinition {
                        name: "name".to_string(),
                        field_type: "text".to_string(),
                        is_pk: false,
                        is_autoincrement: false,
                        is_not_null: true
                    },
                    FieldDefinition {
                        name: "eye_color".to_string(),
                        field_type: "text".to_string(),
                        is_pk: false,
                        is_autoincrement: false,
                        is_not_null: false
                    }
                ]
            }
        );
    }

    #[test]
    fn test_sql_parse_create_table_companies() {
        let input = "CREATE TABLE companies
        (
	id integer primary key autoincrement
        , name text, \"size range\" text)";
        let result = parse_sql_create_table(input);

        assert_eq!(
            unwrap_or_print_error(input, result),
            TableDeclaration {
                table_name: "companies".to_string(),
                fields: vec![
                    FieldDefinition {
                        name: "id".to_string(),
                        field_type: "integer".to_string(),
                        is_pk: true,
                        is_autoincrement: true,
                        is_not_null: false
                    },
                    FieldDefinition {
                        name: "name".to_string(),
                        field_type: "text".to_string(),
                        is_pk: false,
                        is_autoincrement: false,
                        is_not_null: false
                    },
                    FieldDefinition {
                        name: "size range".to_string(),
                        field_type: "text".to_string(),
                        is_pk: false,
                        is_autoincrement: false,
                        is_not_null: false
                    }
                ]
            }
        );
    }

    #[test]
    fn test_parse_quoted_identifier_with_space() {
        let input = "\"size range\"";
        let result = identifier(input);
        assert_eq!(unwrap_or_print_error(input, result), "size range");
    }
}
