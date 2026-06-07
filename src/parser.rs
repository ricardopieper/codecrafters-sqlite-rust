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

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum SQLExpr {
    StringLiteral(String),
    IntegerLiteral(i64),
    BooleanLiteral(bool),
    Identifier(String),
    Equals(Box<SQLExpr>, Box<SQLExpr>),
}

#[derive(Eq, PartialEq, Debug, Clone)]
pub enum AstSQL {
    Select {
        fields: Vec<String>,
        from: String,
        where_expr: Option<SQLExpr>,
    },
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
                many0(alt((alphanumeric1, tag("_")))),
            )),
            tag("\""),
        ),
    ))
    .parse(input)
}

pub fn parse_sql_select(input: &str) -> IResult<&str, AstSQL, VerboseError<&str>> {
    let field = preceded(multispace0, alt((tag_no_case("count(*)"), identifier)));

    let fields_parser = separated_list1(tag(","), field);

    preceded(
        (multispace0, tag("select")),
        separated_pair(
            fields_parser,
            (multispace1, tag("from"), multispace1),
            identifier,
        ),
    )
    .and(opt(((multispace1, tag_no_case("where")), parse_sql_expr)))
    .map(|((fields, table), opt)| AstSQL::Select {
        fields: fields.into_iter().map(|x: &str| x.to_string()).collect(),
        from: table.to_string(),
        where_expr: match opt {
            Some(((_, _), expr)) => Some(expr),
            None => None,
        },
    })
    .parse(input)
}

pub fn parse_sql_create_table(input: &str) -> IResult<&str, TableLayout, VerboseError<&str>> {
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
        .map(|(table_name, table)| TableLayout {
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

pub fn value_expr<'a>(input: &str) -> IResult<&str, SQLExpr, VerboseError<&str>> {
    let integer_literal =
        digit1.map(|digits: &str| SQLExpr::IntegerLiteral(digits.parse::<i64>().unwrap()));

    let string_literal = delimited(tag("'"), take_while(|c| c != '\''), tag("'"))
        .map(|p: &str| SQLExpr::StringLiteral(p.to_string()));

    let identifier_or_bools = recognize((
        alt((alpha1, tag("_"))),
        many0(alt((alphanumeric1, tag("_")))),
    ))
    .map(|p: &str| match p.to_lowercase().as_str() {
        "true" => SQLExpr::BooleanLiteral(true),
        "false" => SQLExpr::BooleanLiteral(false),
        _ => SQLExpr::Identifier(p.to_string()),
    });

    let mut values = preceded(
        multispace0,
        alt((string_literal, identifier_or_bools, integer_literal)),
    );

    return values.parse(input);
}

pub fn parse_sql_expr(input: &str) -> IResult<&str, SQLExpr, VerboseError<&str>> {
    let binop_eq = separated_pair(value_expr, preceded(multispace0, tag("=")), parse_sql_expr)
        .map(|(lhs, rhs): (SQLExpr, SQLExpr)| SQLExpr::Equals(Box::new(lhs), Box::new(rhs)));

    let mut alternatives = preceded(multispace0, alt((binop_eq, value_expr)));

    return alternatives.parse(input);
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
pub struct TableLayout {
    pub table_name: String,
    pub fields: Vec<FieldDefinition>,
}

pub fn ws<'a, O, E: ParseError<&'a str>, F>(inner: F) -> impl Parser<&'a str, Output = O, Error = E>
where
    F: Parser<&'a str, Output = O, Error = E>,
{
    delimited(multispace0, inner, multispace0)
}

#[cfg(test)]
mod test {

    use nom_language::error::convert_error;

    use crate::parser::{
        AstSQL, FieldDefinition, SQLExpr, TableLayout, parse_sql_create_table, parse_sql_expr,
        parse_sql_select,
    };

    #[test]
    fn test_sql_parsing() {
        let (leftover_input, output) = parse_sql_select("select field from table").unwrap();
        assert_eq!(leftover_input, "");
        assert_eq!(
            output,
            AstSQL::Select {
                fields: vec!["field".to_string()],
                from: "table".to_string(),
                where_expr: None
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
            AstSQL::Select {
                fields: vec!["eye_color".to_string()],
                from: "table".to_string(),
                where_expr: None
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
            AstSQL::Select {
                fields: vec!["field1".to_string(), "field2".to_string()],
                from: "table".to_string(),
                where_expr: None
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
            AstSQL::Select {
                fields: vec!["field1".to_string(), "field2".to_string()],
                from: "table".to_string(),
                where_expr: Some(SQLExpr::Equals(
                    SQLExpr::Identifier("field1".into()).into(),
                    SQLExpr::StringLiteral("test".into()).into()
                ))
            }
        )
    }

    #[test]
    fn parse_expr_compare_field_to_str() {
        let text = "field='test'";
        let result = parse_sql_expr(text);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                //assert_eq!(output, "=")
                assert_eq!(
                    output,
                    SQLExpr::Equals(
                        SQLExpr::Identifier("field".to_string()).into(),
                        SQLExpr::StringLiteral("test".to_string()).into()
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
    fn parse_expr_compare_field_to_str_with_spaces() {
        let text = " field = 'test' ";
        let result = parse_sql_expr(text);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, " ");
                //assert_eq!(output, "=")
                assert_eq!(
                    output,
                    SQLExpr::Equals(
                        SQLExpr::Identifier("field".to_string()).into(),
                        SQLExpr::StringLiteral("test".to_string()).into()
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

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, " ");
                assert_eq!(
                    output,
                    SQLExpr::Equals(
                        SQLExpr::Identifier("field".to_string()).into(),
                        SQLExpr::Equals(
                            SQLExpr::StringLiteral("test".to_string()).into(),
                            SQLExpr::StringLiteral("test2".to_string()).into()
                        )
                        .into()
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
    fn test_sql_parse_create_table_oranges() {
        let input = "CREATE TABLE oranges (
	id integer primary key autoincrement,
	name text,
	description text
)";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    TableLayout {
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
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn test_sql_parse_create_table_apples() {
        let input = "CREATE TABLE apples(
	id integer primary key autoincrement,
	name text,
	color text)";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    TableLayout {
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
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn test_sql_parse_create_table_one_field_only_inline() {
        let input = "CREATE TABLE apples(id integer primary key autoincrement)";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    TableLayout {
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
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn test_sql_parse_create_table_no_fields() {
        let input = "CREATE TABLE apples()";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    TableLayout {
                        table_name: "apples".to_string(),
                        fields: vec![]
                    }
                )
            }
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn test_sql_parse_create_table_no_field_types() {
        let input = "CREATE TABLE sqlite_sequence(name,seq)";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    TableLayout {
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
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }

    #[test]
    fn test_sql_parse_create_table_superheroes() {
        let input = "CREATE TABLE \"superheroes\" (id integer primary key autoincrement, name text not null, eye_color text)";
        let result = parse_sql_create_table(input);

        match result {
            Ok((leftover_input, output)) => {
                assert_eq!(leftover_input, "");
                assert_eq!(
                    output,
                    TableLayout {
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
                )
            }
            Err(e) => match e {
                nom::Err::Incomplete(needed) => println!("Needed: {needed:?}"),
                nom::Err::Error(e) | nom::Err::Failure(e) => {
                    let err_dbg = format!("{e:?}");
                    let human_readable = convert_error(input, e);
                    panic!("Failed!\n{human_readable}\n{err_dbg}")
                }
            },
        }
    }
}
