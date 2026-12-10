// pest. The Elegant Parser
// Copyright (c) 2018 Dragoș Tiselice
//
// Licensed under the Apache License, Version 2.0
// <LICENSE-APACHE or http://www.apache.org/licenses/LICENSE-2.0> or the MIT
// license <LICENSE-MIT or http://opensource.org/licenses/MIT>, at your
// option. All files in the project carrying such notice may not be copied,
// modified, or distributed except according to those terms.

#[macro_use]
extern crate pest;

use pest::error::Error;
use pest::iterators::{Pair, Pairs};
use pest::pratt_parser::{Assoc, ConstPrattParser, Op, PrattParser};
use pest::{ParseResult, Parser, ParserState, state};

#[allow(dead_code, non_camel_case_types)]
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
enum Rule {
    expression,
    primary,
    number,
    plus,
    minus,
    times,
    divide,
    modulus,
    power,
}

struct CalculatorParser;

impl Parser<Rule> for CalculatorParser {
    // false positive: pest uses `..` as a complete range (historically)
    #[allow(clippy::almost_complete_range)]
    fn parse(rule: Rule, input: &str) -> Result<Pairs<'_, Rule>, Error<Rule>> {
        fn expression(
            state: Box<ParserState<'_, Rule>>,
        ) -> ParseResult<Box<ParserState<'_, Rule>>> {
            state.rule(Rule::expression, |s| {
                s.sequence(|s| {
                    primary(s).and_then(|s| {
                        s.repeat(|s| {
                            s.sequence(|s| {
                                plus(s)
                                    .or_else(minus)
                                    .or_else(times)
                                    .or_else(divide)
                                    .or_else(modulus)
                                    .or_else(power)
                                    .and_then(primary)
                            })
                        })
                    })
                })
            })
        }

        fn primary(state: Box<ParserState<'_, Rule>>) -> ParseResult<Box<ParserState<'_, Rule>>> {
            state
                .sequence(|s| {
                    s.match_string("(")
                        .and_then(expression)
                        .and_then(|s| s.match_string(")"))
                })
                .or_else(number)
        }

        fn number(state: Box<ParserState<'_, Rule>>) -> ParseResult<Box<ParserState<'_, Rule>>> {
            state.rule(Rule::number, |s| {
                s.sequence(|s| {
                    s.optional(|s| s.match_string("-")).and_then(|s| {
                        s.match_string("0").or_else(|s| {
                            s.sequence(|s| {
                                s.match_range('1'..'9')
                                    .and_then(|s| s.repeat(|s| s.match_range('0'..'9')))
                            })
                        })
                    })
                })
            })
        }

        fn plus(state: Box<ParserState<'_, Rule>>) -> ParseResult<Box<ParserState<'_, Rule>>> {
            state.rule(Rule::plus, |s| s.match_string("+"))
        }

        fn minus(state: Box<ParserState<'_, Rule>>) -> ParseResult<Box<ParserState<'_, Rule>>> {
            state.rule(Rule::minus, |s| s.match_string("-"))
        }

        fn times(state: Box<ParserState<'_, Rule>>) -> ParseResult<Box<ParserState<'_, Rule>>> {
            state.rule(Rule::times, |s| s.match_string("*"))
        }

        fn divide(state: Box<ParserState<'_, Rule>>) -> ParseResult<Box<ParserState<'_, Rule>>> {
            state.rule(Rule::divide, |s| s.match_string("/"))
        }

        fn modulus(state: Box<ParserState<'_, Rule>>) -> ParseResult<Box<ParserState<'_, Rule>>> {
            state.rule(Rule::modulus, |s| s.match_string("%"))
        }

        fn power(state: Box<ParserState<'_, Rule>>) -> ParseResult<Box<ParserState<'_, Rule>>> {
            state.rule(Rule::power, |s| s.match_string("^"))
        }

        state(input, |state| match rule {
            Rule::expression => expression(state),
            _ => unreachable!(),
        })
    }
}

#[allow(deprecated)]
enum PrattOrPrecClimber<'a> {
    Pratt(&'a PrattParser<Rule>),
    ConstPratt(&'a ConstPrattParser<Rule, 6>),
    PrecClimber(&'a pest::prec_climber::PrecClimber<Rule>),
}

/// Rule used by the hand-written EOI parser below. It is a separate enum
/// from `Rule` because the generated `Rule::EOI` variant only exists when
/// the grammar actually uses `EOI`; the Pratt parser must recognise the
/// EOI pair by rule name instead.
#[allow(non_camel_case_types, clippy::upper_case_acronyms)]
#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
enum EoiRule {
    program,
    expression,
    number,
    plus,
    EOI,
}

struct EoiParser;

impl Parser<EoiRule> for EoiParser {
    fn parse(rule: EoiRule, input: &str) -> Result<Pairs<'_, EoiRule>, Error<EoiRule>> {
        fn number(
            state: Box<ParserState<'_, EoiRule>>,
        ) -> ParseResult<Box<ParserState<'_, EoiRule>>> {
            state.rule(EoiRule::number, |s| {
                s.match_string("0").or_else(|s| {
                    s.sequence(|s| {
                        s.match_range('1'..'9')
                            .and_then(|s| s.repeat(|s| s.match_range('0'..'9')))
                    })
                })
            })
        }

        fn expression(
            state: Box<ParserState<'_, EoiRule>>,
        ) -> ParseResult<Box<ParserState<'_, EoiRule>>> {
            state.rule(EoiRule::expression, |s| {
                s.sequence(|s| {
                    number(s).and_then(|s| {
                        s.optional(|s| {
                            s.sequence(|s| {
                                s.rule(EoiRule::plus, |s| s.match_string("+"))
                                    .and_then(number)
                            })
                        })
                    })
                })
            })
        }

        state(input, |state| match rule {
            EoiRule::program => state.rule(EoiRule::program, |s| {
                s.sequence(|s| {
                    s.start_of_input()
                        .and_then(expression)
                        .and_then(|s| s.rule(EoiRule::EOI, |s| s.end_of_input()))
                })
            }),
            _ => unreachable!(),
        })
    }
}

fn consume(pair: Pair<Rule>, pratt_or_climber: &PrattOrPrecClimber) -> i32 {
    let primary = |pair| consume(pair, pratt_or_climber);
    let infix = |lhs: i32, op: Pair<Rule>, rhs: i32| match op.as_rule() {
        Rule::plus => lhs + rhs,
        Rule::minus => lhs - rhs,
        Rule::times => lhs * rhs,
        Rule::divide => lhs / rhs,
        Rule::modulus => lhs % rhs,
        Rule::power => lhs.pow(rhs as u32),
        _ => unreachable!(),
    };

    #[allow(deprecated)]
    match (pair.as_rule(), pratt_or_climber) {
        (Rule::expression, PrattOrPrecClimber::Pratt(pratt)) => pratt
            .map_primary(primary)
            .map_infix(infix)
            .parse(pair.into_inner()),
        (Rule::expression, PrattOrPrecClimber::ConstPratt(pratt)) => pratt
            .map_primary(primary)
            .map_infix(infix)
            .parse(pair.into_inner()),
        (Rule::expression, PrattOrPrecClimber::PrecClimber(climber)) => {
            climber.climb(pair.into_inner(), primary, infix)
        }
        (Rule::number, _) => pair.as_str().parse().unwrap(),
        _ => unreachable!(),
    }
}

#[test]
fn number() {
    parses_to! {
        parser: CalculatorParser,
        input: "-12",
        rule: Rule::expression,
        tokens: [
            expression(0, 3, [
                number(0, 3)
            ])
        ]
    };
}

#[test]
fn parens() {
    parses_to! {
        parser: CalculatorParser,
        input: "((-12))",
        rule: Rule::expression,
        tokens: [
            expression(0, 7, [
                expression(1, 6, [
                    expression(2, 5, [
                        number(2, 5)
                    ])
                ])
            ])
        ]
    };
}

#[test]
fn expression() {
    parses_to! {
        parser: CalculatorParser,
        input: "-12+3*(4-9)^7^2",
        rule: Rule::expression,
        tokens: [
            expression(0, 15, [
                number(0, 3),
                plus(3, 4),
                number(4, 5),
                times(5, 6),
                expression(7, 10, [
                    number(7, 8),
                    minus(8, 9),
                    number(9, 10)
                ]),
                power(11, 12),
                number(12, 13),
                power(13, 14),
                number(14, 15)
            ])
        ]
    };
}

#[test]
#[allow(deprecated)]
fn prec_climb() {
    use pest::prec_climber::{Assoc, Operator, PrecClimber};
    let climber = PrecClimber::new(vec![
        Operator::new(Rule::plus, Assoc::Left) | Operator::new(Rule::minus, Assoc::Left),
        Operator::new(Rule::times, Assoc::Left)
            | Operator::new(Rule::divide, Assoc::Left)
            | Operator::new(Rule::modulus, Assoc::Left),
        Operator::new(Rule::power, Assoc::Right),
    ]);

    let pairs = CalculatorParser::parse(Rule::expression, "-12+3*(4-9)^3^2/9%7381");
    assert_eq!(
        -1_525,
        consume(
            pairs.unwrap().next().unwrap(),
            &PrattOrPrecClimber::PrecClimber(&climber)
        )
    );
}

#[test]
fn pratt_parse() {
    let pratt = PrattParser::new()
        .op(Op::infix(Rule::plus, Assoc::Left) | Op::infix(Rule::minus, Assoc::Left))
        .op(Op::infix(Rule::times, Assoc::Left)
            | Op::infix(Rule::divide, Assoc::Left)
            | Op::infix(Rule::modulus, Assoc::Left))
        .op(Op::infix(Rule::power, Assoc::Right));

    let pairs = CalculatorParser::parse(Rule::expression, "-12+3*(4-9)^3^2/9%7381");
    assert_eq!(
        -1_525,
        consume(
            pairs.unwrap().next().unwrap(),
            &PrattOrPrecClimber::Pratt(&pratt)
        )
    );
}

#[test]
fn const_pratt_parse() {
    static PRATT: ConstPrattParser<Rule, 6> = ConstPrattParser::new_const([
        (Op::infix(Rule::plus, Assoc::Left), true),
        (Op::infix(Rule::minus, Assoc::Left), false),
        (Op::infix(Rule::times, Assoc::Left), true),
        (Op::infix(Rule::divide, Assoc::Left), false),
        (Op::infix(Rule::modulus, Assoc::Left), false),
        (Op::infix(Rule::power, Assoc::Right), true),
    ]);

    let pairs = CalculatorParser::parse(Rule::expression, "-12+3*(4-9)^3^2/9%7381");
    assert_eq!(
        -1_525,
        consume(
            pairs.unwrap().next().unwrap(),
            &PrattOrPrecClimber::ConstPratt(&PRATT)
        )
    );
}

#[test]
fn const_pratt_macro_parse() {
    use pest::pratt_parser::pratt_precedence;

    static PRATT: ConstPrattParser<Rule, 6> = ConstPrattParser::new_const(pratt_precedence![
        Op::infix(Rule::plus, Assoc::Left) | Op::infix(Rule::minus, Assoc::Left),
        Op::infix(Rule::times, Assoc::Left)
            | Op::infix(Rule::divide, Assoc::Left)
            | Op::infix(Rule::modulus, Assoc::Left),
        Op::infix(Rule::power, Assoc::Right),
    ]);

    let pairs = CalculatorParser::parse(Rule::expression, "-12+3*(4-9)^3^2/9%7381");
    assert_eq!(
        -1_525,
        consume(
            pairs.unwrap().next().unwrap(),
            &PrattOrPrecClimber::ConstPratt(&PRATT)
        )
    );
}

#[test]
fn pratt_parse_stops_at_eoi() {
    // Regression test for pest-parser/pest#943: passing the pairs of a
    // `program = { SOI ~ expr ~ EOI }` rule (with the EOI pair still in the
    // stream) to the Pratt parser used to panic with
    // "Expected operator, found EOI(...)".
    let pratt = PrattParser::new().op(Op::infix(EoiRule::plus, Assoc::Left));

    let mut pairs = EoiParser::parse(EoiRule::program, "1+2").unwrap();
    let program = pairs.next().unwrap();
    let mut inner = program.into_inner();
    let expression = inner.next().unwrap();
    let eoi = inner.next().unwrap();
    assert_eq!(eoi.as_rule(), EoiRule::EOI);

    let value = pratt
        .map_primary(|primary| match primary.as_rule() {
            EoiRule::number => primary.as_str().parse::<i32>().unwrap(),
            _ => unreachable!(),
        })
        .map_infix(|lhs, op, rhs| match op.as_rule() {
            EoiRule::plus => lhs + rhs,
            _ => unreachable!(),
        })
        // Parse the expression's own pairs, with the trailing EOI pair
        // from `program` still in the stream (pest-parser/pest#943).
        .parse(expression.into_inner().chain(core::iter::once(eoi)));
    assert_eq!(value, 3);
}

#[test]
fn pratt_parse_eoi_after_postfix() {
    // EOI must also stop parsing after a postfix-led expression, not be
    // treated as a postfix operator candidate.
    #[allow(non_camel_case_types, clippy::upper_case_acronyms)]
    #[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
    enum PostfixRule {
        expression,
        number,
        fac,
        EOI,
    }

    struct PostfixParser;

    impl Parser<PostfixRule> for PostfixParser {
        fn parse(
            rule: PostfixRule,
            input: &str,
        ) -> Result<Pairs<'_, PostfixRule>, Error<PostfixRule>> {
            state(input, |state| match rule {
                PostfixRule::expression => state.rule(PostfixRule::expression, |s| {
                    s.sequence(|s| {
                        s.rule(PostfixRule::number, |s| s.match_string("3"))
                            .and_then(|s| s.rule(PostfixRule::fac, |s| s.match_string("!")))
                            .and_then(|s| s.rule(PostfixRule::EOI, |s| s.end_of_input()))
                    })
                }),
                _ => unreachable!(),
            })
        }
    }

    let pratt = PrattParser::new().op(Op::postfix(PostfixRule::fac));
    let mut pairs = PostfixParser::parse(PostfixRule::expression, "3!").unwrap();
    let value = pratt
        .map_primary(|primary| match primary.as_rule() {
            PostfixRule::number => primary.as_str().parse::<i32>().unwrap(),
            _ => unreachable!(),
        })
        .map_postfix(|lhs, op| match op.as_rule() {
            PostfixRule::fac => (1..=lhs).product(),
            _ => unreachable!(),
        })
        .parse(pairs.next().unwrap().into_inner());
    assert_eq!(value, 6);
}

#[test]
#[should_panic(expected = "after EOI")]
fn pratt_parse_rejects_pairs_after_eoi() {
    // Regression test: pairs after a trailing EOI pair (here
    // `number, EOI, plus, number`) are malformed and must panic instead of
    // silently returning the truncated expression before the EOI.
    let pratt = PrattParser::new().op(Op::infix(EoiRule::plus, Assoc::Left));

    let mut pairs = EoiParser::parse(EoiRule::program, "1").unwrap();
    let program = pairs.next().unwrap();
    let mut inner = program.into_inner();
    let expression = inner.next().unwrap();
    let eoi = inner.next().unwrap();
    assert_eq!(eoi.as_rule(), EoiRule::EOI);

    // Trailing `plus, number` pairs to place after the EOI pair.
    let mut pairs = EoiParser::parse(EoiRule::program, "2+3").unwrap();
    let program = pairs.next().unwrap();
    let mut inner = program.into_inner();
    let expression2 = inner.next().unwrap();
    let mut trailing: Vec<_> = expression2.into_inner().collect();
    trailing.remove(0); // drop `number(2)`, keep `plus, number(3)`

    let _value = pratt
        .map_primary(|primary| match primary.as_rule() {
            EoiRule::number => primary.as_str().parse::<i32>().unwrap(),
            _ => unreachable!(),
        })
        .map_infix(|lhs, op, rhs| match op.as_rule() {
            EoiRule::plus => lhs + rhs,
            _ => unreachable!(),
        })
        .parse(
            expression
                .into_inner()
                .chain(core::iter::once(eoi))
                .chain(trailing),
        );
}
