#[cfg(feature = "std")]
use pest::Parser;
#[cfg(feature = "std")]
#[macro_use]
extern crate pest_derive;

#[cfg(feature = "std")]
#[derive(Parser)]
#[grammar_inline = r#"
WHITESPACE = _{ " " }
root = { s4 }
s0 = _{ "x" }
s1 = _{ s0 | s0 }
s2 = _{ s1 | s1 }
s3 = _{ s2 | s2 }
s4 = _{ s3 | s3 }
"#]
struct SilentDiamondParser;

#[cfg(feature = "std")]
#[test]
fn silent_rule_choices_consume_call_limit() {
    use core::num::NonZeroUsize;
    use pest::error::ErrorVariant;

    struct ResetCallLimit;

    impl Drop for ResetCallLimit {
        fn drop(&mut self) {
            pest::set_call_limit(None);
        }
    }

    let _reset = ResetCallLimit;
    pest::set_call_limit(NonZeroUsize::new(10));

    let error = SilentDiamondParser::parse(Rule::root, "y").unwrap_err();
    assert_eq!(
        error.variant,
        ErrorVariant::CustomError {
            message: "call limit reached".into()
        }
    );
}
