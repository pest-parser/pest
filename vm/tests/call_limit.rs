use core::num::NonZeroUsize;
use pest::error::ErrorVariant;
use pest_meta::optimizer;
use pest_meta::parser::{self, Rule};
use pest_vm::Vm;

struct ResetCallLimit;

impl Drop for ResetCallLimit {
    fn drop(&mut self) {
        pest::set_call_limit(None);
    }
}

#[test]
fn silent_rule_choices_consume_call_limit() {
    let pairs = parser::parse(
        Rule::grammar_rules,
        r#"
        WHITESPACE = _{ " " }
        root = { s4 }
        s0 = _{ "x" }
        s1 = _{ s0 | s0 }
        s2 = _{ s1 | s1 }
        s3 = _{ s2 | s2 }
        s4 = _{ s3 | s3 }
        "#,
    )
    .unwrap();
    let ast = parser::consume_rules(pairs).unwrap();
    let vm = Vm::new(optimizer::optimize(ast));

    let _reset = ResetCallLimit;
    pest::set_call_limit(NonZeroUsize::new(10));

    let error = vm.parse("root", "y").unwrap_err();
    assert_eq!(
        error.variant,
        ErrorVariant::CustomError {
            message: "call limit reached".into()
        }
    );
}
