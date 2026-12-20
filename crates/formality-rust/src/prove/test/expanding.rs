use crate::rust::term;
use expect_test::expect;
use formality_macros::test;
use std::sync::Arc;

use crate::prove::{test_util::test_prove, Program};

/// Simple example decls consisting only of two trait declarations.
fn decls() -> Program {
    Program {
        max_size: 10,
        crates: Arc::new(Program::program_from_items(vec![
            term("trait Debug where {}"),
            term("impl<T> Debug for Vec<T> where T : Debug {}"),
        ])),
        ..Program::empty()
    }
}

/// There is no U that is equal to all T.
#[test]
fn expanding() {
    test_prove(decls(), term("exists<T> {} => {Debug(T)}")).assert_ok(expect!["{Constraints { env: Env { variables: [?ty_1], bias: Soundness, pending: [], allow_pending_outlives: false }, known_true: false, substitution: {} }}"]);
}

#[test]
fn overflow_preserves_the_callers_environment() {
    let program = Program {
        max_size: 0,
        ..Program::empty()
    };
    // T is unused and U is renamed during minimization.
    test_prove(program, term("forall<T, U> {} => {U = U}")).assert_ok(expect!["{Constraints { env: Env { variables: [!ty_1, !ty_2], bias: Soundness, pending: [], allow_pending_outlives: false }, known_true: false, substitution: {} }}"]);
}
