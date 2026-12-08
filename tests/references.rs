use a_mir_formality::{crates, FormalityTest};

/// See <https://github.com/rust-lang/a-mir-formality/issues/312> for more information.
#[test]
fn recursive_reference_validity() {
    FormalityTest::new(crates![crate core {
                trait Trait {}
                struct A<X> where X: Trait { value: X }
                fn invalid<'a, X>(x: &'a A<X>) -> ()
                where
                    X: 'a,
                {}
            }]).err(expect_test::expect![[r#"
                crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ wf(&!lt_1 A<!ty_0>), via: !ty_0 : !lt_1, assumptions: {!ty_0 : !lt_1}, env: Env { variables: [!lt_1, !ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

                crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ wf(A<!ty_0>), via: !ty_0 : !lt_1, assumptions: {!ty_0 : !lt_1}, env: Env { variables: [!lt_1, !ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

                crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Trait(!ty_0), via: !ty_0 : !lt_1, assumptions: {!ty_0 : !lt_1}, env: Env { variables: [!lt_1, !ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

                the rule "trait implied bound" at (prove_predicate.rs) failed because
                  expression evaluated to an empty collection: `decls.trait_invariants()`"#]]);
}

#[test]
fn reference_validity() {
    FormalityTest::new(crates![crate core {
        trait Trait {}
        struct A<X> where X: Trait { value: X }
        fn valid<'a, X>(x: &'a A<X>) -> ()
        where
            X: 'a,
            X: Trait,
        {}
    }])
    .skip_execute()
    .ok();
}

#[test]
fn mutability_controls_pointee_variance() {
    let program = crates![crate Foo {}];
    for (goal, expected) in [
        ("forall<'a> {} => { &'static mut u8 <: &'a mut u8 }", true),
        (
            "forall<'a> {} => { *const &'static u8 <: *const &'a u8 }",
            true,
        ),
        (
            "forall<'a> {} => { *mut &'static u8 <: *mut &'a u8 }",
            false,
        ),
        (
            "forall<'a> {} => { &'a mut &'static u8 <: &'a mut &'a u8 }",
            false,
        ),
    ] {
        assert_eq!(
            a_mir_formality::test_where_clause(program, goal).is_proven(),
            expected,
            "{goal}"
        );
    }
}
