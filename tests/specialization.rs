//! Branch specialization under strict and commit-and-verify checking.

use a_mir_formality::{crates, FormalityTest};
use formality_macros::test;

#[test]
fn branch_specialization_with_adt_const_params_is_unimplemented() {
    FormalityTest::new(crates![crate foo {
        #![feature(adt_const_params)]
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            the rule "check crate" at (mod.rs) failed because
              using `adt_const_params` with `branch_specialization` is not implemented
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn if_impls_matches_an_explicit_static_inside_a_const_block() {
    // FIXME(adt_const_params): The unit-typed const parameter should require the
    // feature gate. Today this reaches dispatch, where both blocks contain 'static.
    FormalityTest::new(crates![crate foo {
        trait Tr<const N> where type_of_const N is () {}
        impl Tr<{ let p: &'static u32; }> for u32 {}
        fn choose<'a>() -> () where u32: Tr<{ let p: &'a u32; }> {
            if impls u32: Tr<{ let p: &'a u32; }> { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () { choose::<'static>(); }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn incompatible_features_in_separate_crates() {
    FormalityTest::new(crates![
        crate upstream { #![feature(adt_const_params)] },
        crate downstream { #![feature(branch_specialization)] }
    ])
    .err(expect_test::expect![[r#"
        the rule "check crate" at (mod.rs) failed because
          using `adt_const_params` with `branch_specialization` is not implemented"#]]);
}

#[test]
fn codegen_rejects_an_ambiguous_condition() {
    // Go straight to codegen and force the positive query to exceed the solver's size limit.
    let args = std::iter::repeat_n("u32", 100)
        .collect::<Vec<_>>()
        .join(",");
    let program = formality_rust::rust::term(&format!(
        "[crate foo {{ trait Tr {{}} fn main() -> () {{ if impls ({args}): Tr {{}} }} }}]"
    ));
    let error = formality_rust::codegen::codegen_program(&program).unwrap_err();
    assert!(
        format!("{error:#}").contains("undecided `if impls`"),
        "{error:#}"
    );
}

#[test]
fn erasing_the_receiver_preserves_a_higher_ranked_negative_decision() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Rel<'b> {}
        impl<'a, 'b> Rel<'b> for Tag<'a> where 'b: 'a {}
        trait Outer {}
        impl<'a> Outer for Tag<'a> where for<'b> Tag<'a>: Rel<'b> {}
        fn choose<T>() -> () where may_spec(T: Outer) {
            if impls T: Outer { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () { choose::<Tag<'static>>(); }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n"
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn if_impls_projection_without_a_trait_impl_takes_the_fallback() {
    // FIXME(#217): Checking the condition should reject the missing Source impl.
    FormalityTest::new(crates![crate foo {
        trait Source { type Item : []; }
        trait Bar {}
        fn main() -> () {
            if impls <u32 as Source>::Item: Bar { println!(1_u32); } else { println!(2_u32); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n"
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn if_impls_projection_with_an_unknown_associated_item_takes_the_fallback() {
    // FIXME(#217): Checking the condition should reject the unknown associated item.
    FormalityTest::new(crates![crate foo {
        trait Source { type Item : []; }
        impl Source for u32 { type Item = u32; }
        trait Bar {}
        fn main() -> () {
            if impls <u32 as Source>::Missing: Bar { println!(1_u32); } else { println!(2_u32); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n"
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn if_impls_requires_feature_gate() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn main() -> () {
            if impls u32: Bar { println!(1_u32); }
        }
    }])
    .err(expect_test::expect!["crates/formality-rust/src/check/borrow_check/nll.rs:175:1: no applicable rules for borrow_check_statement { state: flow_state([scope(none, None, {}, None, [], []), scope(none, None, {}, None, [], [])], point_flow_state({}, {}, {}), {}, {}, {}), statement: if impls u32 : Bar { println!(1_u32) ; }, places_live_on_exit: {}, assumptions: {}, env: TypeckEnv { env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(()) } }"])
}

#[test]
fn if_impls_requires_non_lifetime_binders_for_a_type_binder() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        impl<T> Bar for T {}
        fn main() -> () {
            if impls for<T> T: Bar { println!(1_u32); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            the rule "if impls" at (nll.rs) failed because
              condition evaluated to false: `!bound.has_non_lifetime_binder() ||
              env.program.feature_gate_enabled(&FeatureGateName::NonLifetimeBinders)`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn if_impls_accepts_non_lifetime_binders_enabled_only_in_a_dependency() {
    // FIXME: This should error in both modes because the crate containing `for<T>`
    // must enable `non_lifetime_binders` itself.
    FormalityTest::new(crates![
        crate upstream { #![feature(non_lifetime_binders)] },
        crate foo {
            trait Bar {}
            impl<T> Bar for T {}
            fn main() -> () {
                if impls for<T> T: Bar { println!(1_u32); }
            }
        }
    ])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn if_impls_nested_requires_feature_gate() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn main() -> () {
            'a: loop {
                if impls u32: Bar { println!(1_u32); } else { println!(2_u32); }
                break 'a;
            }
        }
    }])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/check/borrow_check/nll.rs:175:1: no applicable rules for borrow_check_statement { state: flow_state([scope(none, None, {}, None, [], []), scope(none, None, {}, None, [], []), scope(none, Some('a), {}, Some({}), [], []), scope(none, None, {}, None, [], [])], point_flow_state({}, {}, {}), {}, {}, {}), statement: if impls u32 : Bar { println!(1_u32) ; } else { println!(2_u32) ; }, places_live_on_exit: {}, assumptions: {}, env: TypeckEnv { env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(()) } }

        crates/formality-rust/src/check/borrow_check/nll.rs:175:1: no applicable rules for borrow_check_statement { state: flow_state([scope(none, None, {}, None, [], []), scope(none, None, {}, None, [], []), scope(none, Some('a), {}, Some({}), [], []), scope(none, None, {}, None, [], [])], point_flow_state({}, {}, {}), {}, {}, {}), statement: if impls u32 : Bar { println!(1_u32) ; } else { println!(2_u32) ; }, places_live_on_exit: {}, assumptions: {}, env: TypeckEnv { env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(()) } }"#]])
}

#[test]
fn if_impls_requires_trait_bound() {
    FormalityTest::new(crates![crate foo {
        #![feature(branch_specialization)]
        fn spec<'a, T>() -> () {
            if impls T: 'a { } else { }
        }
    }])
    .err(expect_test::expect![[r#"
        × TraitId expected
           ╭─[1:1]
         1 │ [crate foo
           · ▲▲▲
           · ││╰── while parsing Crate
           · │╰── while parsing Vec
           · ╰── while parsing Crates
         2 │ {
         3 │     #![feature(branch_specialization)] fn spec<'a, T>() -> ()
           ·                                        ▲▲     ▲      ▲
           ·                                        ││     │      ╰── while parsing FnBoundData
           ·                                        ││     ╰── while parsing Binder
           ·                                        │╰── while parsing Fn
           ·                                        ╰── while parsing CrateItem
         4 │     { if impls T: 'a {} else {} }
           ·     ▲▲▲▲       ▲  ▲▲
           ·     ││││       │  │╰── TraitId expected
           ·     ││││       │  ╰── while parsing TraitId
           ·     ││││       ╰── while parsing IfImplsBound
           ·     │││╰── while parsing Stmt
           ·     ││╰── while parsing Block
           ·     │╰── while parsing FnBody
           ·     ╰── while parsing MaybeFnBody
         5 │ }]
           ╰────"#]])
}

#[test]
fn if_impls_requires_well_formed_parameters() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        trait Baz {}
        struct S<T> where T: Bar { value: T }
        fn main() -> () {
            if impls S<u32>: Baz { println!(1_u32); } else { println!(2_u32); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ WellFormedTraitRef(Baz(S<u32>)), via: Baz(S<u32>), assumptions: {Baz(S<u32>)}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ wf(S<u32>), via: Baz(S<u32>), assumptions: {Baz(S<u32>)}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Bar(u32), via: Baz(S<u32>), assumptions: {Baz(S<u32>)}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_where_clause_on_ordinary_trait() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Static {}
        impl Static for Tag<'static> {}
        fn spec<T>() -> () where T: Static {
            if impls T: Static { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<Tag<'static>>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_where_clause_on_ordinary_trait() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Static {}
        impl Static for Tag<'static> {}
        fn spec<T>() -> () where may_spec(T: Static) {
            if impls T: Static { println!(1_u32); } else { println!(2_u32); }
        }
        fn mid<T>() -> () where T: Static { spec::<T>(); }
        fn main() -> () {
            mid::<Tag<'static>>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_generic_wrapper_decided_by_coherence() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        struct Wrapper<T> { value: T }
        fn spec<T>() -> () where may_spec(T: Bar) {
            if impls T: Bar { println!(1_u32); } else { println!(2_u32); }
        }
        fn caller<T>() -> () {
            spec::<Wrapper<T>>();
        }
        fn main() -> () {
            caller::<u32>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_generic_wrapper_decided_by_coherence_with_local_region() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        struct Wrapper<T> { value: T }
        fn spec<T>() -> () where may_spec(T: Bar) {
            if impls T: Bar { println!(1_u32); } else { println!(2_u32); }
        }
        fn caller<T>(t: T) -> () {
            exists<'x> {
                let r: &'x T = &'x t;
                spec::<Wrapper<&'x T>>();
            }
        }
        fn main() -> () {
            caller::<u32>(0_u32);
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_concrete_holds() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        impl Bar for u32 {}
        fn main() -> () {
            if impls u32: Bar { println!(1_u32); } else { println!(2_u32); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_concrete_does_not_hold() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        impl Bar for u32 {}
        fn main() -> () {
            if impls i32: Bar { println!(1_u32); } else { println!(2_u32); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_local_type_does_not_hold() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        struct Local {}
        fn main() -> () {
            if impls Local: Bar { println!(1_u32); } else { println!(2_u32); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_generic_without_may_spec() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        impl Bar for u32 {}
        fn spec<T>() -> () {
            if impls T: Bar { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<u32>();
            spec::<i32>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !ty_0 = u32, via: Bar(!ty_0), assumptions: {Bar(!ty_0)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: !ty_0, via: Bar(!ty_0), assumptions: {Bar(!ty_0)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: u32, via: Bar(!ty_0), assumptions: {Bar(!ty_0)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_generic_with_may_spec() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        impl Bar for u32 {}
        fn spec<T>() -> () where may_spec(T: Bar) {
            if impls T: Bar { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<u32>();
            spec::<i32>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_blanket_impl_holds() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        impl<T> Bar for T {}
        fn spec<T>() -> () {
            if impls T: Bar { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<u32>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_decided_through_generic_caller() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        impl Bar for u32 {}
        fn spec<T>() -> () where may_spec(T: Bar) {
            if impls T: Bar { println!(1_u32); } else { println!(2_u32); }
        }
        fn caller<T>() -> () where may_spec(T: Bar) {
            spec::<T>();
        }
        fn main() -> () {
            caller::<i32>();
            caller::<u32>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_decided_downstream() {
    FormalityTest::new(crates![
        crate upstream {
            trait Bar {}
            fn spec<T>() -> () where may_spec(T: Bar) {
                if impls T: Bar { println!(1_u32); } else { println!(2_u32); }
            }
        },
        crate downstream {
            struct Yes {}
            struct No {}
            impl Bar for Yes {}
            fn main() -> () {
                spec::<Yes>();
                spec::<No>();
            }
        }
    ])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_preserves_upstream_negative_decision() {
    FormalityTest::new(crates![
        crate upstream {
            trait Inner {}
            trait Outer {}
            impl Outer for u32 where may_spec(u32: Inner) {}

            fn choose() -> () {
                if impls u32: Outer { println!(1_u32); } else { println!(2_u32); }
            }
        },
        crate downstream {
            fn main() -> () { choose(); }
        }
    ])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn downstream_can_use_an_upstream_impl_with_a_decided_bound() {
    FormalityTest::new(crates![
        crate upstream {
            trait Marker<'a> {}
            trait Inner {}
            trait Outer {}
            impl Inner for u32 where for<'a> u32: Marker<'a> {}
            impl Outer for u32 where may_spec(u32: Inner) {}
            fn needs_outer<T>() -> () where T: Outer {}
        },
        crate downstream {
            fn main() -> () {
                needs_outer::<u32>();
                if impls u32: Inner { println!(1_u32); } else { println!(2_u32); }
            }
        }
    ])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_then_branch_assumes_bound() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn needs_bar<T>() -> () where T: Bar { }
        fn spec<T>() -> () where may_spec(T: Bar) {
            if impls T: Bar { needs_bar::<T>(); }
        }
    }])
    .skip_execute()
    .spec_modes(expect_test::expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_else_branch_does_not_assume_bound() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn needs_bar<T>() -> () where T: Bar { }
        fn spec<T>() -> () where may_spec(T: Bar) {
            if impls T: Bar { } else { needs_bar::<T>(); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Bar(!ty_0), via: @ may_spec(Bar(!ty_0)), assumptions: {@ may_spec(Bar(!ty_0))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_else_branch_nested_call() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        impl Bar for u32 {}
        fn inner<T>() -> () where may_spec(T: Bar) {
            if impls T: Bar { println!(1_u32); } else { println!(2_u32); }
        }
        fn spec<T>() -> () where may_spec(T: Bar) {
            if impls T: Bar { println!(3_u32); } else { inner::<T>(); }
        }
        fn main() -> () {
            spec::<u32>();
            spec::<i32>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "3\n2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_else_branch_without_may_spec() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn needs_may_spec<T>() -> () where may_spec(T: Bar) { }
        fn spec<T>() -> () {
            if impls T: Bar { } else { needs_may_spec::<T>(); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_static_argument_is_erased_at_codegen() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Static {}
        impl Static for Tag<'static> {}
        fn spec<'a>() -> () where may_spec(Tag<'a>: Static) {
            if impls Tag<'a>: Static { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<'static>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_higher_ranked_bound_holds_after_erasure() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'b> { value: &'b u32 }
        trait Tr<'a> {}
        impl<'a, 'b> Tr<'a> for Tag<'b> where 'b: 'a {}
        fn main() -> () {
            if impls for<'a> Tag<'static>: Tr<'a> { println!(1_u32); } else { println!(2_u32); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_lifetime_dependent() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Static {}
        impl Static for Tag<'static> {}
        fn spec<'a>() -> () {
            if impls Tag<'a>: Static { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<'static>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: err:
            crates/formality-rust/src/check/borrow_check/outlives.rs:56:1: no applicable rules for can_outlive { param_a: !lt_1, param_b: ' static, assumptions: {}, env: TypeckEnv { env: Env { variables: [!lt_1], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(()) }, outlives: {pending_outlives(!lt_1, ' static)} }
    "#]])
}

#[test]
fn if_impls_lifetime_dependent_implied() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Static {}
        impl Static for Tag<'static> {}
        fn spec<'a>() -> () where 'a: 'static {
            if impls Tag<'a>: Static { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<'static>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_lifetime_independent() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait AnyLt {}
        impl<'a> AnyLt for Tag<'a> {}
        fn spec<'a>() -> () {
            if impls Tag<'a>: AnyLt { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            exists<'a> {
                spec::<'a>();
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_lifetime_named_twice() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Tr<'a> {}
        impl<'b> Tr<'b> for Tag<'b> {}
        fn spec<'a>() -> () {
            if impls Tag<'a>: Tr<'a> { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            exists<'x> {
                spec::<'x>();
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_lifetime_dependent_local_caller() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Static {}
        impl Static for Tag<'static> {}
        fn spec<'a>() -> () where may_spec(Tag<'a>: Static) {
            if impls Tag<'a>: Static { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            exists<'a> {
                spec::<'a>();
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(Tag<?lt_0>)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok, prints "1\n"
    "#]])
}

#[test]
fn if_impls_local_region_residue_on_signature() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec<'a>(x: &'a u32) -> () {
            exists<'x> {
                let y: &'x u32 = x;
                if impls &'x u32: Static { println!(1_u32); } else { println!(2_u32); }
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: err:
            crates/formality-rust/src/check/borrow_check/outlives.rs:56:1: no applicable rules for can_outlive { param_a: !lt_1, param_b: ' static, assumptions: {@ wf(?lt_2)}, env: TypeckEnv { env: Env { variables: [!lt_1, ?lt_2], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(()) }, outlives: {pending_outlives(!lt_1, ?lt_2), pending_outlives(?lt_2, ' static)} }

            crates/formality-rust/src/check/borrow_check/outlives.rs:56:1: no applicable rules for can_outlive { param_a: !lt_1, param_b: ' static, assumptions: {@ wf(?lt_2)}, env: TypeckEnv { env: Env { variables: [!lt_1, ?lt_2], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(()) }, outlives: {pending_outlives(!lt_1, ?lt_2), pending_outlives(?lt_2, ' static)} }
    "#]])
}

#[test]
fn if_impls_local_region_signature_entails() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec<'a>(x: &'a u32) -> () where 'a: 'static {
            exists<'x> {
                let y: &'x u32 = x;
                if impls &'x u32: Static { println!(1_u32); } else { println!(2_u32); }
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_1 u32)), via: !lt_0 : ' static, assumptions: {!lt_0 : ' static, @ wf(?lt_1)}, env: Env { variables: [!lt_0, ?lt_1], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_1 u32)), via: @ wf(?lt_1), assumptions: {!lt_0 : ' static, @ wf(?lt_1)}, env: Env { variables: [!lt_0, ?lt_1], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_1 u32)), via: !lt_0 : ' static, assumptions: {!lt_0 : ' static, @ wf(?lt_1)}, env: Env { variables: [!lt_0, ?lt_1], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_1 u32)), via: @ wf(?lt_1), assumptions: {!lt_0 : ' static, @ wf(?lt_1)}, env: Env { variables: [!lt_0, ?lt_1], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok
    "#]])
}

#[test]
fn if_impls_local_region_borrowed_from_static() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec(x: &'static u32) -> () {
            exists<'x> {
                let y: &'x u32 = x;
                if impls &'x u32: Static { println!(1_u32); } else { println!(2_u32); }
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok
    "#]])
}

#[test]
fn if_impls_free_local_region() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Static {}
        impl Static for Tag<'static> {}
        fn main() -> () {
            exists<'x> {
                if impls Tag<'x>: Static { println!(1_u32); } else { println!(2_u32); }
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(Tag<?lt_0>)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok, prints "1\n"
    "#]])
}

#[test]
fn if_impls_local_region_already_static() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec(x: &'static u32) -> () {
            exists<'x> {
                let y: &'x u32 = x;
                let z: &'static u32 = y;
                if impls &'x u32: Static { println!(1_u32); } else { println!(2_u32); }
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok
    "#]])
}

#[test]
fn if_impls_local_region_static_required_later() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec(x: &'static u32) -> () {
            exists<'x> {
                let y: &'x u32 = x;
                if impls &'x u32: Static { println!(1_u32); } else { println!(2_u32); }
                let z: &'static u32 = y;
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok
    "#]])
}

#[test]
fn if_impls_local_region_below_a_static_one() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec(x: &'static u32) -> () {
            exists<'x, 'p> {
                let y: &'x u32 = x;
                let z: &'static u32 = &'static *y;
                let arg: &'p u32 = &'p *y;
                if impls &'p u32: Static { println!(1_u32); } else { println!(2_u32); }
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_1 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ wf(?lt_1)}, env: Env { variables: [?lt_0, ?lt_1], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_1 u32)), via: @ wf(?lt_1), assumptions: {@ wf(?lt_0), @ wf(?lt_1)}, env: Env { variables: [?lt_0, ?lt_1], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_1 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ wf(?lt_1)}, env: Env { variables: [?lt_0, ?lt_1], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_1 u32)), via: @ wf(?lt_1), assumptions: {@ wf(?lt_0), @ wf(?lt_1)}, env: Env { variables: [?lt_0, ?lt_1], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok
    "#]])
}

#[test]
fn if_impls_higher_ranked_with_may_spec() {
    FormalityTest::new(crates![crate foo {
        trait Bar<'a> {}
        impl<'a> Bar<'a> for u32 {}
        fn spec<T>() -> () where may_spec(for<'a> T: Bar<'a>) {
            if impls for<'b> T: Bar<'b> { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<u32>();
            spec::<i32>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_higher_ranked_concrete() {
    FormalityTest::new(crates![crate foo {
        trait Bar<'a> {}
        impl<'a> Bar<'a> for u32 {}
        fn main() -> () {
            if impls for<'a> u32: Bar<'a> { println!(1_u32); } else { println!(2_u32); }
            if impls for<'a> i32: Bar<'a> { println!(1_u32); } else { println!(2_u32); }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_higher_ranked_decided_through_generic_caller() {
    FormalityTest::new(crates![crate foo {
        trait Bar<'a> {}
        impl<'a> Bar<'a> for u32 {}
        fn spec<T>() -> () where may_spec(for<'a> T: Bar<'a>) {
            if impls for<'b> T: Bar<'b> { println!(1_u32); } else { println!(2_u32); }
        }
        fn caller<T>() -> () where may_spec(for<'a> T: Bar<'a>) {
            spec::<T>();
        }
        fn main() -> () {
            caller::<u32>();
            caller::<i32>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_higher_ranked_bound_decides_instance() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl<'a> Tr<'a> for u32 {}
        fn needs<'x, T>() -> () where T: Tr<'x> { }
        fn spec<'x, T>() -> () where may_spec(for<'a> T: Tr<'a>) {
            if impls T: Tr<'x> { needs::<'x, T>(); println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            exists<'x> {
                spec::<'x, u32>();
                spec::<'x, i32>();
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_higher_ranked_bound_decides_instance_over_local_region() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl<'a> Tr<'a> for u32 {}
        fn needs<'x, T>() -> () where T: Tr<'x> { }
        fn spec<T>() -> () where may_spec(for<'a> T: Tr<'a>) {
            exists<'x> {
                if impls T: Tr<'x> { needs::<'x, T>(); println!(1_u32); } else { println!(2_u32); }
            }
        }
        fn main() -> () {
            spec::<u32>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_higher_ranked_bound_lifetime_dependent_undecided() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl Tr<'static> for u32 {}
        fn needs<'x, T>() -> () where T: Tr<'x> { }
        fn spec<'x, T>() -> () where may_spec(for<'a> T: Tr<'a>) {
            if impls T: Tr<'x> { needs::<'x, T>(); println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            exists<'x> {
                spec::<'x, u32>();
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(for <lt> Tr(u32, ^lt0_0)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            failed at (proven_set.rs) because
              `!lt_1 : ' static` cannot be restated without `!lt_1`
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_higher_ranked_instance_blanket_impl() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl<'a, T> Tr<'a> for T {}
        fn needs<'x, T>() -> () where T: Tr<'x> { }
        fn spec<'x, T>() -> () where may_spec(for<'a> T: Tr<'a>) {
            if impls T: Tr<'x> { needs::<'x, T>(); println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            exists<'x> {
                spec::<'x, u32>();
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_instance_bound_does_not_decide_higher_ranked() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Tr<'a> {}
        impl<'a> Tr<'a> for Tag<'a> {}
        fn needs_all<T>() -> () where for<'a> T: Tr<'a> { }
        fn spec<'x, T>() -> () where may_spec(T: Tr<'x>) {
            if impls for<'a> T: Tr<'a> { needs_all::<T>(); println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            exists<'x> {
                spec::<'x, Tag<'x>>();
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: for <lt> Tr(!ty_0, ^lt0_0), via: Tr(!ty_0, !lt_1), assumptions: {@ may_spec(Tr(!ty_0, !lt_1))}, env: Env { variables: [!lt_1, !ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Tr(!ty_0, !lt_2), via: @ may_spec(Tr(!ty_0, !lt_1)), assumptions: {@ may_spec(Tr(!ty_0, !lt_1))}, env: Env { variables: [!lt_1, !ty_0, !lt_2], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !ty_0 = Tag<?lt_3>, via: @ may_spec(Tr(!ty_0, !lt_2)), assumptions: {Tr(!ty_0, !lt_1), @ may_spec(Tr(!ty_0, !lt_2))}, env: Env { variables: [!lt_2, !ty_0, !lt_1, ?lt_3], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !ty_0 = Tag<?lt_3>, via: Tr(!ty_0, !lt_1), assumptions: {Tr(!ty_0, !lt_1), @ may_spec(Tr(!ty_0, !lt_2))}, env: Env { variables: [!lt_2, !ty_0, !lt_1, ?lt_3], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: !ty_0, via: @ may_spec(Tr(!ty_0, !lt_2)), assumptions: {Tr(!ty_0, !lt_1), @ may_spec(Tr(!ty_0, !lt_2))}, env: Env { variables: [!lt_2, !ty_0, !lt_1, ?lt_3], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: !ty_0, via: Tr(!ty_0, !lt_1), assumptions: {Tr(!ty_0, !lt_1), @ may_spec(Tr(!ty_0, !lt_2))}, env: Env { variables: [!lt_2, !ty_0, !lt_1, ?lt_3], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: Tag<?lt_3>, via: @ may_spec(Tr(!ty_0, !lt_2)), assumptions: {Tr(!ty_0, !lt_1), @ may_spec(Tr(!ty_0, !lt_2))}, env: Env { variables: [!lt_2, !ty_0, !lt_1, ?lt_3], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: Tag<?lt_3>, via: Tr(!ty_0, !lt_1), assumptions: {Tr(!ty_0, !lt_1), @ may_spec(Tr(!ty_0, !lt_2))}, env: Env { variables: [!lt_2, !ty_0, !lt_1, ?lt_3], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_local_region_via_bound() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec<'a>(x: &'a u32) -> () where may_spec(&'a u32: Static) {
            exists<'x> {
                let y: &'x u32 = x;
                if impls &'x u32: Static { println!(1_u32); } else { println!(2_u32); }
            }
        }
        fn caller(r: &'static u32) -> () {
            spec::<'static>(r);
        }
    }])
    .skip_execute()
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ may_spec(Static(&!lt_1 u32))}, env: Env { variables: [!lt_1, ?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "assumption" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ may_spec(Static(&!lt_1 u32))}, env: Env { variables: [!lt_1, ?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "assumption" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok
    "#]])
}

#[test]
fn if_impls_local_region_via_bound_already_equal() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec<'a>(x: &'a u32) -> () where may_spec(&'a u32: Static) {
            exists<'x> {
                let y: &'x u32 = x;
                let z: &'a u32 = y;
                if impls &'x u32: Static { println!(1_u32); } else { println!(2_u32); }
            }
        }
        fn caller(r: &'static u32) -> () {
            spec::<'static>(r);
        }
    }])
    .skip_execute()
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ may_spec(Static(&!lt_1 u32))}, env: Env { variables: [!lt_1, ?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "assumption" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ may_spec(Static(&!lt_1 u32))}, env: Env { variables: [!lt_1, ?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "assumption" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ may_spec(Static(&!lt_1 u32))}, env: Env { variables: [!lt_1, ?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "assumption" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ may_spec(Static(&!lt_1 u32))}, env: Env { variables: [!lt_1, ?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "assumption" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok
    "#]])
}

#[test]
fn if_impls_outright_with_bound_in_scope() {
    FormalityTest::new(crates![crate foo {
        trait Always {}
        impl<'a> Always for &'a u32 {}
        fn needs<'b>(y: &'b u32) -> () where &'b u32: Always { }
        fn spec<'a>(x: &'a u32) -> () where may_spec(&'a u32: Always) {
            exists<'x> {
                let local: u32 = 0_u32;
                let y: &'x u32 = &'x local;
                if impls &'x u32: Always { needs::<'x>(y); } else { }
            }
        }
    }])
    .skip_execute()
    .spec_modes(expect_test::expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]])
}

#[test]
fn may_spec_subtrait_bound_does_not_decide_supertrait_regions() {
    FormalityTest::new(crates![crate foo {
        trait Super {}
        trait Sub where Self: Super {}
        impl Super for u32 {}
        impl Sub for u32 {}
        impl Super for &'static u32 {}
        fn needs_super<T>(t: T) -> () where T: Super { }
        fn caller<'a>(x: &'a u32) -> () where may_spec(&'a u32: Sub) {
            if impls &'a u32: Super { needs_super::<&'a u32>(x); } else { }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Super(&!lt_0 u32), via: Sub(&!lt_0 u32), assumptions: {@ may_spec(Sub(&!lt_0 u32))}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: err:
            crates/formality-rust/src/check/borrow_check/outlives.rs:56:1: no applicable rules for can_outlive { param_a: !lt_1, param_b: ' static, assumptions: {@ may_spec(Sub(&!lt_1 u32))}, env: TypeckEnv { env: Env { variables: [!lt_1], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(()) }, outlives: {pending_outlives(!lt_1, ' static)} }
    "#]])
}

#[test]
fn may_spec_local_region_bound_and_impl_incomparable() {
    FormalityTest::new(crates![crate foo {
        trait Super {}
        impl Super for &'static u32 {}
        fn needs_super<'b>(y: &'b u32) -> () where &'b u32: Super { }
        fn spec<'x>(y: &'x u32) -> () where may_spec(&'x u32: Super) {
            if impls &'x u32: Super { needs_super::<'x>(y); } else { }
        }
        fn caller<'a>(x: &'a u32) -> () where may_spec(&'a u32: Super) {
            exists<'x> {
                let local: u32 = 0_u32;
                let y: &'x u32 = &'x local;
                spec::<'x>(y);
            }
        }
    }])
    .skip_execute()
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Super(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ may_spec(Super(&!lt_1 u32))}, env: Env { variables: [!lt_1, ?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "assumption" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: err:
            failed at (proven_set.rs) because
              no weakest set of region constraints among [{pending_outlives(' static, ?lt_2), pending_outlives(?lt_2, ' static)}, {pending_outlives(!lt_1, ?lt_2), pending_outlives(?lt_2, !lt_1)}, {pending_outlives(' static, ?lt_2), pending_outlives(?lt_2, ' static)}, {pending_outlives(!lt_1, ?lt_2), pending_outlives(?lt_2, !lt_1)}, {pending_outlives(?lt_2, ' static)}]
    "#]])
}

#[test]
fn may_spec_local_region_bound_accepted() {
    FormalityTest::new(crates![crate foo {
        trait Super {}
        impl Super for &'static u32 {}
        fn needs_super<'b>(y: &'b u32) -> () where &'b u32: Super { }
        fn spec<'x>(y: &'x u32) -> () where may_spec(&'x u32: Super) {
            if impls &'x u32: Super { needs_super::<'x>(y); } else { }
        }
        fn caller<'a>(x: &'a u32) -> () where may_spec(&'a u32: Super) {
            exists<'x> {
                let y: &'x u32 = x;
                spec::<'x>(y);
            }
        }
    }])
    .skip_execute()
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Super(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ may_spec(Super(&!lt_1 u32))}, env: Env { variables: [!lt_1, ?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "assumption" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Super(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), @ may_spec(Super(&!lt_1 u32))}, env: Env { variables: [!lt_1, ?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "assumption" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok
    "#]])
}

#[test]
fn if_impls_no_impl_with_bound_in_scope() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Tr {}
        fn spec<'a, 'b>() -> () where may_spec(Tag<'a>: Tr) {
            if impls Tag<'b>: Tr { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<'static, 'static>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "2\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn if_impls_bound_unifies_given_signature() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Static {}
        impl Static for Tag<'static> {}
        fn spec<'a, 'b>() -> () where may_spec(Tag<'a>: Static), 'a: 'b, 'b: 'a {
            if impls Tag<'b>: Static { println!(1_u32); } else { println!(2_u32); }
        }
        fn main() -> () {
            spec::<'static, 'static>();
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: ok, prints "1\n"
        commit-and-verify: as strict
    "#]])
}

#[test]
fn exploit_local_borrow_promoted_to_static() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn promote<'b>(y: &'b u32) -> &'static u32 where &'b u32: Static { trusted }
        fn launder<'a>(x: &'a u32) -> u32 {
            if impls &'a u32: Static {
                let s: &'static u32 = promote::<'a>(x);
                return *s;
            } else {
                return 0_u32;
            }
        }
        fn main() -> () {
            exists<'x> {
                let local: u32 = 22_u32;
                let y: &'x u32 = &'x local;
                let v: u32 = launder::<'x>(y);
                println!(v);
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: err:
            crates/formality-rust/src/check/borrow_check/outlives.rs:56:1: no applicable rules for can_outlive { param_a: !lt_1, param_b: ' static, assumptions: {}, env: TypeckEnv { env: Env { variables: [!lt_1], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(u32) }, outlives: {pending_outlives(!lt_1, ' static)} }
    "#]])
}

#[test]
fn exploit_local_borrow_promoted_to_static_with_may_spec() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn promote<'b>(y: &'b u32) -> &'static u32 where &'b u32: Static { trusted }
        fn launder<'a>(x: &'a u32) -> u32 where may_spec(&'a u32: Static) {
            if impls &'a u32: Static {
                let s: &'static u32 = promote::<'a>(x);
                return *s;
            } else {
                return 0_u32;
            }
        }
        fn main() -> () {
            exists<'x> {
                let local: u32 = 22_u32;
                let y: &'x u32 = &'x local;
                let v: u32 = launder::<'x>(y);
                println!(v);
            }
        }
    }])
    .spec_modes(expect_test::expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: err:
            the rule "borrow of disjoint places" at (nll.rs) failed because
              condition evaluated to false: `place_disjoint_from_place(&loan.place, &access.place)`
                &loan.place = local : u32
                &access.place = local : u32

            the rule "loan_not_required_by_universal_regions" at (nll.rs) failed because
              condition evaluated to false: `outlived_by_loan.iter().all(|p| match p
              {
                  Parameter::Ty(_) => false, Parameter::Lt(lt) => match lt.as_ref()
                  {
                      Lt::Static => false, Lt::Variable(Variable::UniversalVar(_)) => false,
                      Lt::Variable(Variable::ExistentialVar(_)) => true,
                      Lt::Variable(Variable::BoundVar(_)) =>
                      panic!("cannot outlive a bound var"), Lt::Erased => true,
                  }, Parameter::Const(_) => panic!("cannot outlive a constant"),
              })`

            the rule "write-indirect" at (nll.rs) failed because
              pattern `TypedPlaceExpressionData::Deref(place_loaned_ref)` did not match value `local`

            the rule "borrow of disjoint places" at (nll.rs) failed because
              condition evaluated to false: `place_disjoint_from_place(&loan.place, &access.place)`
                &loan.place = local : u32
                &access.place = local : u32

            the rule "loan_not_required_by_universal_regions" at (nll.rs) failed because
              condition evaluated to false: `outlived_by_loan.iter().all(|p| match p
              {
                  Parameter::Ty(_) => false, Parameter::Lt(lt) => match lt.as_ref()
                  {
                      Lt::Static => false, Lt::Variable(Variable::UniversalVar(_)) => false,
                      Lt::Variable(Variable::ExistentialVar(_)) => true,
                      Lt::Variable(Variable::BoundVar(_)) =>
                      panic!("cannot outlive a bound var"), Lt::Erased => true,
                  }, Parameter::Const(_) => panic!("cannot outlive a constant"),
              })`

            the rule "write-indirect" at (nll.rs) failed because
              pattern `TypedPlaceExpressionData::Deref(place_loaned_ref)` did not match value `local`

            the rule "borrow of disjoint places" at (nll.rs) failed because
              condition evaluated to false: `place_disjoint_from_place(&loan.place, &access.place)`
                &loan.place = local : u32
                &access.place = local : u32

            the rule "loan_not_required_by_universal_regions" at (nll.rs) failed because
              condition evaluated to false: `outlived_by_loan.iter().all(|p| match p
              {
                  Parameter::Ty(_) => false, Parameter::Lt(lt) => match lt.as_ref()
                  {
                      Lt::Static => false, Lt::Variable(Variable::UniversalVar(_)) => false,
                      Lt::Variable(Variable::ExistentialVar(_)) => true,
                      Lt::Variable(Variable::BoundVar(_)) =>
                      panic!("cannot outlive a bound var"), Lt::Erased => true,
                  }, Parameter::Const(_) => panic!("cannot outlive a constant"),
              })`

            the rule "write-indirect" at (nll.rs) failed because
              pattern `TypedPlaceExpressionData::Deref(place_loaned_ref)` did not match value `local`

            the rule "borrow of disjoint places" at (nll.rs) failed because
              condition evaluated to false: `place_disjoint_from_place(&loan.place, &access.place)`
                &loan.place = local : u32
                &access.place = local : u32

            the rule "loan_not_required_by_universal_regions" at (nll.rs) failed because
              condition evaluated to false: `outlived_by_loan.iter().all(|p| match p
              {
                  Parameter::Ty(_) => false, Parameter::Lt(lt) => match lt.as_ref()
                  {
                      Lt::Static => false, Lt::Variable(Variable::UniversalVar(_)) => false,
                      Lt::Variable(Variable::ExistentialVar(_)) => true,
                      Lt::Variable(Variable::BoundVar(_)) =>
                      panic!("cannot outlive a bound var"), Lt::Erased => true,
                  }, Parameter::Const(_) => panic!("cannot outlive a constant"),
              })`

            the rule "write-indirect" at (nll.rs) failed because
              pattern `TypedPlaceExpressionData::Deref(place_loaned_ref)` did not match value `local`
    "#]])
}

#[test]
fn a_reference_used_in_either_branch_keeps_its_loan_live() {
    for branch in ["{ println!(*r); } else {}", "{} else { println!(*r); }"] {
        let source = crates![crate example {
            #![feature(branch_specialization)]
            trait Tr {}
            fn choose<T>() -> () where may_spec(T: Tr) {
                exists<'x> {
                    let value: u32 = 1_u32;
                    let r: &'x u32 = &'x value;
                    value = 2_u32;
                    if impls T: Tr BRANCHES
                }
            }
        }]
        .replace("BRANCHES", branch);
        let err = a_mir_formality::test_program_ok(&source).unwrap_err();
        assert!(
            format!("{err:#}").contains("borrow of disjoint places"),
            "{err:#}"
        );
    }
}

#[test]
fn initialization_in_only_one_branch_does_not_reach_the_join() {
    for branch in ["{ value = 1_u32; }", "{} else { value = 1_u32; }"] {
        let source = crates![crate example {
            #![feature(branch_specialization)]
            trait Tr {}
            fn choose<T>() -> u32 where may_spec(T: Tr) {
                let value: u32;
                if impls T: Tr BRANCHES
                return value;
            }
        }]
        .replace("BRANCHES", branch);
        let err = a_mir_formality::test_program_ok(&source).unwrap_err();
        assert!(
            format!("{err:#}").contains("check_place_initialized"),
            "{err:#}"
        );
    }
}
