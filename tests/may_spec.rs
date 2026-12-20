//! Explicit `may_spec` where-clauses and the obligations they put on callers.
//! Behavior tests snapshot both decision modes with `FormalityTest::spec_modes`.

use a_mir_formality::{crates, FormalityTest};
use expect_test::expect;
use formality_macros::test;

#[test]
fn may_spec_requires_feature_gate() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn spec<T>() -> () where may_spec(T: Bar) { }
    }])
    .err(expect![[r#"
        the rule "check fn" at (fns.rs) failed because
          prove_where_clauses_well_formed([may_spec(!ty_1 : Bar)])

          Caused by:
              `may_spec` bounds require #![feature(branch_specialization)]"#]])
}

#[test]
fn may_spec_requires_feature_gate_on_impl() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        trait Baz {}
        impl<T> Baz for T where may_spec(T: Bar) {}
    }])
    .err(expect![[r#"
        the rule "check_trait_impl" at (impls.rs) failed because
          prove_where_clauses_well_formed([may_spec(!ty_1 : Bar)])

          Caused by:
              `may_spec` bounds require #![feature(branch_specialization)]"#]])
}

#[test]
fn may_spec_requires_feature_gate_on_struct() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        struct S<T> where may_spec(T: Bar) { value: T }
    }])
    .err(expect![[r#"
        the rule "check adt" at (adts.rs) failed because
          prove_where_clauses_well_formed([may_spec(!ty_1 : Bar)])

          Caused by:
              `may_spec` bounds require #![feature(branch_specialization)]"#]])
}

#[test]
fn may_spec_requires_feature_gate_with_for_all() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        fn spec<T>() -> () where may_spec(for<'a> T: Tr<'a>) { }
    }])
    .err(expect![[r#"
        the rule "check fn" at (fns.rs) failed because
          prove_where_clauses_well_formed([may_spec(for <lt> !ty_1 : Tr <^lt0_0>)])

          Caused by:
              `may_spec` bounds require #![feature(branch_specialization)]"#]])
}

#[test]
fn may_spec_requires_binder_inside() {
    FormalityTest::new(crates![crate foo {
        #![feature(branch_specialization)]
        trait Tr<'a> {}
        fn spec<T>() -> () where for<'a> may_spec(T: Tr<'a>) { }
    }])
    .err(expect![[r#"
        the rule "check fn" at (fns.rs) failed because
          prove_where_clauses_well_formed([for <lt> may_spec(!ty_1 : Tr <^lt0_0>)])

          Caused by:
              put `for<..>` inside `may_spec(...)`"#]]);
}

#[test]
fn may_spec_requires_feature_gate_on_associated_type() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        trait Tr {
            type Out : [] where may_spec(Self: Bar);
        }
    }])
    .err(expect![[r#"
        the rule "check associated ty" at (traits.rs) failed because
          prove_where_clauses_well_formed([may_spec(!ty_1 : Bar)])

          Caused by:
              `may_spec` bounds require #![feature(branch_specialization)]"#]])
}

#[test]
fn may_spec_accepts_non_trait_predicate() {
    FormalityTest::new(crates![crate foo {
        #![feature(branch_specialization)]
        fn spec<'a, T>() -> () where may_spec(T: 'a) { }
    }])
    .skip_execute()
    .ok()
}

#[test]
fn may_spec_accepted() {
    FormalityTest::new(crates![crate foo {
        #![feature(branch_specialization)]
        trait Bar<'a> {}
        fn spec<T>() -> () where may_spec(T: Bar<'static>), may_spec(for<'a> T: Bar<'a>) { }
    }])
    .skip_execute()
    .ok()
}

#[test]
fn may_spec_does_not_require_supertraits() {
    FormalityTest::new(crates![crate foo {
        #![feature(branch_specialization)]
        trait Super {}
        trait Sub where Self: Super {}
        fn spec<T>() -> () where may_spec(T: Sub) { }
    }])
    .skip_execute()
    .ok()
}

#[test]
fn may_spec_requires_well_formed_parameters() {
    FormalityTest::new(crates![crate foo {
        #![feature(branch_specialization)]
        trait Bar {}
        trait Baz {}
        struct S<T> where T: Bar { value: T }
        fn spec<T>() -> () where may_spec(S<T>: Baz) { }
    }])
    .err(expect![[r#"
        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ WellFormedTraitRef(Baz(S<!ty_0>)), via: @ may_spec(Baz(S<!ty_0>)), assumptions: {Baz(S<!ty_0>), @ may_spec(Baz(S<!ty_0>))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ WellFormedTraitRef(Baz(S<!ty_0>)), via: Baz(S<!ty_0>), assumptions: {Baz(S<!ty_0>), @ may_spec(Baz(S<!ty_0>))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Bar(!ty_0), via: @ may_spec(Baz(S<!ty_0>)), assumptions: {Baz(S<!ty_0>), @ may_spec(Baz(S<!ty_0>))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Bar(!ty_0), via: Baz(S<!ty_0>), assumptions: {Baz(S<!ty_0>), @ may_spec(Baz(S<!ty_0>))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        the rule "trait implied bound" at (prove_predicate.rs) failed because
          expression evaluated to an empty collection: `decls.trait_invariants()`"#]])
}

#[test]
fn may_spec_concrete_caller_decides() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        impl Bar for u32 {}
        fn spec<T>() -> () where may_spec(T: Bar) { }
        fn main() -> () {
            spec::<u32>();
            spec::<i32>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: ok, prints ""
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_generic_caller_without_bound() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn spec<T>() -> () where may_spec(T: Bar) { }
        fn caller<T>() -> () {
            spec::<T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_generic_caller_with_positive_bound() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn spec<T>() -> () where may_spec(T: Bar) { }
        fn caller<T>() -> () where T: Bar {
            spec::<T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_generic_caller_with_may_spec_bound() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn spec<T>() -> () where may_spec(T: Bar) { }
        fn caller<T>() -> () where may_spec(T: Bar) {
            spec::<T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_caller_bound_does_not_prove_wrapper_impl_prerequisite() {
    let program = crates![crate foo {
        #![feature(branch_specialization)]
        trait Keep {}
        struct Wrap<T> { value: T }
        struct OnlyStatic<'a> { value: &'a u32 }

        impl<T> Keep for Wrap<T> where T: Keep {}
        impl Keep for Wrap<OnlyStatic<'static>> {}

        fn needs<T>() -> () where may_spec(T: Keep) {}
        fn caller<T>() -> () where may_spec(T: Keep) {
            needs::<Wrap<T>>();
        }
    }];

    // OnlyStatic<'a> never implements Keep, but its wrapper implements Keep at 'static.
    a_mir_formality::test_program_ok(program).expect_err("the wrapper's bound is undecided");
}

#[test]
fn may_spec_subtrait_bound_does_not_decide_supertrait() {
    FormalityTest::new(crates![crate foo {
        trait Super {}
        trait Sub where Self: Super {}
        fn spec<T>() -> () where may_spec(T: Super) { }
        fn caller<T>() -> () where may_spec(T: Sub) {
            spec::<T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Super(!ty_0), via: Sub(!ty_0), assumptions: {@ may_spec(Sub(!ty_0))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Super(!ty_0), via: @ may_spec(Sub(!ty_0)), assumptions: {@ may_spec(Sub(!ty_0))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Sub(!ty_0), via: @ may_spec(Sub(!ty_0)), assumptions: {@ may_spec(Sub(!ty_0))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Sub(!ty_0), via: Super(?ty_1), assumptions: {@ may_spec(Sub(!ty_0))}, env: Env { variables: [!ty_0, ?ty_1], bias: Soundness, pending: [], allow_pending_outlives: true } }
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_supertrait_bound_does_not_decide_subtrait() {
    FormalityTest::new(crates![crate foo {
        trait Super {}
        trait Sub where Self: Super {}
        fn spec<T>() -> () where may_spec(T: Sub) { }
        fn caller<T>() -> () where may_spec(T: Super) {
            spec::<T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Sub(!ty_0), via: Super(!ty_0), assumptions: {@ may_spec(Super(!ty_0))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Sub(!ty_0), via: @ may_spec(Super(!ty_0)), assumptions: {@ may_spec(Super(!ty_0))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Sub(!ty_0), via: Super(?ty_1), assumptions: {@ may_spec(Super(!ty_0))}, env: Env { variables: [!ty_0, ?ty_1], bias: Soundness, pending: [], allow_pending_outlives: true } }
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_two_bounds() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        trait Baz {}
        fn spec<T>() -> () where may_spec(T: Bar), may_spec(T: Baz) { }
        fn caller<T>() -> () where may_spec(T: Baz), may_spec(T: Bar) {
            spec::<T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_negative_impl_does_not_decide_generic() {
    FormalityTest::new(crates![crate foo {
        #![feature(negative_impls)]
        trait Bar {}
        impl<T> !Bar for T {}
        fn spec<T>() -> () where may_spec(T: Bar) { }
        fn caller<T>() -> () {
            spec::<T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_non_lifetime_binder_is_undecided() {
    FormalityTest::new(crates![crate foo {
        #![feature(non_lifetime_binders)]
        trait Static {}
        fn spec() -> () where may_spec(for<T> T: Static) { }
        fn caller() -> () {
            spec();
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`

            the rule "local" at (nll.rs) failed because
              unknown local variable `spec`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_decided_downstream() {
    FormalityTest::new(crates![
        crate upstream {
            trait Bar {}
            fn spec<T>() -> () where may_spec(T: Bar) { }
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
    .skip_execute()
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_higher_ranked_bound_decides_instance() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        fn needs<'a, T>() -> () where may_spec(T: Tr<'a>) { }
        fn caller<'x, T>() -> () where may_spec(for<'a> T: Tr<'a>) {
            needs::<'x, T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_higher_ranked_bound_decides_same_bound() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        fn needs<T>() -> () where may_spec(for<'a> T: Tr<'a>) { }
        fn caller<T>() -> () where may_spec(for<'a> T: Tr<'a>) {
            needs::<T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_higher_ranked_bound_lifetime_dependent_undecided() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl Tr<'static> for u32 {}
        fn needs<T>() -> () where may_spec(for<'a> T: Tr<'a>) { }
        fn caller() -> () {
            needs::<u32>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            failed at (proven_set.rs) because
              `!lt_1 : ' static` cannot be restated without `!lt_1`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_nested_higher_ranked_bound_lifetime_dependent_undecided() {
    FormalityTest::new(crates![crate foo {
        trait Rel<'a, 'b> {}
        impl Rel<'static, 'static> for u32 {}
        fn needs<T>() -> () where may_spec(for<'a> for<'b> T: Rel<'a, 'b>) { }
        fn caller() -> () {
            needs::<u32>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            failed at (proven_set.rs) because
              `!lt_2 : ' static` cannot be restated without `!lt_2`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_refutes_higher_ranked_impl_for_static() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Rel<'b> {}
        impl<'a, 'b> Rel<'b> for Tag<'a> where 'b: 'a {}
        trait Outer {}
        impl<'a> Outer for Tag<'a> where for<'b> Tag<'a>: Rel<'b> {}

        // Some 'b does not outlive 'static, so the impl for Outer cannot apply.
        test { may_spec(Tag<'static>: Outer) }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_instance_bound_does_not_decide_higher_ranked() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        fn needs<T>() -> () where may_spec(for<'a> T: Tr<'a>) { }
        fn caller<'x, T>() -> () where may_spec(T: Tr<'x>) {
            needs::<T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: for <lt> Tr(!ty_0, ^lt0_0), via: Tr(!ty_0, !lt_1), assumptions: {@ may_spec(Tr(!ty_0, !lt_1))}, env: Env { variables: [!lt_1, !ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Tr(!ty_0, !lt_2), via: @ may_spec(Tr(!ty_0, !lt_1)), assumptions: {@ may_spec(Tr(!ty_0, !lt_1))}, env: Env { variables: [!lt_1, !ty_0, !lt_2], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_signature_outlives_can_decide_a_bound() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn needs<T>() -> () where may_spec(T: Static) { }
        fn caller<'a>() -> () where 'a: 'static {
            needs::<&'a u32>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
#[should_panic(expected = "no trait named `Missing`")]
fn may_spec_requires_a_declared_trait() {
    FormalityTest::new(crates![crate foo {
        #![feature(branch_specialization)]
        fn spec<T>() -> () where may_spec(T: Missing) { }
    }])
    .err(expect![[r#"
        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ WellFormedTraitRef(Missing(!ty_0)), via: @ may_spec(Missing(!ty_0)), assumptions: {Missing(!ty_0), @ may_spec(Missing(!ty_0))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ WellFormedTraitRef(Missing(!ty_0)), via: Missing(!ty_0), assumptions: {Missing(!ty_0), @ may_spec(Missing(!ty_0))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        the rule "trait well formed" at (prove_predicate.rs) failed because
          no trait named `Missing`"#]])
}

#[test]
#[should_panic(expected = "parameter 1 has kind ty but should have kind lt")]
fn may_spec_checks_trait_argument_kinds() {
    FormalityTest::new(crates![crate foo {
        #![feature(branch_specialization)]
        trait Tr<'a> {}
        fn spec<T>() -> () where may_spec(T: Tr<u32>) { }
    }])
    .err(expect![[r#"
        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ WellFormedTraitRef(Tr(!ty_0, u32)), via: @ may_spec(Tr(!ty_0, u32)), assumptions: {Tr(!ty_0, u32), @ may_spec(Tr(!ty_0, u32))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ WellFormedTraitRef(Tr(!ty_0, u32)), via: Tr(!ty_0, u32), assumptions: {Tr(!ty_0, u32), @ may_spec(Tr(!ty_0, u32))}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        the rule "trait well formed" at (prove_predicate.rs) failed because
          parameter 1 has kind ty but should have kind lt"#]])
}

#[test]
fn may_spec_generic_wrapper_decided_by_coherence() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        struct Wrapper<T> { value: T }
        fn spec<T>() -> () where may_spec(T: Bar) { }
        fn caller<T>() -> () {
            spec::<Wrapper<T>>();
        }
        fn main() -> () {
            caller::<u32>();
        }
    }])
    .skip_execute()
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_generic_wrapper_decided_by_coherence_with_local_region() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        struct Wrapper<T> { value: T }
        fn spec<T>() -> () where may_spec(T: Bar) { }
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
    .skip_execute()
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_upstream_wrapper_without_an_impl_is_decided() {
    FormalityTest::new(crates![
        crate upstream {
            trait Bar {}
            struct Wrapper<T> { value: T }
            fn spec<T>() -> () where may_spec(T: Bar) { }
        },
        crate downstream {
            fn caller<T>() -> () {
                spec::<Wrapper<T>>();
            }
        }
    ])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_probe_checks_impl_prerequisites_across_crates() {
    FormalityTest::new(crates![
        crate first { trait Rel<'a> {} },
        crate second {
            trait Inner {}
            impl Inner for u32 where for<'a> u32: Rel<'a> {}
            trait Outer {}
            impl Outer for u32 where may_spec(u32: Inner) {}
        },
        crate third {
            fn needs<T>() -> () where T: Outer {}
            fn caller() -> () { needs::<u32>(); }
        }
    ])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_probe_allows_a_downstream_impl_for_a_prerequisite() {
    FormalityTest::new(crates![
        crate upstream {
            struct Wrapper<T> { value: T }
            trait Inner {}
            trait Marker {}
            impl<T> Inner for Wrapper<T> where T: Marker {}
            fn spec<T>() -> () where may_spec(T: Inner) {}
        },
        crate client { fn caller<T>() -> () { spec::<Wrapper<T>>(); } },
        crate app {
            struct Yes {}
            impl Marker for Yes {}
        }
    ])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Marker(!ty_0), via: Inner(Wrapper<!ty_0>), assumptions: {Inner(Wrapper<!ty_0>)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_probe_accounts_for_a_lifetime_dependent_downstream_impl() {
    FormalityTest::new(crates![
        crate upstream {
            trait Marker<'a> {}
            struct Wrapper<T> { value: T }
            trait Inner<'a> {}
            impl<'a, T> Inner<'a> for Wrapper<T> where T: Marker<'a> {}
            fn spec<'a, T>() -> () where may_spec(T: Inner<'a>) {}
        },
        crate client {
            struct Local {}
            impl Marker<'static> for Local {}
            fn caller<'a>() -> () { spec::<'a, Wrapper<Local>>(); }
        }
    ])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: err:
            crates/formality-rust/src/check/borrow_check/outlives.rs:56:1: no applicable rules for can_outlive { param_a: !lt_1, param_b: ' static, assumptions: {}, env: TypeckEnv { env: Env { variables: [!lt_1], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(()) }, outlives: {pending_outlives(!lt_1, ' static)} }
    "#]]);
}

#[test]
fn may_spec_upstream_trait_local_wrapper_decided_by_coherence() {
    FormalityTest::new(crates![
        crate upstream {
            trait Bar {}
            fn spec<T>() -> () where may_spec(T: Bar) { }
        },
        crate downstream {
            struct Wrapper<T> { value: T }
            fn caller<T>() -> () {
                spec::<Wrapper<T>>();
            }
        }
    ])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_reference_can_be_decided_downstream() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        fn spec<T>() -> () where may_spec(T: Bar) { }
        fn caller<'a, T>() -> () {
            spec::<&'a T>();
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_impl_can_overlap_after_instantiation() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}
        trait Baz {}
        trait Bound {}
        impl<T> Bar for T where may_spec(T: Baz) {}
        impl<T> Bar for T where T: Bound {}
    }])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "different trait" at (coherence.rs) failed because
              condition evaluated to false: `impl_a.trait_id() != impl_b.trait_id()`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ! Bound(!ty_1), via: !ty_0 = !ty_1, assumptions: {!ty_0 = !ty_1, Bound(!ty_1), @ may_spec(Baz(!ty_0))}, env: Env { variables: [!ty_0, !ty_1], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ! Bound(!ty_1), via: @ may_spec(Baz(!ty_0)), assumptions: {!ty_0 = !ty_1, Bound(!ty_1), @ may_spec(Baz(!ty_0))}, env: Env { variables: [!ty_0, !ty_1], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ! Bound(!ty_1), via: Bound(!ty_1), assumptions: {!ty_0 = !ty_1, Bound(!ty_1), @ may_spec(Baz(!ty_0))}, env: Env { variables: [!ty_0, !ty_1], bias: Soundness, pending: [], allow_pending_outlives: false } }

            the rule "negative impl" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.neg_impl_decls(&trait_ref.trait_id)`

            the rule "not goal" at (coherence.rs) failed because
              failed to prove {!ty_1 = !ty_2, Bound(!ty_2), @ may_spec(Baz(!ty_1))} given {}, got [Constraints { env: Env { variables: [!ty_1, !ty_2], bias: Soundness, pending: [], allow_pending_outlives: false }, known_true: false, substitution: {} }]

            the rule "same impl" at (coherence.rs) failed because
              condition evaluated to false: `impl_a == impl_b`
                impl_a = impl <ty> Bar for ^ty0_0 where may_spec(^ty0_0 : Baz) { }
                impl_b = impl <ty> Bar for ^ty0_0 where ^ty0_0 : Bound { }
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_local_region_borrowed_from_static() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec<'b>(y: &'b u32) -> () where may_spec(&'b u32: Static) { }
        fn caller(r: &'static u32) -> () {
            exists<'x> {
                let y: &'x u32 = r;
                spec::<'x>(y);
            }
        }
    }])
    .spec_modes(expect![[r#"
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
    "#]]);
}

#[test]
fn may_spec_local_region_required_by_callee() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl<'a> Static for &'a u32 where 'a: 'static {}
        fn spec<'b>(y: &'b u32) -> () where 'b: 'static, may_spec(&'b u32: Static) { }
        fn caller(r: &'static u32) -> () {
            exists<'x> {
                let y: &'x u32 = r;
                spec::<'x>(y);
            }
        }
    }])
    .spec_modes(expect![[r#"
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
    "#]]);
}

#[test]
fn may_spec_refutes_unimplemented_trait_with_callee_outlives_bound() {
    FormalityTest::new(crates![crate foo {
        trait Bar {}

        fn spec<'b>(y: &'b u32) -> () where 'b: 'static, may_spec(&'b u32: Bar) { }

        fn caller(r: &'static u32) -> () {
            exists<'x> {
                let y: &'x u32 = r;
                spec::<'x>(y);
            }
        }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_cannot_refute_an_impl_with_an_undecided_may_spec_bound() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Inner {}
        impl Inner for Tag<'static> {}
        trait Outer {}
        impl<'a> Outer for Tag<'a> where may_spec(Tag<'a>: Inner) {}

        test { Tag<'static>: Outer }
        test<'a> { may_spec(Tag<'a>: Outer) }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Inner(Tag<!lt_0>)), via: Outer(Tag<!lt_0>), assumptions: {Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Inner(Tag<!lt_0>), via: Outer(Tag<!lt_0>), assumptions: {Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Tag<!lt_0> = Tag<' static>, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Tag<!lt_0> = Tag<' static>, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: Tag<!lt_0>, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: Tag<!lt_0>, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 = ' static, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 = ' static, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 : ' static, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 : ' static, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_outlives.rs:8:1: no applicable rules for prove_outlives { a: !lt_0, b: ' static, assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: !lt_0, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: !lt_0, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 : ' static, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 : ' static, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_outlives.rs:8:1: no applicable rules for prove_outlives { a: !lt_0, b: ' static, assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: ' static, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: ' static, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: Tag<' static>, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: Tag<' static>, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ' static = !lt_0, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ' static = !lt_0, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 : ' static, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 : ' static, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_outlives.rs:8:1: no applicable rules for prove_outlives { a: !lt_0, b: ' static, assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: ' static, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: ' static, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 : ' static, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: !lt_0 : ' static, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_outlives.rs:8:1: no applicable rules for prove_outlives { a: !lt_0, b: ' static, assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: !lt_0, via: Inner(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            crates/formality-rust/src/prove/prove_normalize.rs:54:1: no applicable rules for prove_normalize_via { goal: !lt_0, via: Outer(Tag<!lt_0>), assumptions: {Inner(Tag<!lt_0>), Outer(Tag<!lt_0>)}, env: Env { variables: [!lt_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_can_refute_an_impl_with_an_impossible_bound() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'a> { value: &'a u32 }
        trait Inner {}
        impl Inner for Tag<'static> {}
        trait Impossible {}
        trait Outer {}
        impl<'a> Outer for Tag<'a>
        where may_spec(Tag<'a>: Inner), Tag<'a>: Impossible {}

        test<'a> { may_spec(Tag<'a>: Outer) }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_on_impl_decided_inside_a_proof() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        trait Baz {}
        impl<T> Baz for T where may_spec(T: Static) {}
        fn needs_baz<T>() -> () where T: Baz { }
        fn caller(r: &'static u32) -> () {
            exists<'x> {
                let y: &'x u32 = r;
                needs_baz::<&'x u32>();
            }
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Baz(&?lt_0 u32), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), Baz(&?lt_0 u32)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: Baz(&?lt_0 u32), assumptions: {@ wf(?lt_0), Baz(&?lt_0 u32)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: Baz(&?lt_0 u32), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0), Baz(&?lt_0 u32)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(Static(&?lt_0 u32)), via: Baz(&?lt_0 u32), assumptions: {@ wf(?lt_0), Baz(&?lt_0 u32)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`

            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`
        commit-and-verify: ok
    "#]]);
}

#[test]
fn may_spec_local_region_bound_and_impl_incomparable() {
    FormalityTest::new(crates![crate foo {
        trait Super {}
        impl Super for &'static u32 {}
        fn spec<'x>(y: &'x u32) -> () where may_spec(&'x u32: Super) { }
        fn caller<'a>(x: &'a u32) -> () where may_spec(&'a u32: Super) {
            exists<'x> {
                let local: u32 = 0_u32;
                let y: &'x u32 = &'x local;
                spec::<'x>(y);
            }
        }
    }])
    .spec_modes(expect![[r#"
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
    "#]]);
}

#[test]
fn may_spec_local_region_bound_accepted() {
    FormalityTest::new(crates![crate foo {
        trait Super {}
        impl Super for &'static u32 {}
        fn spec<'x>(y: &'x u32) -> () where may_spec(&'x u32: Super) { }
        fn caller<'a>(x: &'a u32) -> () where may_spec(&'a u32: Super) {
            exists<'x> {
                let y: &'x u32 = x;
                spec::<'x>(y);
            }
        }
    }])
    .spec_modes(expect![[r#"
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
    "#]]);
}

#[test]
fn may_spec_cannot_extend_signature_lifetime_to_static() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec<'b>(y: &'b u32) -> () where may_spec(&'b u32: Static) { }
        fn caller<'a>(r: &'a u32) -> () {
            exists<'x> {
                let y: &'x u32 = r;
                spec::<'x>(y);
            }
        }
    }])
    .spec_modes(expect![[r#"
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
    "#]]);
}

#[test]
fn may_spec_cannot_extend_local_borrow_to_static() {
    FormalityTest::new(crates![crate foo {
        trait Static {}
        impl Static for &'static u32 {}
        fn spec<'a>(y: &'a u32) -> () where may_spec(&'a u32: Static) { }
        fn caller() -> () {
            exists<'x> {
                let local: u32 = 22_u32;
                let y: &'x u32 = &'x local;
                spec::<'x>(y);
            }
        }
    }])
    .spec_modes(expect![[r#"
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
    "#]]);
}

#[test]
fn may_spec_higher_ranked_bound_decides_instance_with_local_region() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        fn needs<'a, T>() -> () where may_spec(T: Tr<'a>) { }
        fn caller<T>() -> () where may_spec(for<'a> T: Tr<'a>) {
            exists<'x> {
                needs::<'x, T>();
            }
        }
    }])
    .spec_modes(expect![[r#"
        strict: ok
        commit-and-verify: as strict
    "#]]);
}

#[test]
fn may_spec_commit_and_verify_executes_higher_ranked_call() {
    FormalityTest::new(crates![crate foo {
        struct Tag<'b> { value: &'b u32 }
        trait Tr<'a> {}
        impl<'a, 'b> Tr<'a> for Tag<'b> where 'b: 'a {}
        fn needs<'b>() -> () where may_spec(for<'a> Tag<'b>: Tr<'a>) { }
        fn main() -> () {
            exists<'b> {
                needs::<'b>();
            }
        }
    }])
    .spec_modes(expect![[r#"
        strict: err:
            crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: @ may_spec(for <lt> Tr(Tag<?lt_0>, ^lt0_0)), via: @ wf(?lt_0), assumptions: {@ wf(?lt_0)}, env: Env { variables: [?lt_0], bias: Soundness, pending: [], allow_pending_outlives: true } }

            the rule "does not hold" at (may_spec.rs) failed because
              condition evaluated to false: `!may_hold(decls, env, assumptions, goal)`

            the rule "holds" at (may_spec.rs) failed because
              condition evaluated to false: `allowed_by_mode(&decls, &env, &c)`
        commit-and-verify: ok, prints ""
    "#]]);
}
