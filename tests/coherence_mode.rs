use a_mir_formality::{crates, FormalityTest};
use expect_test::expect;

#[test]
fn shared_trait_domain() {
    for mode in ["domain = domain", "domain = global"] {
        FormalityTest::new(format!(
            "[crate core coherence({mode}) {{ trait Foo {{}} }},
              crate other {{}},
              crate client coherence({mode}) {{ impl Foo for u32 {{}} }}]"
        ))
        .skip_execute()
        .ok();
    }
}

#[test]
fn shared_type_domain() {
    FormalityTest::new(crates![
        crate core { trait Foo {} trait Bar {} },
        crate types coherence(domain = domain) { struct Key {} },
        crate client coherence(domain = domain) {
            impl Foo for Key {}
            impl !Bar for Key {}
        }
    ])
    .skip_execute()
    .ok();
}

#[test]
fn domains_require_both_crates_to_opt_in() {
    FormalityTest::new(crates![
        crate core coherence(domain = domain) { trait Foo {} },
        crate client coherence(crate) { impl Foo for u32 {} }
    ])
    .err(expect![[r#"
        the rule "fundamental rigid type" at (is_local.rs) failed because
          condition evaluated to false: `is_fundamental(decls, name)`
            decls = program([crate core coherence(domain= domain) { trait Foo <ty> { } }, crate client { impl Foo for u32 { } }], 222)
            name = (scalar u32)

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: false } }

        the rule "local trait" at (is_local.rs) failed because
          condition evaluated to false: `decls.is_local_trait_id(&goal.trait_id)`
            decls = program([crate core coherence(domain= domain) { trait Foo <ty> { } }, crate client { impl Foo for u32 { } }], 222)
            &goal.trait_id = Foo"#]]);
    FormalityTest::new(crates![
        crate core coherence(domain = domain) { trait Foo {} },
        crate client coherence(domain = other) { impl Foo for u32 {} }
    ])
    .err(expect![[r#"
        the rule "fundamental rigid type" at (is_local.rs) failed because
          condition evaluated to false: `is_fundamental(decls, name)`
            decls = program([crate core coherence(domain= domain) { trait Foo <ty> { } }, crate client coherence(domain= other) { impl Foo for u32 { } }], 222)
            name = (scalar u32)

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: false } }

        the rule "local trait" at (is_local.rs) failed because
          condition evaluated to false: `decls.is_local_trait_id(&goal.trait_id)`
            decls = program([crate core coherence(domain= domain) { trait Foo <ty> { } }, crate client coherence(domain= other) { impl Foo for u32 { } }], 222)
            &goal.trait_id = Foo"#]]);
}

#[test]
fn shared_domain_can_rule_out_an_upstream_impl() {
    FormalityTest::new(crates![
        crate core coherence(domain = domain) { trait Bound {} struct Key {} },
        crate client coherence(domain = domain) {
            trait Foo {}
            impl<T> Foo for T where T: Bound {}
            impl Foo for Key {}
        }
    ])
    .skip_execute()
    .ok();
}

#[test]
fn later_impl_can_activate_an_earlier_overlap() {
    let program = |extra: &str| {
        format!(
            "[crate core coherence(domain = domain) {{
              trait Bound {{}}
              trait Foo {{}}
              struct Key {{}}
              impl<T> Foo for T where T: Bound {{}}
              impl Foo for Key {{}}
          }},
          crate later coherence(domain = domain) {{ {extra} }}]"
        )
    };
    FormalityTest::new(program("")).skip_execute().ok();
    FormalityTest::new(program("impl Bound for u32 {}"))
        .skip_execute()
        .ok();
    FormalityTest::new(program("impl Bound for Key {}")).err(expect![[r#"
        the rule "different trait" at (coherence.rs) failed because
          condition evaluated to false: `impl_a.trait_id() != impl_b.trait_id()`

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ! Bound(!ty_0), via: !ty_0 = Key, assumptions: {!ty_0 = Key, Bound(!ty_0)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ! Bound(!ty_0), via: Bound(!ty_0), assumptions: {!ty_0 = Key, Bound(!ty_0)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        the rule "negative impl" at (prove_predicate.rs) failed because
          expression evaluated to an empty collection: `decls.neg_impl_decls(&trait_ref.trait_id)`

        the rule "not goal" at (coherence.rs) failed because
          failed to prove {!ty_1 = Key, Bound(!ty_1)} given {}, got [Constraints { env: Env { variables: [!ty_1], bias: Soundness, pending: [], allow_pending_outlives: false }, known_true: false, substitution: {} }]

        the rule "same impl" at (coherence.rs) failed because
          condition evaluated to false: `impl_a == impl_b`
            impl_a = impl <ty> Foo for ^ty0_0 where ^ty0_0 : Bound { }
            impl_b = impl Foo for Key { }"#]]);
}

#[test]
fn identical_impls_in_different_crates_are_distinct() {
    FormalityTest::new(crates![
        crate core coherence(domain = domain) { trait Foo {} impl Foo for u32 {} },
        crate client coherence(domain = domain) { impl Foo for u32 {} }
    ])
    .err(expect![[r#"
        the rule "different trait" at (coherence.rs) failed because
          condition evaluated to false: `impl_a.trait_id() != impl_b.trait_id()`

        the rule "inverted" at (coherence.rs) failed because
          expression evaluated to an empty collection: `wc_a.iter().chain(wc_b).flat_map(|wc| wc.invert())`

        failed at (proven_set.rs) because
          found an unconditionally true solution Constraints { env: Env { variables: [], bias: Completeness, pending: [], allow_pending_outlives: false }, known_true: true, substitution: {} }

        the rule "same impl" at (coherence.rs) failed because
          condition evaluated to false: `impl_a == impl_b`
            impl_a = impl Foo for u32 { }
            impl_b = impl Foo for u32 { }"#]]);
}

#[test]
fn later_negative_impl_conflicts_only_when_the_positive_bounds_hold() {
    let program = |extra: &str| {
        format!(
            "[crate core coherence(domain = domain) {{
              trait Bound {{}}
              trait Foo {{}}
              struct Key {{}}
              impl<T> Foo for T where T: Bound {{}}
          }},
          crate later coherence(domain = domain) {{ impl !Foo for Key {{}} }},
          crate binary coherence(domain = domain) {{ {extra} }}]"
        )
    };
    FormalityTest::new(program("")).skip_execute().ok();
    FormalityTest::new(program("impl Bound for Key {}")).err(expect![[r#"
        the rule "different trait" at (coherence.rs) failed because
          condition evaluated to false: `impl_a.trait_id() != impl_b.trait_id()`

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ! Bound(!ty_0), via: Bound(!ty_0), assumptions: {Key = !ty_0, Bound(!ty_0)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ! Bound(!ty_0), via: Key = !ty_0, assumptions: {Key = !ty_0, Bound(!ty_0)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        the rule "negative impl" at (prove_predicate.rs) failed because
          expression evaluated to an empty collection: `decls.neg_impl_decls(&trait_ref.trait_id)`

        the rule "not goal" at (coherence.rs) failed because
          failed to prove {Key = !ty_1, Bound(!ty_1)} given {}, got [Constraints { env: Env { variables: [!ty_1], bias: Soundness, pending: [], allow_pending_outlives: false }, known_true: false, substitution: {} }]

        the rule "same impl" at (coherence.rs) failed because
          condition evaluated to false: `impl_a == impl_b`
            impl_a = impl ! Foo for Key {}
            impl_b = impl <ty> Foo for ^ty0_0 where ^ty0_0 : Bound { }"#]]);
}

#[test]
fn drop_stays_crate_local() {
    FormalityTest::new(crates![
        crate types coherence(domain = domain) { struct Key {} },
        crate client coherence(domain = domain) {
            impl Drop for Key {
                fn drop<'a>(self: &'a mut Key) -> () {}
            }
        }
    ])
    .err(expect![[r#"
        the rule "Drop impl is always applicable" at (impls.rs) failed because
          `Drop` may only be implemented for types defined in the current crate: `Key` is defined in crate `types` but the impl is in crate `client`"#]]);
}

#[test]
fn negative_impls_must_also_be_disjoint() {
    FormalityTest::new(crates![
        crate core coherence(domain = domain) { trait Foo {} impl<T> !Foo for T {} },
        crate client coherence(domain = domain) { impl !Foo for u32 {} }
    ])
    .err(expect![[r#"
        the rule "different trait" at (coherence.rs) failed because
          condition evaluated to false: `impl_a.trait_id() != impl_b.trait_id()`

        the rule "inverted" at (coherence.rs) failed because
          expression evaluated to an empty collection: `wc_a.iter().chain(wc_b).flat_map(|wc| wc.invert())`

        the rule "not goal" at (coherence.rs) failed because
          failed to prove {u32 = !ty_1} given {}, got [Constraints { env: Env { variables: [!ty_1], bias: Soundness, pending: [], allow_pending_outlives: false }, known_true: false, substitution: {} }]

        the rule "same impl" at (coherence.rs) failed because
          condition evaluated to false: `impl_a == impl_b`
            impl_a = impl ! Foo for u32 {}
            impl_b = impl <ty> ! Foo for ^ty0_0 {}"#]]);
}

#[test]
fn recheck_against_an_upstream_blanket_impl_only_in_the_same_domain() {
    let program = |extra: &str| {
        format!(
            "[crate core {{
              trait Bound {{}}
              trait Foo {{}}
              impl<T> Foo for T where T: Bound {{}}
          }},
          crate base coherence(domain = domain) {{
              struct Key {{}}
              impl Foo for Key {{}}
          }},
          crate unrelated coherence(domain = other) {{}},
          crate later coherence(domain = domain) {{ {extra} }}]"
        )
    };
    // In 'unrelated', neither Bound nor Key is local. Rechecking there
    // would incorrectly reject the pair based on a possible remote impl.
    FormalityTest::new(program("")).skip_execute().ok();
    FormalityTest::new(program("impl Bound for Key {}")).err(expect![[r#"
        the rule "different trait" at (coherence.rs) failed because
          condition evaluated to false: `impl_a.trait_id() != impl_b.trait_id()`

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ! Bound(!ty_0), via: Bound(!ty_0), assumptions: {Key = !ty_0, Bound(!ty_0)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        crates/formality-rust/src/prove/prove_via.rs:9:1: no applicable rules for prove_via { goal: ! Bound(!ty_0), via: Key = !ty_0, assumptions: {Key = !ty_0, Bound(!ty_0)}, env: Env { variables: [!ty_0], bias: Soundness, pending: [], allow_pending_outlives: false } }

        the rule "negative impl" at (prove_predicate.rs) failed because
          expression evaluated to an empty collection: `decls.neg_impl_decls(&trait_ref.trait_id)`

        the rule "not goal" at (coherence.rs) failed because
          failed to prove {Key = !ty_1, Bound(!ty_1)} given {}, got [Constraints { env: Env { variables: [!ty_1], bias: Soundness, pending: [], allow_pending_outlives: false }, known_true: false, substitution: {} }]

        the rule "same impl" at (coherence.rs) failed because
          condition evaluated to false: `impl_a == impl_b`
            impl_a = impl Foo for Key { }
            impl_b = impl <ty> Foo for ^ty0_0 where ^ty0_0 : Bound { }"#]]);
}
