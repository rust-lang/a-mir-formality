use a_mir_formality::{crates, FormalityTest};
use formality_core::test;
use formality_rust::{
    grammar::Predicate,
    prove::{prove, Program},
    rust::term,
};
use std::sync::Arc;

#[test]
fn hr_trait_bound_on_fn_with_body() {
    FormalityTest::new(crates![crate Foo {
        trait Trait<'a> {}
        fn foo<T>() -> () where for<'a> T: Trait<'a> {}
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn hr_trait_bound_at_body_lifetime() {
    FormalityTest::new(crates![crate Foo {
        trait Trait<'a> {}
        fn needs_one<'x, T>() -> () where T: Trait<'x> {}
        fn foo<T>() -> () where for<'a> T: Trait<'a> {
            exists<'r> {
                needs_one::<'r, T>();
            }
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn hr_trait_bound_at_lifetime_parameter() {
    FormalityTest::new(crates![crate Foo {
        trait Trait<'a> {}
        fn needs_one<'x, T>() -> () where T: Trait<'x> {}
        fn foo<'b, T>() -> () where for<'a> T: Trait<'a> {
            needs_one::<'b, T>();
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn hr_trait_bound_proves_hr_trait_bound() {
    FormalityTest::new(crates![crate Foo {
        trait Trait<'a> {}
        fn needs_all<T>() -> () where for<'a> T: Trait<'a> {}
        fn foo<T>() -> () where for<'a> T: Trait<'a> {
            needs_all::<T>();
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn trait_bound_does_not_prove_hr_trait_bound() {
    FormalityTest::new(crates![crate Foo {
        trait Trait<'a> {}
        fn needs_all<T>() -> () where for<'a> T: Trait<'a> {}
        fn foo<'b, T>() -> () where T: Trait<'b> {
            needs_all::<T>();
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0277]: the trait bound `for<'a10> T01: Trait<'a10>` is not satisfied
          --> lib.rs
           |
        13 |     needs_all::<T01>();
           |                 ^^^ the trait `for<'a10> Trait<'a10>` is not implemented for `T01`
           |
        note: required by a bound in `needs_all`
          --> lib.rs
           |
         3 | pub fn needs_all<T00>() -> ()
           |        --------- required by a bound in this function
         4 | where
         5 |     for<'a10> T00: Trait<'a10>,
           |                    ^^^^^^^^^^^ required by this bound in `needs_all`

        For more information about this error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        failed at (proven_set.rs) because
          `!lt_2 : !lt_1` cannot be restated without `!lt_2`"#]]);
}

/// The bound puts no constraint on the loan's lifetime, so the loan ends after its last use.
#[test]
fn hr_trait_bound_loan_ends_after_last_use() {
    FormalityTest::new(crates![crate Foo {
        trait Trait<'a> {}
        fn first<'x, T>(v: &'x u32) -> &'x u32 where T: Trait<'x> {
            return v;
        }
        fn foo<T>() -> u32 where for<'a> T: Trait<'a> {
            let v: u32 = 1_u32;
            exists<'r> {
                let r: &'r u32 = first::<'r, T>(&'r v);
                let n: u32 = *r;
                v = 2_u32;
                return n;
            }
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn hr_trait_bound_loan_still_live() {
    FormalityTest::new(crates![crate Foo {
        trait Trait<'a> {}
        fn first<'x, T>(v: &'x u32) -> &'x u32 where T: Trait<'x> {
            return v;
        }
        fn foo<T>() -> u32 where for<'a> T: Trait<'a> {
            let v: u32 = 1_u32;
            exists<'r> {
                let r: &'r u32 = first::<'r, T>(&'r v);
                v = 2_u32;
                return *r;
            }
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0506]: cannot assign to `v` because it is borrowed
          --> lib.rs
           |
        16 |         let mut r: &'_ u32 = first::<T00>(&v);
           |                                           -- `v` is borrowed here
        17 |         v = 2_u32;
           |         ^^^^^^^^^ `v` is assigned to here but it was already borrowed
        18 |         return *r;
           |                -- borrow later used here

        For more information about this error, try `rustc --explain E0506`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        the rule "borrow of disjoint places" at (nll.rs) failed because
          condition evaluated to false: `place_disjoint_from_place(&loan.place, &access.place)`
            &loan.place = v : u32
            &access.place = v : u32

        the rule "loan_cannot_outlive" at (nll.rs) failed because
          condition evaluated to false: `!outlived_by_loan.contains(&lifetime.upcast())`
            outlived_by_loan = {?lt_2}
            &lifetime.upcast() = ?lt_2

        the rule "write-indirect" at (nll.rs) failed because
          pattern `TypedPlaceExpressionData::Deref(place_loaned_ref)` did not match value `v`"#]]);
}

#[test]
fn hr_outlives_bound_gives_static() {
    FormalityTest::new(crates![crate Foo {
        fn needs_static<T>() -> () where T: 'static {}
        fn foo<T>() -> () where for<'a> T: 'a {
            needs_static::<T>();
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn hr_outlives_bound_gives_lifetime_parameter() {
    FormalityTest::new(crates![crate Foo {
        fn needs_one<'x, T>() -> () where T: 'x {}
        fn foo<'x, T>() -> () where for<'a> T: 'a {
            needs_one::<'x, T>();
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn hr_outlives_bound_proves_hr_outlives_bound() {
    FormalityTest::new(crates![crate Foo {
        fn needs_all<T>() -> () where for<'a> T: 'a {}
        fn foo<T>() -> () where for<'a> T: 'a {
            needs_all::<T>();
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

/// No binder here, but `for<'a> T: 'a` relies on the same rule.
#[test]
fn static_bound_gives_any_lifetime() {
    FormalityTest::new(crates![crate Foo {
        fn foo<'x, 'y>(v: &'x u32) -> &'y u32 where 'x: 'static {
            return v;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn erased_lifetime_does_not_enable_higher_ranked_impl() {
    let program = Program {
        crates: Arc::new(Program::program_from_items(vec![
            term("struct Tag<'a> where {}"),
            term("trait Rel<'b> where {}"),
            term("impl<'a, 'b> Rel<'b> for Tag<'a> where 'b: 'a {}"),
            term("trait Outer where {}"),
            term("impl<'a> Outer for Tag<'a> where for<'b> Tag<'a>: Rel<'b> {}"),
        ])),
        ..Program::empty()
    };

    let source_goal: Predicate = term("Outer(Tag<'static>)");
    assert!(!prove(program.clone(), (), (), source_goal).is_proven());

    let erased_goal: Predicate = term("Outer(Tag<'erased>)");
    assert!(!prove(program, (), (), erased_goal).is_proven());
}
