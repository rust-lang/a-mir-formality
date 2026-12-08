use a_mir_formality::{crates, FormalityTest};

#[test]
fn i128_is_copy() {
    FormalityTest::new(crates![crate test {
        fn require_copy<T>() -> () where T: Copy { trusted }
        fn main() -> () { require_copy::<i128>(); }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn u128_is_copy() {
    FormalityTest::new(crates![crate test {
        fn require_copy<T>() -> () where T: Copy { trusted }
        fn main() -> () { require_copy::<u128>(); }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn trait_with_valid_fn() {
    FormalityTest::new(crates![
        crate core {
            trait A {
                fn a() -> ();
            }
        }
    ])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn trait_with_valid_associated_type() {
    FormalityTest::new(crates![
        crate core {
            trait A {
                type Assoc : [];
            }
        }
    ])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
#[ignore = "ensures bounds WF check not yet implemented, see FIXME(#228)"]
fn trait_with_ill_formed_where_clause() {
    FormalityTest::new(crates![
        crate core {
            trait A<T> where T: B {}
            trait B {}
            trait C {
                type Assoc : [ A<u32> ];
            }
        }
    ])
    .rustc_err(expect_test::expect![[r#""#]])
    .err(expect_test::expect![[r#"
            the rule "trait implied bound" at (prove_predicate.rs) failed because
              expression evaluated to an empty collection: `decls.trait_invariants()`"#]]);
}

#[test]
fn associated_type_static_outlives_bound() {
    FormalityTest::new(crates![crate Foo {
        trait A { type Item: ['static]; }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn associated_type_outer_lifetime_outlives_bound() {
    FormalityTest::new(crates![crate Foo {
        trait A<'a> { type Item: ['a]; }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn associated_type_trait_and_outlives_bounds() {
    FormalityTest::new(crates![crate Foo {
        trait Bar {}
        trait A<'a> { type Item: [Bar, 'a]; }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn manually_drop_is_copy_when_its_body_is_copy() {
    FormalityTest::new(crates![crate test {
        fn require_copy<T>() where T: Copy { trusted }
        fn check<T>() where T: Copy { require_copy::<core::mem::ManuallyDrop<T>>(); }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}

#[test]
fn manually_drop_preserves_its_type_argument() {
    FormalityTest::new(crates![crate test {
        fn keep<T>(x: std::mem::ManuallyDrop<T>) -> core::mem::ManuallyDrop<T> { return x; }
    }])
    .skip_execute()
    .rustc_ok()
    .ok();
}
