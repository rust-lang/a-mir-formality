//! Non-empty tuple const values need `adt_const_params` and `unsized_const_params`.

use a_mir_formality::{crates, FormalityTest};
use formality_core::test;

#[test]
fn tuple_const_without_gates_fails() {
    FormalityTest::new(crates![crate Foo {
        trait Foo<const C> where type_of_const C is (u32, bool) {}
        impl Foo<tuple(2) <> { u32(1), true }> for u32 {}
    }])
    .skip_execute()
    .err(expect_test::expect![[r#"
        the rule "tuple constant" at (prove_const_has_type.rs) failed because
          condition evaluated to false: `tuple_const_gates_enabled(&decls, &data)`
            &decls = program([crate core { trait Copy <ty> { } impl Copy for () { } impl Copy for u8 { } impl Copy for u16 { } impl Copy for u32 { } impl Copy for u64 { } impl Copy for u128 { } impl Copy for i8 { } impl Copy for i16 { } impl Copy for i32 { } impl Copy for i64 { } impl Copy for i128 { } impl Copy for bool { } impl Copy for usize { } impl Copy for isize { } impl <lt, ty> Copy for &^lt0_0 ^ty0_1 { } trait Drop <ty> { fn drop <lt> (self : &^lt0_0 mut ^ty1_0) where ^ty1_0 : ^lt0_0 ; } trait Derefable <ty> { type Target : [] ; } impl <lt, ty> Derefable for &^lt0_0 ^ty0_1 where ^ty0_1 : ^lt0_0 { type Target = ^ty1_1 ; } impl <lt, ty> Derefable for &^lt0_0 mut ^ty0_1 where ^ty0_1 : ^lt0_0 { type Target = ^ty1_1 ; } trait Sized <ty> { } }, crate Foo { trait Foo <ty, const> where type_of_const ^const0_1 is (u32, bool) { } impl Foo <tuple(2) <> { u32(1), true }> for u32 { } }], 222)
            &data = tuple(2) <> { u32(1), true }

        the rule "trait implied bound" at (prove_predicate.rs) failed because
          expression evaluated to an empty collection: `decls.trait_invariants()`"#]]);
}

#[test]
fn tuple_const_with_one_gate_fails() {
    FormalityTest::new(crates![crate Foo {
        #![feature(adt_const_params)]
        trait Foo<const C> where type_of_const C is (u32, bool) {}
        impl Foo<tuple(2) <> { u32(1), true }> for u32 {}
    }])
    .skip_execute()
    .err(expect_test::expect![[r#"
        the rule "tuple constant" at (prove_const_has_type.rs) failed because
          condition evaluated to false: `tuple_const_gates_enabled(&decls, &data)`
            &decls = program([crate core { trait Copy <ty> { } impl Copy for () { } impl Copy for u8 { } impl Copy for u16 { } impl Copy for u32 { } impl Copy for u64 { } impl Copy for u128 { } impl Copy for i8 { } impl Copy for i16 { } impl Copy for i32 { } impl Copy for i64 { } impl Copy for i128 { } impl Copy for bool { } impl Copy for usize { } impl Copy for isize { } impl <lt, ty> Copy for &^lt0_0 ^ty0_1 { } trait Drop <ty> { fn drop <lt> (self : &^lt0_0 mut ^ty1_0) where ^ty1_0 : ^lt0_0 ; } trait Derefable <ty> { type Target : [] ; } impl <lt, ty> Derefable for &^lt0_0 ^ty0_1 where ^ty0_1 : ^lt0_0 { type Target = ^ty1_1 ; } impl <lt, ty> Derefable for &^lt0_0 mut ^ty0_1 where ^ty0_1 : ^lt0_0 { type Target = ^ty1_1 ; } trait Sized <ty> { } }, crate Foo { #![feature(adt_const_params)] trait Foo <ty, const> where type_of_const ^const0_1 is (u32, bool) { } impl Foo <tuple(2) <> { u32(1), true }> for u32 { } }], 222)
            &data = tuple(2) <> { u32(1), true }

        the rule "trait implied bound" at (prove_predicate.rs) failed because
          expression evaluated to an empty collection: `decls.trait_invariants()`"#]]);
}

#[test]
fn empty_tuple_const_needs_adt_const_params_only() {
    FormalityTest::new(crates![crate Foo {
        #![feature(adt_const_params)]
        trait Foo<const C> where type_of_const C is () {}
        impl Foo<tuple(0) <> { }> for u32 {}
        fn main() -> () {}
    }])
    .rustc_ok()
    .ok()
}

#[test]
fn tuple_const_with_gates_compiles_with_rustc() {
    FormalityTest::new(crates![crate Foo {
        #![feature(adt_const_params)]
        #![feature(unsized_const_params)]
        trait Foo<const C> where type_of_const C is (u32, bool) {}
        impl Foo<tuple(2) <> { u32(1), true }> for u32 {}
        fn main() -> () {}
    }])
    .rustc_ok()
    .ok()
}

#[test]
fn empty_tuple_const_without_gates_fails() {
    FormalityTest::new(crates![crate Foo {
        trait Foo<const C> where type_of_const C is () {}
        impl Foo<tuple(0) <> { }> for u32 {}
    }])
    .skip_execute()
    .err(expect_test::expect![[r#"
        the rule "tuple constant" at (prove_const_has_type.rs) failed because
          condition evaluated to false: `tuple_const_gates_enabled(&decls, &data)`
            &decls = program([crate core { trait Copy <ty> { } impl Copy for () { } impl Copy for u8 { } impl Copy for u16 { } impl Copy for u32 { } impl Copy for u64 { } impl Copy for u128 { } impl Copy for i8 { } impl Copy for i16 { } impl Copy for i32 { } impl Copy for i64 { } impl Copy for i128 { } impl Copy for bool { } impl Copy for usize { } impl Copy for isize { } impl <lt, ty> Copy for &^lt0_0 ^ty0_1 { } trait Drop <ty> { fn drop <lt> (self : &^lt0_0 mut ^ty1_0) where ^ty1_0 : ^lt0_0 ; } trait Derefable <ty> { type Target : [] ; } impl <lt, ty> Derefable for &^lt0_0 ^ty0_1 where ^ty0_1 : ^lt0_0 { type Target = ^ty1_1 ; } impl <lt, ty> Derefable for &^lt0_0 mut ^ty0_1 where ^ty0_1 : ^lt0_0 { type Target = ^ty1_1 ; } trait Sized <ty> { } }, crate Foo { trait Foo <ty, const> where type_of_const ^const0_1 is () { } impl Foo <tuple(0) <> { }> for u32 { } }], 222)
            &data = tuple(0) <> { }

        the rule "trait implied bound" at (prove_predicate.rs) failed because
          expression evaluated to an empty collection: `decls.trait_invariants()`"#]]);
}

#[test]
fn nested_tuple_const_with_gates_compiles_with_rustc() {
    FormalityTest::new(crates![crate Foo {
        #![feature(adt_const_params)]
        #![feature(unsized_const_params)]
        trait Foo<const C> where type_of_const C is ((u32, bool), u32) {}
        impl Foo<tuple(2) <> { tuple(2) <> { u32(2), true }, u32(3) }> for u32 {}
        fn main() -> () {}
    }])
    .rustc_ok()
    .ok();
}

#[test]
fn single_element_tuple_const_with_gates_compiles_with_rustc() {
    FormalityTest::new(crates![crate Foo {
        #![feature(adt_const_params)]
        #![feature(unsized_const_params)]
        trait Foo<const C> where type_of_const C is (u32,) {}
        impl Foo<tuple(1) <> { u32(7) }> for u32 {}
        fn main() -> () {}
    }])
    .rustc_ok()
    .ok();
}
