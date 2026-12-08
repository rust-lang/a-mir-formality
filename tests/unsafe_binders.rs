use a_mir_formality::{crates, run_rustc, test_program_ok, FormalityTest};

#[test]
fn only_fresh_lifetimes_can_be_bound() {
    use formality_rust::{grammar::Ty, rust::try_term};

    for invalid in [
        "unsafe<T> u8",
        "unsafe<'a> unsafe<'a> u8",
        "unsafe<'_> u8",
        "unsafe<const N> u8",
        "unsafe u8",
        "unsafe<'a, 'a> u8",
        "unsafe<'static> u8",
        "unsafe<'a: 'static> u8",
    ] {
        assert!(
            try_term::<Ty>(invalid).is_err(),
            "unexpectedly parsed {invalid}"
        );
    }
    for valid in ["unsafe<> u8", "unsafe<'a> unsafe<'b> (&'a u8, &'b u8)"] {
        try_term::<Ty>(valid).unwrap();
    }
}

#[test]
fn binder_requires_feature_gate() {
    reject(crates![crate Foo {
        fn missing_gate(b: unsafe<> u32) {}
    }]);
}

#[test]
fn binder_argument_preserves_unsafe_call_check() {
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        unsafe fn reveal(b: unsafe<> u32) -> u32 { return unwrap_binder!(b); }
        fn main() { println!(reveal(wrap_binder!(42_u32))); }
    }]);
}

#[test]
fn binder_requires_a_no_drop_body_and_moves_by_default() {
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        struct NonCopy {}
        fn not_guaranteed(b: unsafe<> NonCopy) {}
    }]);
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn use_after_move(b: unsafe<> u8) {
            let first: unsafe<> u8 = b;
            let second: unsafe<> u8 = b;
        }
    }]);
}

#[test]
fn bound_lifetime_can_be_reinstantiated() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn hide<'x>(p: &'x u8) -> unsafe<'a> &'a u8 {
            return wrap_binder!(p);
        }
        fn reveal<'y>(b: unsafe<'a> &'a u8) -> &'y u8 {
            return unwrap_binder!(b);
        }
        fn narrow<'x>(b: unsafe<'a> (&'a u8, &'static u8)) -> unsafe<'b> (&'b u8, &'x u8) {
            return b;
        }
    }])
    .skip_execute()
    .ok();
}

#[test]
fn free_lifetime_survives_wrap_and_unwrap() {
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn invalid<'x>(p: &'x u8) -> &'static u8 {
            let b: unsafe<> &'x u8 = wrap_binder!(p);
            return unwrap_binder!(b);
        }
    }]);
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn invalid<'x>(b: unsafe<'a> (&'a u8, &'x u8)) -> &'static u8 {
            return unwrap_binder!(b).1;
        }
    }]);
}

#[test]
fn wrap_uses_the_destination_type() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn read(b: unsafe<> u32) -> u32 { return unwrap_binder!(b); }
        fn main() {
            let b: unsafe<> u32;
            b = (wrap_binder!(10_u32));
            println!(read(b));
            println!(read(wrap_binder!(20_u32)));
        }
    }])
    .expect_output("10\n20\n")
    .ok();
}

#[test]
#[ignore = "FIXME: check binder syntax in the crate that spells it"]
fn dependency_cannot_enable_the_binder_gate() {
    reject(crates![
        crate A { #![feature(unsafe_binders)] },
        crate B { fn f(b: unsafe<> u8) {} }
    ]);
}

#[test]
fn unwrap_projections_share_the_original_storage() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn disjoint(b: unsafe<> (u32, u32)) {
            exists<'x, 'y> {
                let x: &'x mut u32 = &'x mut unwrap_binder!(b).0;
                let y: &'y u32 = &'y unwrap_binder!(b).1;
                *x = *y;
            }
        }
    }])
    .skip_execute()
    .ok();
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn overlapping(b: unsafe<> (u32, u32)) {
            exists<'x> {
                let x: &'x mut u32 = &'x mut unwrap_binder!(b).0;
                unwrap_binder!(b).0 = 0_u32;
                println!(*x);
            }
        }
    }]);
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn mismatch(b: unsafe<> bool) { unwrap_binder!(b) = 0_u32; }
    }]);
}

#[test]
fn wrap_read_and_write_through_unwrap() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn main() {
            let b: unsafe<> u32 = wrap_binder!(1_u32);
            unwrap_binder!(b) = 42_u32;
            println!(unwrap_binder!(b));
            println!(unwrap_binder!(b));
        }
    }])
    .expect_output("42\n42\n")
    .ok();
}

#[test]
#[ignore = "FIXME: support field projection on an unwrapped temporary"]
fn project_field_of_unwrapped_call() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn id(b: unsafe<> (u8, u8)) -> unsafe<> (u8, u8) { return b; }
        fn f(b: unsafe<> (u8, u8)) -> u8 { return unwrap_binder!(id(b)).0; }
    }])
    .skip_execute()
    .ok();
}

#[test]
fn higher_ranked_and_empty_binders_are_distinct_from_the_body() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn specialize(b: unsafe<'a> &'a u8) -> unsafe<> &'static u8 { return b; }
        trait Marker {}
        impl Marker for unsafe<'a> &'a u8 {}
        impl Marker for &'static u8 {}
    }])
    .skip_execute()
    .ok();

    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn implicit_wrap(x: u8) -> unsafe<> u8 { return x; }
    }]);
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn generalize<'x>(b: unsafe<> &'x u8) -> unsafe<'a> &'a u8 { return b; }
    }]);
}

#[test]
fn mutable_referents_remain_invariant() {
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn invalid<'x>(b: unsafe<'a> &'a mut &'static u8) -> unsafe<'b> &'b mut &'x u8 {
            return b;
        }
    }]);
}

#[test]
fn impls_respect_the_binder() {
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        trait Tr {}
        impl Tr for unsafe<'a> &'a u8 {}
        impl Tr for unsafe<'b> &'b u8 {}
    }]);
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        struct Local {}
        impl Copy for unsafe<'a> &'a Local {}
    }]);
}

#[test]
fn each_bound_lifetime_has_one_instantiation_per_unwrap() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn independent<'x, 'y>(b: unsafe<'a, 'b> (&'a mut &'a u8, &'b mut &'b u8))
            -> (&'x mut &'x u8, &'y mut &'y u8) {
            return unwrap_binder!(b);
        }
    }])
    .skip_execute()
    .ok();

    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn repeated<'x, 'y>(b: unsafe<'a> (&'a mut &'a u8, &'a mut &'a u8))
            -> (&'x mut &'x u8, &'y mut &'y u8) {
            return unwrap_binder!(b);
        }
    }]);
}

#[test]
#[ignore = "FIXME(#220): account for the variance of ADT parameters"]
fn binder_preserves_invariance_of_a_user_defined_type() {
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        struct Cell<T> { value: *mut T }
        fn f<'x>(b: unsafe<> &'x Cell<&'static u8>) -> unsafe<> &'x Cell<&'x u8> {
            return b;
        }
    }]);
}

#[test]
fn well_formedness_under_nested_binders() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn generic<T>(b: unsafe<'a> &'a T) {}
        fn nested(b: unsafe<'a> core::mem::ManuallyDrop<unsafe<'b> (&'a u32, &'b u32)>) {}
    }])
    .skip_execute()
    .ok();

    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        struct NonCopy<'a> { p: &'a u8 }
        fn invalid(b: unsafe<'a> core::mem::ManuallyDrop<unsafe<> NonCopy<'a>>) {}
    }]);
}

#[test]
fn trait_impl_selects_the_wrapped_lifetime() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        trait Marker {}
        impl Marker for &'static u8 {}
        struct Needs<'a> where &'a u8: Marker { x: &'a u8 }
        fn pack(x: core::mem::ManuallyDrop<Needs<'static>>)
            -> unsafe<'a> core::mem::ManuallyDrop<Needs<'a>> {
            return wrap_binder!(x);
        }
        fn pack_with_bound<'x>(x: core::mem::ManuallyDrop<Needs<'x>>)
            -> unsafe<'a> core::mem::ManuallyDrop<Needs<'a>> where &'x u8: Marker {
            return wrap_binder!(x);
        }
    }])
    .skip_execute()
    .ok();
}

#[test]
#[ignore = "FIXME: reconcile nominal WF obligations on wrap with rustc"]
fn wrap_with_a_shared_bound_lifetime_and_a_nominal_obligation() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        trait Marker {}
        impl Marker for &'static u8 {}
        struct Needs<'a> where &'a u8: Marker { x: &'a u8 }
        fn pack<'x>(x: (core::mem::ManuallyDrop<Needs<'static>>, &'x u8))
            -> unsafe<'a> (core::mem::ManuallyDrop<Needs<'a>>, &'a u8) {
            return wrap_binder!(x);
        }
    }])
    .skip_execute()
    .ok();
}

#[test]
fn moves_through_unwrap_are_per_field() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        struct N {}
        fn f(b: unsafe<> (core::mem::ManuallyDrop<N>, core::mem::ManuallyDrop<N>)) {
            let first: core::mem::ManuallyDrop<N> = unwrap_binder!(b).0;
            let second: core::mem::ManuallyDrop<N> = unwrap_binder!(b).1;
        }
    }])
    .skip_execute()
    .ok();
    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        struct N {}
        fn f(b: unsafe<> (core::mem::ManuallyDrop<N>, core::mem::ManuallyDrop<N>)) {
            let first: core::mem::ManuallyDrop<N> = unwrap_binder!(b).0;
            let again: core::mem::ManuallyDrop<N> = unwrap_binder!(b).0;
        }
    }]);
}

#[test]
#[ignore = "FIXME: infer an unwrap lifetime between two upper and two lower bounds"]
fn unwrap_can_choose_an_unnamed_lifetime() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn open<'u, 'v, 'p, 'q>(b: unsafe<'a> (&'a &'u u8, &'a &'v u8))
            -> (&'p &'u u8, &'q &'v u8)
        where 'u: 'p, 'u: 'q, 'v: 'p, 'v: 'q {
            return unwrap_binder!(b);
        }
    }])
    .skip_execute()
    .ok();
}

#[test]
fn projection_with_a_bound_argument_contributes_its_free_outlives_components() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        trait Family<'a> { type Item: []; }
        trait Static { type Out: ['static]; }
        impl<T> Static for T where for<'a> T: Family<'a>, T: 'static {
            type Out = unsafe<'a> core::mem::ManuallyDrop<<T as Family<'a>>::Item>;
        }
    }])
    .skip_execute()
    .ok();

    reject(crates![crate Foo {
        #![feature(unsafe_binders)]
        trait Family<'a> { type Item: []; }
        trait Static { type Out: ['static]; }
        impl<T> Static for T where for<'a> T: Family<'a>, <T as Family<'static>>::Item: 'static {
            type Out = unsafe<'a> core::mem::ManuallyDrop<<T as Family<'a>>::Item>;
        }
    }]);
}

#[test]
fn sized_bound_follows_the_body() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        trait Needs<T> where T: Sized {}
        impl<T> Needs<unsafe<> core::mem::ManuallyDrop<T>> for u32 where T: Sized {}
    }])
    .skip_execute()
    .ok();
    // A free type parameter in a solver goal has no implicit Sized bound.
    // The equivalent surface Rust comparison uses T: ?Sized.
    assert!(!a_mir_formality::test_where_clause(
        crates![crate Foo { #![feature(unsafe_binders)] }],
        "forall<T> {} => { Sized(unsafe<> core::mem::ManuallyDrop<T>) }",
    )
    .is_proven());
}

#[test]
fn reference_round_trip_executes() {
    FormalityTest::new(crates![crate Foo {
        #![feature(unsafe_binders)]
        fn hide<'x>(p: &'x u32) -> unsafe<'a> &'a u32 {
            return wrap_binder!(p);
        }
        fn main() {
            let value: u32 = 42_u32;
            exists<'x> {
                let p: &'x u32 = &'x value;
                let b: unsafe<'a> &'a u32 = hide::<'x>(p);
                println!(*unwrap_binder!(b));
            }
        }
    }])
    .expect_output("42\n")
    .ok();
}

#[test]
fn binder_equality_preserves_lifetime_relationships() {
    let program = crates![crate Foo { #![feature(unsafe_binders)] }];
    for (goal, expected) in [
        (
            "{} => { unsafe<'a, 'b> (&'a u8, &'b u8) = unsafe<'a, 'b> (&'b u8, &'a u8) }",
            true,
        ),
        (
            "{} => { unsafe<'a, 'b> (&'a u8, &'b u8) = unsafe<'a> (&'a u8, &'a u8) }",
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

#[track_caller]
fn reject(input: &str) {
    formality_rust::rust::try_term::<formality_rust::grammar::Crates>(input).unwrap();
    assert!(
        test_program_ok(input).is_err(),
        "unexpectedly accepted {input}"
    );
    if run_rustc() {
        let (success, stderr) = formality_rust::to_rust::test_util::run_rustc(input);
        assert!(!success, "rustc accepted {input}");
        assert!(
            !stderr.contains("internal compiler error")
                && !stderr.contains("the compiler unexpectedly panicked"),
            "rustc crashed while checking {input}:\n{stderr}"
        );
    }
}
