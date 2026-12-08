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
    .skip_execute()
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
