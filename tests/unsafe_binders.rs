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
