use a_mir_formality::{crates, test_where_clause, FormalityTest};
use formality_core::test;

const MIRROR: &str = "[
    crate core {
        trait Mirror {
            type Assoc : [];
        }

        impl<T> Mirror for T {
            type Assoc = T;
        }
    }
]";

#[test]
fn test_mirror_normalizes_u32_to_u32() {
    test_where_clause(MIRROR, "exists<T> {} => {<u32 as Mirror>::Assoc = T}")
        .assert_ok(expect_test::expect!["{Constraints { env: Env { variables: [?ty_1], bias: Soundness, pending: [], allow_pending_outlives: false }, known_true: true, substitution: {?ty_1 => u32} }, Constraints { env: Env { variables: [?ty_1], bias: Soundness, pending: [], allow_pending_outlives: false }, known_true: true, substitution: {?ty_1 => <u32 as Mirror>::Assoc} }}"]);
}

#[test]
fn test_normalize_reference_with_impl_lifetime() {
    FormalityTest::new(crates![crate foo {
        trait Pick<'a> {
            type Out : [];
        }

        impl<'a> Pick<'a> for u32 {
            type Out = &'a u32;
        }

        // Dereferencing forces normalization during body checking.
        fn read(x: <u32 as Pick<'static>>::Out) -> u32 {
            return *x;
        }
    }])
    .skip_execute()
    .ok()
}
