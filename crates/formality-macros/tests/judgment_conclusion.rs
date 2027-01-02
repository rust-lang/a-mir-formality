use formality_core::{cast_impl, DowncastTo, UpcastFrom};
use formality_macros::judgment_fn;

#[derive(Ord, PartialOrd, Eq, PartialEq, Clone, Debug, Hash)]
struct Literal {
    value: i32,
}
cast_impl!(Literal);

#[derive(Ord, PartialOrd, Eq, PartialEq, Clone, Debug, Hash)]
enum Expr {
    Literal(Literal),
}
cast_impl!(Expr);

impl DowncastTo<Literal> for Expr {
    fn downcast_to(&self) -> Option<Literal> {
        match &self {
            Expr::Literal(l) => Some(l.clone()),
        }
    }
}

impl UpcastFrom<Literal> for Expr {
    fn upcast_from(term: Literal) -> Self {
        Expr::Literal(term)
    }
}

judgment_fn! {
    fn foo(input: i32, literal: Expr) => (i32, Literal) {
        debug(input, literal)
        (
            (assert input == value)
            ---- ("literal")
            (foo(input, literal@Literal { value }) => (input, literal) )
        )
    }
}

#[test]
fn rebind_pattern_matching() {
    foo(2, Literal { value: 2 }).assert_ok(expect_test::expect!["{(2, Literal { value: 2 })}"]);
}
