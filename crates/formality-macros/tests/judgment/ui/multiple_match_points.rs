use formality_macros::judgment_fn;

fn main() {}

judgment_fn! {
    fn foo(input: i32) => () {
        debug()

        (
            (if input > 2)!
            (if input < 10)!
            ----("foo")
            (foo(input) => ())
        )
    }
}
