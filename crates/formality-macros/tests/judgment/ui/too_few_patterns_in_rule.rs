use formality_macros::judgment_fn;

fn main() {}

judgment_fn! {
    fn foo(input: i32, bar: i32) => () {
        debug()

        (
            ----("foo")
            (foo(input) => ())
        )
    }
}
