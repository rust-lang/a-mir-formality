# Deciding trait bounds with `may_spec`

A `may_spec(T: Trait)` where-clause asks callers to settle whether
`T: Trait` holds. Either a yes or a no satisfies the obligation.

The `decide` judgment checks that obligation. It can prove the bound with
ordinary trait solving, use coherence to rule it out for every
instantiation, or use a matching `may_spec` bound in the caller's own
signature.

```rust,ignore
#![feature(branch_specialization)]

trait Bar {}
impl Bar for u32 {}

fn needs_decision<T>() -> () where may_spec(T: Bar) {}

fn forward<T>() -> () where may_spec(T: Bar) {
    needs_decision::<T>();
}

fn main() -> () {
    forward::<u32>(); // The impl proves the bound.
    forward::<i32>(); // Coherence rules out an impl.
}
```

{judgment}`decide`

An ambiguous proof or a possible remote impl blocks a negative decision.

## Branch specialization

`if impls` requires the same decision as a `may_spec` where-clause. Both
branches are type-checked. The then-branch can use the trait bound.

```rust,ignore
fn choose<T>() -> () where may_spec(T: Bar) {
    if impls T: Bar { println!(1_u32); } else { println!(2_u32); }
}
```

Codegen evaluates the bound for each monomorphization and emits the selected
branch. Free lifetimes are erased. A lifetime introduced by a higher-ranked
condition, such as `if impls for<'a> T: Tr<'a>`, remains universally bound.

The model rejects programs that enable both `branch_specialization` and
`adt_const_params`. Const blocks are compared structurally, so erasing a
lifetime in a block's type annotation can change which impl matches.

## Higher-ranked bounds

A higher-ranked assumption supplies the decision at each instance.
Proving the higher-ranked obligation itself requires a decision for a
fresh universal lifetime.

```rust,ignore
#![feature(branch_specialization)]

trait Tr<'a> {}

fn needs<'a, T>() -> () where may_spec(T: Tr<'a>) {}

fn forward<'x, T>() -> () where may_spec(for<'a> T: Tr<'a>) {
    needs::<'x, T>();
}
```

## Commit and verify

By default, a decision must add no region constraints. With
`spec_commit_and_verify`, borrow checking can verify new constraints.

```rust,ignore
#![feature(branch_specialization)]
#![feature(spec_commit_and_verify)]

trait Static {}
impl Static for &'static u32 {}

fn needs<'a>(r: &'a u32) -> () where may_spec(&'a u32: Static) {}

fn caller(r: &'static u32) -> () {
    exists<'x> {
        let y: &'x u32 = r;
        needs::<'x>(y); // This decision requires 'x == 'static.
    }
}
```

When proofs leave different constraints, the type checker requires a set
that all the alternatives entail.
