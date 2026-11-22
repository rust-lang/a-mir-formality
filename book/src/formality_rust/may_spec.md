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
