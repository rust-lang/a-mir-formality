# Coherence checking

Coherence checking lives in `check/coherence.rs` and runs as part of crate checking.

## Coherence domains

By default each crate has its own coherence domain. Use `coherence(domain = domain)`
on a crate to share a domain with other crates that opt into `domain`. A trait
or ADT defined by any visible member counts as local for coherence.
Crates with `coherence(crate)` or no annotation remain separate.

## `check_coherence`

{judgment}`check_coherence`

At a high level, `check_coherence`:

* rejects duplicate impls in the current crate
* checks the current crate's impls against each other and its dependencies
* repeats the overlap checks of earlier crates in the same domain
* runs orphan checking for positive impls in the current crate
* runs orphan checking for negative impls in the current crate

## Orphan checking

{judgment}`orphan_check`

`orphan_check` instantiates the impl binder universally and proves that the trait reference is local under the impl's where-clauses.

Negative impls have the same structure:

{judgment}`orphan_check_neg`

## Overlap checking

For each pair of distinct declarations of the same trait, `overlap_check_impl`
tries to prove that the impls cannot both apply. This includes positive and
negative impls. Identical declarations in different crates count as distinct.

Each crate checks its own impls. A crate in a named domain can also add an
impl that makes two earlier impls overlap. It therefore repeats the comparisons
made by earlier members of its domain, using all impls visible to the current
crate. This includes comparisons with dependencies outside the domain.

For example, the following program fails when checking `extension`.

```text
[
    crate base coherence(domain = domain) {
        trait Bound {}
        trait Foo {}
        struct Key {}
        impl<T> Foo for T where T: Bound {}
        impl Foo for Key {}
    },
    crate extension coherence(domain = domain) {
        impl Bound for Key {}
    },
    crate binary {}
]
```

When checking `base`, the two impls of `Foo` are disjoint because `Key`
does not implement `Bound`. The impl in `extension` makes both apply to
`Key`. Removing that impl leaves the binary coherent.

## Proving locality

The `is_local` module determines whether a trait reference could have been defined locally, which is the key predicate for orphan checking:

{judgment}`is_local_trait_ref`

A parameter is considered local if it is a local type or a fundamental rigid type wrapping a local parameter:

{judgment}`is_local_parameter`

The complement — determining whether a trait reference *may* come from a remote crate — is used in coherence mode:

{judgment}`may_be_remote`
