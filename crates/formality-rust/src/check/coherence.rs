use crate::grammar::{
    AtomicPredicate, Binder, Crate, CrateId, CrateItem, NegTraitImpl, Predicates, TraitId,
    TraitImpl, TraitRef, WhereClause,
};
use crate::prove::{enter_universally, Env, Program};

use super::{prove_goal, prove_not_goal};
use formality_core::{judgment_fn, term};

judgment_fn! {
    /// Runs coherence checking (orphan, overlap, duplicates) for the current crate.
    /// Returns ProvenSet<()> caller.
    pub(crate) fn check_coherence(program: Program, current_crate: Crate) => () {
        debug(program, current_crate)

        (
            // Recheck the pairs originally checked by each member of this domain.
            // A new impl may satisfy a bound that kept an earlier pair disjoint.
            (for_all(member in program.coherence_local_crates())
                (let (krate, dependencies) = member)
                (let local: Vec<_> = impls_in_crate(krate).collect())
                (let upstream: Vec<_> = dependencies.iter().flat_map(impls_in_crate).collect())
                (for_all(impl_a in local)
                    (for_all(impl_b in upstream.iter().chain(local))
                        (overlap_check_impl(program, impl_a, impl_b) => ()))))
            (for_all(trait_impl in program.trait_impls_in_crate(&current_crate))
                (orphan_check(program, trait_impl) => ()))
            (for_all(neg_trait_impl in program.neg_trait_impls_in_crate(&current_crate))
                (orphan_check_neg(program, neg_trait_impl) => ()))
            --- ("check_coherence")
            (check_coherence(program, current_crate) => ())
        )
    }
}

// Orphan rule (RFC 2451): prove the trait ref is local under the impl's where-clauses.
judgment_fn! {
    fn orphan_check(program: Program, impl_a: TraitImpl) => () {
        debug(program, impl_a)

        (
            (scope(enter_universally(Env::default(), &impl_a.binder) => (env, a)) with()
                (let trait_ref = a.trait_ref())
                (prove_goal(program, env, &a.where_clauses, AtomicPredicate::is_local(trait_ref)) => ()))
            --- ("orphan_check")
            (orphan_check(program, impl_a) => ())
        )
    }
}

judgment_fn! {
    fn orphan_check_neg(program: Program, impl_a: NegTraitImpl) => () {
        debug(program, impl_a)

        // The orphan check passes if
        // ∀P. ⌐ (coherence_mode => (wf(Ts) && cannot_be_proven(is_local_trait_ref)))
        //
        // TODO: feels like we do want a general "not goal", flipping existentials
        // and universals and the coherence mode
        // self.prove_not_goal(&env, &(Predicates::wf)) // ??
        (
            (scope(enter_universally(Env::default(), &impl_a.binder) => (env, a)) with()
                (let trait_ref = a.trait_ref())
                (prove_goal(program, env, &a.where_clauses, AtomicPredicate::is_local(trait_ref)) => ()))
            --- ("orphan_check_neg")
            (orphan_check_neg(program, impl_a) => ())
        )
    }
}

// Polarity matters when proving a bound, but the intersection of two
// impls depends only on their trait references and where clauses.
// Include the defining crate in equality. Duplicate declarations within
// a crate have already been rejected by check_for_duplicate_items.
#[term]
#[customize(debug)]
enum Impl {
    Positive(CrateId, TraitImpl),
    Negative(CrateId, NegTraitImpl),
}

impl std::fmt::Debug for Impl {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Impl::Positive(_, i) => i.fmt(f),
            Impl::Negative(_, i) => i.fmt(f),
        }
    }
}

impl Impl {
    fn trait_id(&self) -> &TraitId {
        match self {
            Impl::Positive(_, i) => i.trait_id(),
            Impl::Negative(_, i) => &i.binder.peek().trait_id,
        }
    }

    fn header(&self) -> Binder<(TraitRef, Vec<WhereClause>)> {
        match self {
            Impl::Positive(_, i) => i.binder.map(|a| (a.trait_ref(), a.where_clauses)),
            Impl::Negative(_, i) => i.binder.map(|a| (a.trait_ref(), a.where_clauses)),
        }
    }
}

fn impls_in_crate(krate: &Crate) -> impl Iterator<Item = Impl> + '_ {
    krate.items.iter().filter_map(move |item| match item {
        CrateItem::TraitImpl(i) => Some(Impl::Positive(krate.id.clone(), i.clone())),
        CrateItem::NegTraitImpl(i) => Some(Impl::Negative(krate.id.clone(), i.clone())),
        _ => None,
    })
}

judgment_fn! {
    /// Holds if `impl_a` and `impl_b` cannot apply to the same types.
    /// Trivially holds for the same impl or for impls of different traits.
    fn overlap_check_impl(program: Program, impl_a: Impl, impl_b: Impl) => () {
        debug(program, impl_a, impl_b)

        // An impl cannot overlap with itself
        (
            (if impl_a == impl_b)
            --- ("same impl")
            (overlap_check_impl(_program, impl_a, impl_b) => ())
        )

        // Impls of two distinct traits cannot overlap
        (
            (if impl_a.trait_id() != impl_b.trait_id())
            --- ("different trait")
            (overlap_check_impl(_program, impl_a, impl_b) => ())
        )

        // Example:
        //
        // Given two impls...
        //
        //   impl<P_a..> SomeTrait<T_a...> for T_a0 where Wc_a { }
        //   impl<P_b..> SomeTrait<T_b...> for T_b0 where Wc_b { }
        //
        // We want to prove that ∀P_a, ∀P_b ...
        // ... ¬(coherence_mode => (Ts_a = Ts_b ∧ Wc_a ∧ Wc_b))
        //
        // i.e., there is no overlap if, in coherence mode, if we can prove that either
        // * the parameters cannot be equated ¬(Ts_a = Ts_b)
        // * or the where-clauses don't hold (¬Wc_a || ¬Wc_b).
        //
        // TODO: feels like we do want a general "not goal", flipping existentials
        // and universals and the coherence mode.
        // self.prove_not_goal(&env, &(Predicates::wf))
        (
            (if impl_a != impl_b)
            (if impl_a.trait_id() == impl_b.trait_id())
            (scope(enter_universally(Env::default(), &impl_a.header()) => (env, (a, wc_a))) with()
                (scope(enter_universally(env, &impl_b.header()) => (env, (b, wc_b))) with()
                    (prove_not_goal(program, env, (), (Predicates::all_eq(&a.parameters, &b.parameters), wc_a, wc_b)) => ())))
            --- ("not goal")
            (overlap_check_impl(program, impl_a, impl_b) => ())
        )

        // try inverted where-clauses from Wc_a / Wc_b (e.g. T: Debug => T: !Debug).
        // If (equal params ∧ Wc_a ∧ Wc_b) => Wc_i is provable the two impls cannot both apply.
        (
            (if impl_a != impl_b)
            (if impl_a.trait_id() == impl_b.trait_id())
            (scope(enter_universally(Env::default(), &impl_a.header()) => (env, (a, wc_a))) with()
                (scope(enter_universally(env, &impl_b.header()) => (env, (b, wc_b))) with()
                    (wc in wc_a.iter().chain(wc_b).flat_map(|wc| wc.invert()))
                    (prove_goal(program, env, (Predicates::all_eq(&a.parameters, &b.parameters), wc_a, wc_b), wc) => ())))
            --- ("inverted")
            (overlap_check_impl(program, impl_a, impl_b) => ())
        )
    }
}
