//! Rules for the lifetime binder in an `unsafe<'a> T` type.
use std::sync::Arc;

use crate::check::feature_gate_enabled_in_program;
use crate::grammar::{
    AtomicPredicate, Binder, FeatureGateName, Parameter, ParameterKind, Parameters, PredicateTy,
    Predicates, RigidName, RigidTy, TraitId, Ty,
};
use crate::prove::{
    combinators::for_all, enter_existentially_with_constraints, enter_universally_with_constraints,
    prove, prove_after::prove_after, prove_normalize, with_variables, Constrained, Constraints,
    Env, Program, ToPredicates,
};
use formality_core::{judgment_fn, Upcast};

type TyBinder = Binder<Arc<Ty>>;

judgment_fn! {
    pub(crate) fn binder_wf(
        decls: Program, env: Env, assumptions: Predicates,
        outer: Parameters, binder: TyBinder,
    ) => Constraints {
        debug(binder, assumptions, env)

        (
            (if feature_gate_enabled_in_program(decls, &FeatureGateName::UnsafeBinders))
            (if binder.kinds().iter().all(|k| *k == ParameterKind::Lt))
            (scope(enter_universally_with_constraints(decls, env, assumptions, &with_variables(binder)) => (env, (vars, inner))) with(c)
                (let bound: Parameters = (outer, vars).upcast())
                (body_wf(decls, env, assumptions, bound, inner) => c)
                (let ty = c.substitution().apply(inner))
                (guaranteed_no_drop(decls, c.env(), c.substitution().apply(assumptions), ty) => c1)
                (let c = c.seq(c1)))
            --- ("well-formed body with no drop glue")
            (binder_wf(decls, env, assumptions, outer, binder) => c)
        )
    }
}

// Like rustc's WF visitor, defer reference and nominal obligations that
// mention a lifetime bound here. Recheck them on the instantiated body when
// the binder is opened. Obligations on free parameters must still hold now.
judgment_fn! {
    fn body_wf(decls: Program, env: Env, assumptions: Predicates, bound: Parameters, p: Parameter) => Constraints {
        debug(p, bound)

        (
            (if !mentions_bound(p, bound))!
            (prove(decls, env, assumptions, AtomicPredicate::well_formed(p)) => c)
            --- ("ordinary WF")
            (body_wf(decls, env, assumptions, bound, p) => c)
        )

        (
            (if bound.contains(&lt.upcast()))
            --- ("bound lifetime")
            (body_wf(_decls, env, _assumptions, bound, lt: crate::grammar::Lt) => Constraints::none(env))
        )

        (
            (if mentions_bound(p, bound))!
            (for_all(decls, env, assumptions, parameters, &|d, e, a, p| body_wf(d, e, a, bound, p)) => c)
            (let goals = match name {
                RigidName::AdtId(id) => decls.program().adt_item_named(id)?.to_adt().binder.instantiate_with(parameters)?.where_clauses.to_predicates(),
                // A reference's outlives predicate mentions a bound region iff the reference does.
                _ => Predicates::t(),
            })
            (let free: Predicates = goals.into_iter().filter(|g| !mentions_bound(g, bound)).collect())
            (prove_after(decls, c, assumptions, free) => c)
            --- ("rigid type under a binder")
            (body_wf(decls, env, assumptions, bound, RigidTy { name, parameters }) => c)
        )

        (
            (if mentions_bound(p, bound))!
            (for_all(decls, env, assumptions, parameters, &|d, e, a, p| body_wf(d, e, a, bound, p)) => c)
            --- ("alias under a binder")
            (body_wf(decls, env, assumptions, bound, crate::grammar::AliasTy { parameters, .. }) => c)
        )

        (
            (if mentions_bound(p, bound))!
            (binder_wf(decls, env, assumptions, bound, binder) => c)
            --- ("nested binder")
            (body_wf(decls, env, assumptions, bound, PredicateTy::UnsafeBinder(binder)) => c)
        )
    }
}

fn mentions_bound(p: &impl crate::rust::Visit, bound: &Parameters) -> bool {
    p.free_variables()
        .iter()
        .any(|v| bound.contains(&v.upcast()))
}

/// Collect the parts of the body that must outlive a requested lifetime.
/// A projection mentioning a bound lifetime contributes its arguments. An
/// assumption about one instantiation of that projection cannot cover them all.
pub(super) fn outlives_components(binder: &TyBinder) -> Option<Parameters> {
    fn collect(p: Parameter, bound: &Parameters, result: &mut Parameters) -> Option<()> {
        if !mentions_bound(&p, bound) {
            result.push(p);
            return Some(());
        }
        match p {
            Parameter::Ty(ty) => match &*ty {
                Ty::RigidTy(RigidTy { parameters, .. })
                | Ty::AliasTy(crate::grammar::AliasTy { parameters, .. }) => {
                    for child in parameters {
                        collect(child.clone(), bound, result)?;
                    }
                }
                Ty::PredicateTy(PredicateTy::UnsafeBinder(binder)) => {
                    let (vars, inner) = binder.open();
                    collect(inner.upcast(), &(bound, vars).upcast(), result)?;
                }
                _ => return None,
            },
            Parameter::Lt(_) => {}
            Parameter::Const(_) => return None,
        }
        Some(())
    }

    let (vars, body) = binder.open();
    let mut components = vec![];
    collect(body.upcast(), &vars.upcast(), &mut components)?;
    Some(components)
}

// rustc's BikeshedGuaranteedNoDrop, for the types modeled here.
judgment_fn! {
    fn guaranteed_no_drop(decls: Program, env: Env, assumptions: Predicates, ty: Parameter) => Constraints {
        debug(ty, assumptions, env)

        (
            (let goal = TraitId::new("Copy").with_self(ty))
            (prove(decls, env, assumptions, goal) => c)
            --- ("Copy")
            (guaranteed_no_drop(decls, env, assumptions, ty: Ty) => c)
        )

        (
            --- ("reference")
            (guaranteed_no_drop(_decls, env, _assumptions, RigidTy { name: RigidName::Ref(_), .. }) => Constraints::none(env))
        )

        (
            --- ("raw pointer")
            (guaranteed_no_drop(_decls, env, _assumptions, RigidTy { name: RigidName::Raw(_), .. }) => Constraints::none(env))
        )

        (
            (for_all(decls, env, assumptions, parameters, &guaranteed_no_drop) => c)
            --- ("tuple")
            (guaranteed_no_drop(decls, env, assumptions, RigidTy { name: RigidName::Tuple(_), parameters }) => c)
        )

        (
            --- ("ManuallyDrop")
            (guaranteed_no_drop(_decls, env, _assumptions, RigidTy { name: RigidName::ManuallyDrop, .. }) => Constraints::none(env))
        )

        (
            (prove_normalize(decls, env, assumptions, ty) => Constrained(normalized, c))
            (guaranteed_no_drop(decls, c.env(), c.substitution().apply(assumptions), normalized) => c1)
            --- ("normalized body")
            (guaranteed_no_drop(decls, env, assumptions, crate::grammar::AliasTy { .. }) => c.seq(c1))
        )
    }
}

judgment_fn! {
    /// Solve the body's WF and its relation to the operand with the same
    /// witness. Only constraints on the caller may leave the binder.
    pub(crate) fn wrapped_operand(
        decls: Program, env: Env, assumptions: Predicates, input: (Ty, TyBinder),
    ) => Constraints {
        debug(input, env, assumptions)

        (
            (let (operand, binder) = input)
            (scope(enter_existentially_with_constraints(decls, env, assumptions, &with_variables(binder)) => (env, (vars, inner))) with(c)
                (let wf_vars: Predicates = vars.iter().map(AtomicPredicate::well_formed).collect())
                (let assumptions: Predicates = (assumptions, wf_vars).upcast())
                (prove(decls, env, assumptions, AtomicPredicate::well_formed(inner)) => c)
                (relation in [AtomicPredicate::sub(operand, inner), AtomicPredicate::equals(operand, Ty::never())])
                (prove_after(decls, c, assumptions, relation) => c))
            --- ("instantiate wrapped body")
            (wrapped_operand(decls, env, assumptions, input) => c)
        )
    }
}

judgment_fn! {
    pub(crate) fn sub_binders(decls: Program, env: Env, assumptions: Predicates, a: TyBinder, b: TyBinder) => Constraints {
        debug(a, b, assumptions, env)

        (
            // For every instantiation of the target, choose an instantiation of the source.
            (let inside = env.with_allow_pending_outlives(true))
            (scope(enter_universally_with_constraints(decls, inside, assumptions, b) => (env_b, rhs)) with(c)
                (scope(enter_existentially_with_constraints(decls, env_b, assumptions, a) => (env_a, lhs)) with(c)
                    (prove(decls, env_a, assumptions, AtomicPredicate::sub(lhs, rhs)) => c)))
            (let (c, goals) = finish_outlives(env, c))
            (prove_after(decls, c, assumptions, goals) => c)
            --- ("higher-ranked subtype")
            (sub_binders(decls, env, assumptions, a, b) => c)
        )
    }
}

fn finish_outlives(outer: &Env, c: &Constraints) -> (Constraints, Predicates) {
    let mut c = c.clone();
    // Body checking can defer free-region obligations. A standalone proof
    // must discharge them after eliminating the binder-local regions.
    if outer.allow_pending_outlives() {
        return (c, Predicates::t());
    }
    let goals = c.env.take_pending();
    c.env = c.env.with_allow_pending_outlives(false);
    (c, goals)
}

judgment_fn! {
    pub(crate) fn equate_binders(decls: Program, env: Env, assumptions: Predicates, a: TyBinder, b: TyBinder) => Constraints {
        debug(a, b, assumptions, env)

        (
            (match_binder(decls, env, assumptions, a, b) => c)
            (let (a, b) = c.substitution().apply((a, b)))
            (match_binder(decls, c.env(), c.substitution().apply(assumptions), b, a) => c1)
            --- ("higher-ranked equality")
            (equate_binders(decls, env, assumptions, a, b) => c.seq(c1))
        )
    }
}

judgment_fn! {
    fn match_binder(decls: Program, env: Env, assumptions: Predicates, a: TyBinder, b: TyBinder) => Constraints {
        debug(a, b, assumptions, env)

        (
            (scope(enter_universally_with_constraints(decls, env, assumptions, b) => (env_b, rhs)) with(c)
                (scope(enter_existentially_with_constraints(decls, env_b, assumptions, a) => (env_a, lhs)) with(c)
                    (prove(decls, env_a, assumptions, AtomicPredicate::equals(lhs, rhs)) => c)))
            --- ("match body")
            (match_binder(decls, env, assumptions, a, b) => c)
        )
    }
}
