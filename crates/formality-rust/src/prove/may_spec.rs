//! `may_spec(goal)` asks for one decision that covers the entire wrapped goal.

use crate::grammar::{Crate, Crates, FeatureGateName, Predicate, Predicates, Substitution};
use crate::prove::{
    binder_scope::enter_existentially,
    decls::Program,
    env::{Bias, Env},
    prove,
    prove_via::prove_via,
    Constraints,
};
use formality_core::{
    judgment::{ProofTree, Scope},
    judgment_fn, ProvenSet,
};

fn allowed_by_mode(decls: &Program, _env: &Env, c: &Constraints) -> bool {
    decls.feature_gate_enabled(&FeatureGateName::SpecCommitAndVerify)
        || (c.env().pending().is_empty() && c.substitution().is_empty())
}

struct DecideScope {
    pending: Vec<Predicate>,
}

fn enter_decide_scope(decls: &Program, env: &Env) -> (DecideScope, Env) {
    if decls.feature_gate_enabled(&FeatureGateName::SpecCommitAndVerify) {
        (DecideScope { pending: vec![] }, env.clone())
    } else {
        (
            DecideScope {
                pending: env.pending().to_vec(),
            },
            env.without_pending(),
        )
    }
}

impl Scope<(Constraints,)> for DecideScope {
    fn leave(&self, (mut c,): (Constraints,)) -> ProvenSet<(Constraints,)> {
        for pending in &self.pending {
            c.env = c.env.with_pending(pending.clone());
        }
        ProvenSet::singleton(((c,), ProofTree::leaf("leave positive decision")))
    }
}

/// Search for a witness at any instantiation of the free variables.
fn may_hold(decls: &Program, env: &Env, assumptions: &Predicates, goal: &Predicate) -> bool {
    // Probe in a fresh environment so every free variable can be chosen.
    // Keep any binders inside the query for the solver to open as usual.
    let mut probe_env = Env::new_with_bias(Bias::Completeness).with_allow_pending_outlives(true);
    let substitution: Substitution = env
        .variables()
        .iter()
        .map(|v| (v, probe_env.fresh_existential(v.kind())))
        .collect();
    // For this probe all visible crate versions are fixed. Treat their
    // declarations as local while leaving downstream instantiations open.
    // FIXME: We need a way to check whether any impls do or could hold in the
    // current program, not in some possible future program.
    let mut decls = decls.clone();
    if let [_, .., current] = decls.crates.crates.as_slice() {
        decls.crates = Crates {
            crates: vec![Crate {
                id: current.id.clone(),
                items: decls.crates.items_from_all_crates().cloned().collect(),
            }],
        }
        .into();
    }
    may_hold_inner(
        &decls,
        probe_env,
        &substitution.apply(assumptions),
        &substitution.apply(goal),
    )
}

fn may_hold_inner(decls: &Program, env: Env, assumptions: &Predicates, goal: &Predicate) -> bool {
    match goal {
        Predicate::ForAll(binder) => {
            let (_, (env, goal)) = enter_existentially(env, binder);
            may_hold_inner(decls, env, assumptions, &goal)
        }
        _ => prove(decls, env, assumptions, goal).is_proven(),
    }
}

judgment_fn! {
    /// `goal` is decided by an assumption or by trait solving.
    ///
    /// N.B.: The result records only that `goal` was decided, not whether it
    /// was proven or refuted. For `if impls`, codegen recovers the polarity
    /// by proving the bound on the monomorphized types after region erasure.
    pub fn decide(
        decls: Program,
        env: Env,
        assumptions: Predicates,
        goal: Predicate,
    ) => Constraints {
        debug(goal, assumptions, env)

        (
            (a in assumptions)!
            (scope(enter_decide_scope(&decls, &env) => decision_env) with(c)
                (prove_via(decls, decision_env, assumptions, a, Predicate::may_spec(goal)) => c)
                (if allowed_by_mode(&decls, &env, &c)))
            ----------------------------- ("assumption")
            (decide(decls, env, assumptions, goal) => c)
        )

        (
            (scope(enter_decide_scope(&decls, &env) => decision_env) with(c)
                (prove(decls, decision_env, assumptions, goal) => c)
                (if allowed_by_mode(&decls, &env, &c)))
            ----------------------------- ("holds")
            (decide(decls, env, assumptions, goal) => c)
        )

        (
            (if env.bias() == Bias::Soundness)
            (if !may_hold(decls, env, assumptions, goal))
            ----------------------------- ("does not hold")
            (decide(decls, env, assumptions, goal) => Constraints::none(env))
        )

        (
            (if env.bias() == Bias::Completeness)!
            ----------------------------- ("may be decided")
            (decide(_decls, env, _assumptions, _goal) => Constraints::none(env).ambiguous())
        )
    }
}
