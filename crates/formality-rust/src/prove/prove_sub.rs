use crate::grammar::{AtomicPredicate, Lt, Parameter, PredicateTy, Predicates, RigidTy, Ty};
use crate::prove::Constrained;
use formality_core::{judgment_fn, Upcast};

use crate::prove::prove_outlives::prove_outlives;
use crate::prove::{
    decls::Program, prove, prove_after::prove_after, prove_normalize::prove_normalize,
};

use super::{constraints::Constraints, env::Env};

judgment_fn! {
    pub fn prove_sub(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        a: Parameter,
        b: Parameter,
    ) => Constraints {
        debug(a, b, assumptions, env)

        assert(a.kind() == b.kind())

        trivial(a == b => Constraints::none(env))

        (
            (prove_normalize(decls, env, assumptions, x) => Constrained(y, c))
            (prove_after(decls, c, assumptions, AtomicPredicate::sub(y, z)) => c)
            ----------------------------- ("normalize-l")
            (prove_sub(decls, env, assumptions, x, z) => c)
        )

        (
            (prove_normalize(decls, env, assumptions, y) => Constrained(z, c))
            (prove_after(decls, c, assumptions, AtomicPredicate::sub(x, &z)) => c)
            ----------------------------- ("normalize-r")
            (prove_sub(decls, env, assumptions, x, y) => c)
        )

        (
            (let RigidTy { name: a_name, parameters: a_parameters } = a)
            (let RigidTy { name: b_name, parameters: b_parameters } = b)
            (if a_name == b_name)!
            (prove(decls, env, assumptions, rigid_sub_goals(a_name, a_parameters, b_parameters)) => c)
            ----------------------------- ("rigid")
            (prove_sub(decls, env, assumptions, Ty::RigidTy(a), Ty::RigidTy(b)) => c)
        )

        (
            (prove_outlives(decls, env, assumptions, a, b) => c)
            ----------------------------- ("lifetime => outlives")
            (prove_sub(decls, env, assumptions, a: Lt, b: Lt) => c)
        )

        (
            (crate::prove::unsafe_binders::sub_binders(decls, env, assumptions, a, b) => c)
            --- ("unsafe binders")
            (prove_sub(decls, env, assumptions, PredicateTy::UnsafeBinder(a), PredicateTy::UnsafeBinder(b)) => c)
        )
    }
}

// Mutable pointers are covariant in the reference lifetime and invariant
// in the pointee. Use both subtype directions so lifetime obligations on
// nested references flow to the borrow checker.
fn rigid_sub_goals(
    name: &crate::grammar::RigidName,
    a: &[Parameter],
    b: &[Parameter],
) -> Predicates {
    use crate::grammar::{PtrKind, RefKind, RigidName};
    let goals = Predicates::all_sub(a, b);
    match (name, a.last(), b.last()) {
        (RigidName::Ref(RefKind::Mut) | RigidName::Raw(PtrKind::Mut), Some(x), Some(y)) => {
            (goals, AtomicPredicate::sub(y, x)).upcast()
        }
        _ => goals,
    }
}
