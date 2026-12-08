use crate::grammar::{AtomicPredicate, Lt, Parameter, Predicates, RigidTy};
use crate::grammar::{Predicate, PredicateTy};
use crate::prove::{decls::Program, prove};
use formality_core::{judgment_fn, Set, To, Upcast};

use super::{constraints::Constraints, env::Env};

judgment_fn! {
    /// A *outlives* B if --
    ///
    /// * "as long as B is valid, A is valid"
    /// * "if A is invalidated, B *may* be invalidated"
    ///
    /// Outlives is "reflexive" -- `'a: 'a`.
    ///
    /// Examples:
    ///
    /// * `'static: 'a` -- true
    /// *
    ///
    /// Borrow check flow example
    ///
    /// ```rust,ignore
    /// fn main() {
    ///     let mut i = 22;
    ///     let p: &'?0 i32 = &i;
    ///     let q: &'?1 i32 = p;   // subtyping requires `&'?0 i32 <: &'?1: i32` requires `'?0: '?1`
    ///     if condition() {
    ///         i += 1;         // <- ok, `p` is dead
    ///     } else {
    ///         i += 1;         // <- error, `p` is live (via `q`)
    ///         println("{q}");
    ///     }
    /// }
    /// ```
    pub fn prove_outlives(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        a: Parameter,
        b: Parameter,
    ) => Constraints {
        debug(a, b, assumptions, env)

        trivial(a == b => {
            Constraints::none(env)
        })

        // 'static outlives us all
        (
            ----------------------------- ("static outlives everything")
            (prove_outlives(_decls, _env, _assumptions, Lt::Static, _b) => Constraints::none(env))
        )

        // Everything outlives 'erased
        (
            ----------------------------- ("anything outlives erased")
            (prove_outlives(_decls, _env, _assumptions, _a, Lt::Erased) => Constraints::none(env))
        )

        // 'erased outlives 'static
        (
            ----------------------------- ("erased outlives static")
            (prove_outlives(_decls, _env, _assumptions, Lt::Erased, Lt::Static) => Constraints::none(env))
        )

        // A rigid type `r` outlives `b` if all of `r`'s parameters outlive `b`
        (
            (prove(decls, env, assumptions, Predicates::all_outlives(parameters, b)) => c)
            ----------------------------- ("rigid types")
            (prove_outlives(decls, env, assumptions, RigidTy { name: _, parameters }, b) => c)
        )

        (
            (if let Some(components) = crate::prove::unsafe_binders::outlives_components(binder))
            (prove(decls, env, assumptions, Predicates::all_outlives(components, b)) => c)
            --- ("unsafe binder")
            (prove_outlives(decls, env, assumptions, PredicateTy::UnsafeBinder(binder), b) => c)
        )

        // 'a : 'b if  we can find `'a : 'b` in assumptions, or if there is transtive
        // outlive relationship (if we have 'a : 'c and 'c : 'b, then we'd know 'a : 'b).
        (
            (let all_outlives = transitively_outlived_by(assumptions, a))
            (if all_outlives.contains(&*b))!
            ----------------------------- ("outlive through assumption")
            (prove_outlives(_decls, env, assumptions, a, b) => Constraints::none(env))
        )

        // If `a` outlives 'static, it outlives everything.
        (
            (let all_outlives = transitively_outlived_by(assumptions, a))
            (if all_outlives.contains(&Lt::Static.to::<Parameter>()))!
            ----------------------------- ("outlive static through assumption")
            (prove_outlives(_decls, env, assumptions, a, _b) => Constraints::none(env))
        )

        // Rather than proving `'a: 'b` locally, we can add it to the environment
        // as a "pending obligation" and leave it to the caller to prove.
        // This is only allowed when `allow_pending_outlives` is set on the environment.
        (
            (if env.allow_pending_outlives())!
            ----------------------------- ("anything can be pending")
            (prove_outlives(_decls, env, _assumptions, a, b) => Constraints::none(
                env.with_pending(AtomicPredicate::outlives(a, b))
            ))
        )
    }
}

/// Given a region `r1`, find a set of all regions `r2` where `r1 : r2` transitively
/// according to the assumptions.
fn transitively_outlived_by(
    assumptions: impl Upcast<Predicates>,
    r1: impl Upcast<Parameter>,
) -> Set<Parameter> {
    let assumptions: Predicates = assumptions.upcast();
    let r1: Parameter = r1.upcast();
    let mut reachable = Set::new();

    reachable.insert(r1.clone());
    let mut worklist = vec![r1.clone()];

    // Take all the outlives assumptions.
    let outlives_assumptions: Vec<AtomicPredicate> = assumptions
        .iter()
        .filter_map(|wc| {
            let wc = match wc {
                // Holds for every `'a`, so it holds for 'static. A binder over a type
                // or const makes `instantiate_with` fail, so it is skipped.
                Predicate::ForAll(binder) => binder
                    .instantiate_with(vec![Lt::Static; binder.len()])
                    .ok()?,
                wc => wc,
            };
            if let Predicate::AtomicPredicate(AtomicPredicate::Outlives(r1, r2)) = wc {
                return Some(AtomicPredicate::Outlives(r1, r2));
            }
            None
        })
        .collect();

    // Find the set of lifetime that is transitively outlived by r1.
    while let Some(current) = worklist.pop() {
        for relation in outlives_assumptions.iter() {
            let AtomicPredicate::Outlives(r1, r2) = relation else {
                panic!("we should only have outlive relation here");
            };

            if *r1 == current {
                if reachable.insert(r2.clone()) {
                    worklist.push(r2.clone());
                }
            }
        }
    }

    reachable
}

// test case
//
// fn foo<'a, 'b>(x: &'a u32, y: &'b u32) -> &'b u32 where 'a: 'b  { x } // OK
// fn foo<'a, 'b>(x: &'a u32, y: &'b u32) -> &'b u32 where 'a: 'b  { y } // ERROR
// fn foo<'a, 'b, 'c>(x: &'a u32, y: &'c u32) -> &'c u32 where 'a: 'b, 'b: 'c  { x } // OK
// fn foo<'b>(x: &'static u32, y: &'b u32) -> &'b u32 { x } // OK
// fn foo<'b>(x: &'b u32, y: &'static u32) -> &'b u32 { x } // ERROR
//
// What is going on here?
//
// (1) Two *universal* (lifetime) variables, 'a and 'b
// (2) Assumption: `Outlives('a, 'b)`
// (3) Goal:
// - `Sub(&'a u32 <: &'b u32)`
//   - `Outlives('a: 'b)``
