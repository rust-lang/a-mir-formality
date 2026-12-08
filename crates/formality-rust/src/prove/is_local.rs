use crate::{
    grammar::{
        AliasTy, Lt, Parameter, PredicateTy, Predicates, RigidName, RigidTy, TraitRef, Ty, Variable,
    },
    prove::Constrained,
};
use formality_core::judgment_fn;

use crate::prove::{
    binder_scope::{enter_existentially, enter_universally},
    combinators::for_all,
    decls::Program,
    env::Bias,
    negation::may_not_be_provable,
    prove_normalize::prove_normalize,
    Constraints, Env,
};

// From https://rust-lang.github.io/rfcs/2451-re-rebalancing-coherence.html:
//
// Given `impl<P1..=Pn> Trait<T1..=Tn> for T0`, an impl is valid only if at least one of the following is true:
//
// - `Trait` is a local trait
// - All of
//  - At least one of the types `T0..=Tn` must be a local type. Let `Ti` be the
//    first such type.
//  - No uncovered type parameters `P1..=Pn` may appear in `T0..Ti` (excluding
//    `Ti`)
//
// Given the following definitions:
//
// Covered Type: A type which appears as a parameter to another type. For example,
// `T` is uncovered, but the `T` in `Vec<T>` is covered. This is only relevant for
// type parameters.
//
// Fundamental Type: A type for which you cannot add a blanket impl backwards
// compatibly. This includes `&`, `&mut`, and `Box`. Any time a type `T` is
// considered local, `&T`, `&mut T`, and `Box<T>` are also considered local.
// Fundamental types cannot cover other types. Any time the term "covered type" is
// used, `&T`, `&mut T`, and `Box<T>` are not considered covered.
//
// Local Type: A struct, enum, or union which was defined in the current crate.
// This is not affected by type parameters. `struct Foo` is considered local, but
// `Vec<Foo>` is not. `LocalType<ForeignType>` is local. Type aliases and trait
// aliases do not affect locality.

judgment_fn! {
    /// True if `goal` may be implemented in a crate that is not the current one.
    /// This could be a downstream crate that we cannot see, or it could be a future
    /// (semver-compatible) version of an upstream crate.
    ///
    /// Note that per RFC #2451, upstream crates are not permitted to add blanket impls
    /// and so new upstream impls for local types cannot be added.
    pub fn may_be_remote(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        goal: TraitRef,
    ) => Constraints {
        debug(assumptions, goal, env)
        assert(env.bias() == Bias::Completeness)

        (
            (may_be_downstream_trait_ref(decls, env, assumptions, goal) => c)
            --- ("may be defined downstream")
            (may_be_remote(decls, env, assumptions, goal) => c)
        )

        (
            // In principle this rule could be removed and preserve soundness,
            // but then we would accept code that is very prone to semver failures.
            (may_not_be_provable(env, assumptions, goal, |env, assumptions, goal| is_local_trait_ref(decls, &env, assumptions, goal)) => c)
            --- ("may be added by upstream in a minor release")
            (may_be_remote(decls, env, assumptions, goal) => c)
        )
    }
}

judgment_fn! {
    /// True if an impl defining this trait-reference could appear in a downstream crate.
    fn may_be_downstream_trait_ref(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        goal: TraitRef,
    ) => Constraints {
        debug(goal, assumptions, env)
        assert(env.bias() == Bias::Completeness)
        (
            // There may be a downstream parameter at position i...
            (p in &goal.parameters)
            (may_be_downstream_parameter(decls, env, assumptions, p) => c)
            --- ("may_be_downstream_trait_ref")
            (may_be_downstream_trait_ref(decls, env, assumptions, goal) => c)
        )
    }
}

judgment_fn! {
    fn may_be_downstream_parameter(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        parameter: Parameter,
    ) => Constraints {
        debug(parameter, assumptions, env)
        assert(env.bias() == Bias::Completeness)
        (
            // existential variables *could* be inferred to downstream types; depends on the substitution
            // we ultimately have.
            --- ("type variable")
            (may_be_downstream_parameter(_decls, env, _assumptions, Ty::Variable(Variable::ExistentialVar(_)))
                => Constraints::none(env))
        )

        // If `parameter` is an alias which refers a type which may be
        // from a downstream crate, it may be normalized to that type,
        // so recurse into it.
        //
        // We only do so if the alias cannot be normalized to a type which
        // is definitely not a downstream parameter.
        (
            // (a) there is some parameter in the alias that may be downstream
            (p in parameters.iter())
            (may_contain_downstream_type(decls, env, assumptions, p) => ())

            // (b) the alias cannot be normalized to something that may not be downstream
            (may_not_be_provable(env, assumptions, &AliasTy::new(name, parameters), |env, assumptions, alias|
                normalizes_to_not_downstream(decls, &env, &assumptions, &alias)
            ) => c)
            --- ("via normalize")
            (may_be_downstream_parameter(decls, env, assumptions, AliasTy { name, parameters }) => c)
        )


        (
            (if is_fundamental(decls, name))
            (p in parameters.iter())
            (may_be_downstream_parameter(decls, env, assumptions, p) => c)
            --- ("fundamental rigid type")
            (may_be_downstream_parameter(decls, env, assumptions, RigidTy { name, parameters }) => c)
        )
    }
}

judgment_fn! {
    fn may_contain_downstream_type(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        parameter: Parameter,
    ) => () {
        debug(parameter, assumptions, env)
        assert(env.bias() == Bias::Completeness)

        // Existential variables could be downstream
        (
            --- ("existential variable")
            (may_contain_downstream_type(_decls, _env, _assumptions,
                Ty::Variable(Variable::ExistentialVar(_))) => ())
        )

        // Rigid types: recurse into parameters
        (
            (p in parameters.iter())
            (may_contain_downstream_type(decls, env, assumptions, p) => ())
            --- ("rigid type parameter")
            (may_contain_downstream_type(decls, env, assumptions,
                RigidTy { name: _, parameters }) => ())
        )

        // Alias types: normalize and check result
        (
            (prove_normalize(decls, env, assumptions, parameter) => Constrained(p, c))
            (let assumptions = c.substitution().apply(assumptions))
            (may_contain_downstream_type(decls, env, assumptions, p) => ())
            --- ("via normalize")
            (may_contain_downstream_type(decls, env, assumptions, parameter) => ())
        )

        // ForAll predicates: open existentially and check
        (
            (scope(enter_existentially(env, binder) => (env, ty)) with()
                (may_contain_downstream_type(decls, env, assumptions, ty) => ()))
            --- ("forall")
            (may_contain_downstream_type(decls, env, assumptions,
                Ty::PredicateTy(PredicateTy::ForAll(binder))) => ())
        )

        (
            (scope(enter_universally(env, binder) => (env, ty)) with()
                (may_contain_downstream_type(decls, env, assumptions, ty) => ()))
            --- ("unsafe binder body")
            (may_contain_downstream_type(decls, env, assumptions, PredicateTy::UnsafeBinder(binder)) => ())
        )
    }
}

judgment_fn! {
    fn normalizes_to_not_downstream(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        parameter: Parameter,
    ) => Constraints {
        debug(parameter, assumptions, env)

        (
            (prove_normalize(decls, env, assumptions, parameter) => Constrained(parameter, c1))
            (let assumptions = c1.substitution().apply(assumptions))
            (is_not_downstream(decls, env, assumptions, parameter) => c2)
            --- ("ambiguous")
            (normalizes_to_not_downstream(decls, env, assumptions, parameter) => c1.seq(c2))
        )
    }
}

judgment_fn! {
    pub fn is_local_trait_ref(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        goal: TraitRef,
    ) => Constraints {
        debug(goal, assumptions, env)
        assert(env.bias() == Bias::Soundness)
        (
            (if decls.is_local_trait_id(&goal.trait_id))
            --- ("local trait")
            (is_local_trait_ref(decls, env, _assumptions, goal) => Constraints::none(env))
        )

        (
            // There is a local parameter at position i...
            (i in 0 .. goal.parameters.len())
            (is_local_parameter(decls, env, assumptions, &goal.parameters[*i]) => c1)

            // ...and in positions 0..i, there are no downstream parameters.
            (let assumptions = c1.substitution().apply(assumptions))
            (let goal = c1.substitution().apply(goal))
            (for_all(decls, env, assumptions, &goal.parameters[..*i], &is_not_downstream) => c2)
            --- ("local parameter")
            (is_local_trait_ref(decls, env, assumptions, goal) => c1.seq(c2))
        )
    }
}

judgment_fn! {
    /// `is_not_downstream(..., P)` means that `P` cannot be instantiated with a type from
    /// a downstream crate (i.e., a crate that has us as a dependency).
    ///
    /// NB. Since RFC 2451, the judgment applies to the outermost type only. In other words,
    /// the judgment holds for (e.g.) `Vec<T>`, which could be instantiated
    /// with something like `Vec<DownstreamType>`, but that is not considered downstream
    /// as the outermost type (`Vec`) is upstream.
    fn is_not_downstream(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        parameter: Parameter,
    ) => Constraints {
        debug(parameter, assumptions, env)
        assert(env.bias() == Bias::Soundness)

        (
            // Lifetimes are not relevant.
            --- ("lifetime")
            (is_not_downstream(_decls, env, _assumptions, _l: Lt) => Constraints::none(env))
        )

        (
            // Since https://rust-lang.github.io/rfcs/2451-re-rebalancing-coherence.html,
            // any rigid type is adequate.
            (if !is_fundamental(decls, name))
            --- ("rigid")
            (is_not_downstream(decls, env, _assumptions, RigidTy { name, parameters: _ }) => Constraints::none(env))
        )

        (
            // Fundamental types do not cover their parameters
            (if is_fundamental(decls, name))
            (for_all(decls, env, assumptions, parameters, &is_not_downstream) => c)
            --- ("fundamental type")
            (is_not_downstream(decls, env, assumptions, RigidTy { name, parameters }) => c)
        )

        (
            (prove_normalize(decls, env, assumptions, parameter) => Constrained(p, c1))
            (let assumptions = c1.substitution().apply(assumptions))
            (is_not_downstream(decls, c1.env(), assumptions, p) => c2)
            --- ("via normalize")
            (is_not_downstream(decls, env, assumptions, parameter) => c1.seq(c2))
        )

        (
            // existential variables *could* be inferred to downstream types; depends on the substitution
            // we ultimately have.
            --- ("type variable")
            (is_not_downstream(_decls, env, _assumptions, Ty::Variable(Variable::ExistentialVar(_)))
                => Constraints::none(env).ambiguous())
        )

        (
            --- ("unsafe binder covers its body")
            (is_not_downstream(_decls, env, _assumptions, PredicateTy::UnsafeBinder(_)) => Constraints::none(env))
        )
    }
}

judgment_fn! {
    fn is_local_parameter(
        _decls: Program,
        env: Env,
        assumptions: Predicates,
        goal: Parameter,
    ) => Constraints {
        debug(goal, assumptions, env)
        assert(env.bias() == Bias::Soundness)

        // If we can normalize `goal` to something else, check if that normalized form is local.
        (
            (prove_normalize(decls, env, assumptions, goal) => Constrained(p, c1))
            (let assumptions = c1.substitution().apply(assumptions))
            (is_local_parameter(decls, c1.env(), assumptions, p) => c2)
            --- ("local parameter")
            (is_local_parameter(decls, env, assumptions, goal) => c1.seq(c2))
        )

        // Fundamental types are local if all their arguments are local.
        (
            (if is_fundamental(decls, name))
            (let type_params: Vec<Parameter> = parameters.iter().filter(|p| !matches!(p, Parameter::Lt(_))).cloned().collect())
            (for_all(decls, env, assumptions, type_params, &is_local_parameter) => c)
            --- ("fundamental rigid type")
            (is_local_parameter(decls, env, assumptions, RigidTy { name, parameters }) => c)
        )

        // ADTs are local if they were declared in this crate.
        (
            (if decls.is_local_adt_id(a))
            --- ("local rigid type")
            (is_local_parameter(decls, env, _assumptions, RigidTy { name: RigidName::AdtId(a), parameters: _ }) => Constraints::none(env))
        )

        // existential variables might or might not be local, depending on how they are instantiated.
        (
            --- ("existential variable")
            (is_local_parameter(_decls, env, _assumptions, Ty::Variable(Variable::ExistentialVar(_))) => Constraints::none(env).ambiguous())
        )
    }
}

fn is_fundamental(_decls: &Program, name: &RigidName) -> bool {
    // From https://rust-lang.github.io/rfcs/2451-re-rebalancing-coherence.html:
    //
    // Fundamental Type: A type for which you cannot add a blanket impl backwards
    // compatibly. This includes `&`, `&mut`, and `Box`. Any time a type `T` is
    // considered local, `&T`, `&mut T`, and `Box<T>` are also considered local.
    // Fundamental types cannot cover other types. Any time the term "covered type" is
    // used, `&T`, `&mut T`, and `Box<T>` are not considered covered.

    match name {
        RigidName::AdtId(_) => false, // FIXME(#222)

        RigidName::ScalarId(_) => false,
        RigidName::Ref(_) => true,
        RigidName::Raw(_)
        | RigidName::Tuple(_)
        | RigidName::FnPtr(_)
        | RigidName::FnDef(_)
        | RigidName::Never
        | RigidName::ManuallyDrop => false,
    }
}
