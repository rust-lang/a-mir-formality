use std::sync::atomic::{AtomicUsize, Ordering};

use proc_macro2::Span;
use quote::quote_spanned;
use syn::{Expr, Ident, Token, Type};

use crate::judgment::{
    ast::{Ast, Collect, Comprehesion, ForAll, Premise, PremiseKind, Scope},
    internal_ident,
};

static COUNTER: AtomicUsize = AtomicUsize::new(0);

pub fn lower(mut judgment: Ast) -> syn::Result<Ast> {
    let judgment_name = judgment.name().clone();
    judgment.body.rules = judgment
        .body
        .rules
        .into_iter()
        .map(|mut rule| {
            rule.premises = rule
                .premises
                .into_iter()
                .fold(Vec::new(), lower_premise)
                .into();

            rule.premises.push_back(Premise {
                kind: PremiseKind::Collect(Collect::Judgment {
                    judgment_name: judgment_name.clone(),
                    result_value: rule.conclusion.result.clone(),
                }),
                span: Span::mixed_site(),
                commit_point: None,
            });
            rule
        })
        .collect();

    Ok(judgment)
}

fn lower_premise(mut acc: Vec<Premise>, premise: Premise) -> Vec<Premise> {
    match premise.kind {
        PremiseKind::Comprehension(comprehesion) => {
            acc.append(&mut lower_comprehension(comprehesion, premise.span));
        }
        PremiseKind::ForAll(for_all) => {
            acc.push(lower_for_all(for_all, premise.span, premise.commit_point));
        }
        PremiseKind::Scope(scope) => {
            acc.push(lower_scope(scope, premise.span, premise.commit_point));
        }
        _ => acc.push(premise),
    }
    acc
}

/// Collection comprehensions desugar into ordinary `for_all` premises.
/// So a comprehension like this:
/// ```ignore
/// (let b = for_all item in collection) => (...premises...)
/// ```
///
/// is turned into multiple premises like in the following:
/// ```ignore
/// (let collected: Vec<_> = Vec::new())
/// (for_all(item in collection) with(collected)
///     ...original premises...
///     (let collected = /* clone collected, append Upcast::upcast(&value) */))
/// (let result: Target = collected.iter().cloned().collect())
/// ```
fn lower_comprehension(comprehension: Comprehesion, span: Span) -> Vec<Premise> {
    let counter = COUNTER.fetch_add(1, Ordering::SeqCst);
    let def_collected = comprehension_def_collect(counter, span);

    let identifier = comprehension
        .binding
        .identifier()
        .expect("should alway be a valid identifier");
    let ty = comprehension.binding.ty_or_infer();

    let conclusion = comprehension_conclusion(&identifier, &ty, counter, span);

    let value = &comprehension.body.result;
    let collect = comprehension_collect(value, counter, span);
    let for_all = lower_for_all(
        comprehension_into_for_all(comprehension, counter, collect),
        span,
        None,
    );

    COUNTER.fetch_sub(1, Ordering::SeqCst);

    vec![def_collected, for_all, conclusion]
}

fn comprehension_def_collect(counter: usize, span: Span) -> Premise {
    let collected = internal_ident(&format!("collected_{counter}"));
    let collected = syn::parse2(quote_spanned! (span=> let #collected: Vec<_> = Vec::new()))
        .expect("is always valid");

    Premise {
        kind: PremiseKind::Let(collected),
        span,
        commit_point: None,
    }
}

fn comprehension_collect(value: &Expr, counter: usize, span: Span) -> Premise {
    let collected = internal_ident(&format!("collected_{counter}"));
    let next = internal_ident("next");

    let collect = syn::parse2(quote_spanned! {span=>
        let #collected = {
            let mut #next = #collected.clone();
            #next.push(::formality_core::Upcast::upcast(&#value));
            #next
        }
    })
    .expect("is always valid");

    Premise {
        kind: PremiseKind::Let(collect),
        span,
        commit_point: None,
    }
}

fn comprehension_conclusion(identifier: &Ident, ty: &Type, counter: usize, span: Span) -> Premise {
    let collected = internal_ident(&format!("collected_{counter}"));
    let result = internal_ident("result");

    let conclusion = syn::parse2(quote_spanned! {span=>
    let #identifier = {
        let #result: #ty = #collected.iter().cloned().collect();
        #result
    }})
    .expect("is always valid");

    Premise {
        kind: PremiseKind::Let(conclusion),
        span,
        commit_point: None,
    }
}

fn comprehension_into_for_all(
    mut comprehension: Comprehesion,
    counter: usize,
    collect: Premise,
) -> ForAll {
    let collected = internal_ident(&format!("collected_{counter}"));
    comprehension.body.premises.push_back(collect);

    ForAll {
        identifier: comprehension.loop_var,
        collection: comprehension.collection,
        state: vec![collected],
        body: comprehension.body.premises,
    }
}

fn lower_for_all(mut for_all: ForAll, span: Span, commit_point: Option<Token![!]>) -> Premise {
    let next = internal_ident("next_carried_and_proof");
    let item_proof_trees = internal_ident("item_proof_trees");
    let with_var = for_all.state.clone();

    for_all.body.push_back(Premise {
        kind: PremiseKind::Collect(Collect::Loop {
            next,
            with_var,
            item_proof_trees,
        }),
        span,
        commit_point: None,
    });
    for_all.body = for_all
        .body
        .into_iter()
        .fold(Vec::new(), lower_premise)
        .into();

    Premise {
        kind: PremiseKind::ForAll(for_all),
        span,
        commit_point,
    }
}

fn lower_scope(mut scope: Scope, span: Span, commit_point: Option<Token![!]>) -> Premise {
    let counter = COUNTER.fetch_add(1, Ordering::SeqCst);

    let with_var = scope.state.clone();
    let scope_proofs = internal_ident(&format!("scope_proofs_{counter}"));
    let inner_proof_trees = internal_ident(&format!("inner_proof_trees_{counter}"));

    scope.body.push_back(Premise {
        kind: PremiseKind::Collect(Collect::Scope {
            scope_proofs,
            with_var,
            inner_proof_trees,
        }),
        span,
        commit_point: None,
    });
    scope.body = scope
        .body
        .into_iter()
        .fold(Vec::new(), lower_premise)
        .into();

    COUNTER.fetch_sub(1, Ordering::SeqCst);

    Premise {
        kind: PremiseKind::Scope(scope),
        span,
        commit_point,
    }
}
