#![cfg(test)]

use std::cell::LazyCell;
use std::collections::VecDeque;

use crate::judgment::codegen::PremiseContext;
use crate::judgment::{ast, codegen};

use crate::judgment::lower::lower;
use crate::judgment::parse::parse;

use expect_test::expect;
use quote::quote;
use syn::parse::Parser;
use syn::{Ident, LitStr};

use proc_macro2::{Span, TokenStream};

const STATE: LazyCell<PremiseContext> = LazyCell::new(|| {
    let proof_trees = Box::leak(Box::new(Ident::new(
        "child_proof_trees",
        Span::mixed_site(),
    )));

    let rule_name = Box::leak(Box::new(LitStr::new("test", Span::call_site())));

    PremiseContext {
        rule_name,
        span: Span::mixed_site(),
        proof_trees,
        commit_point: TokenStream::new(),
        remaining_premises: VecDeque::new(),
    }
});

fn render_block(tokens: TokenStream) -> String {
    let file: syn::File = syn::parse2(quote! {
        fn __dummy() {
            #tokens
        }
    })
    .expect("generated code should be valid block statements");

    prettyplease::unparse(&file)
}

fn render_function(tokens: TokenStream) -> String {
    let file: syn::File = syn::parse2(quote! {
        #tokens
    })
    .expect("generated code should be valid block statements");

    prettyplease::unparse(&file)
}

#[test]
fn codegen_let() {
    let pattern = syn::Pat::parse_multi_with_leading_vert
        .parse2(quote! {FnBoundData { input_args, output_ty, where_clauses, body }})
        .unwrap();
    let expression = syn::parse2(quote! {bound_data}).unwrap();
    let let_ = ast::Let {
        binding: ast::Binding::Pattern { pattern },
        expression,
    };

    let s = render_block(codegen::emit_let(let_, STATE.clone()));
    expect![[r#"
        fn __dummy() {
            match ::formality_core::judgment::try_catch(|| Ok(bound_data)) {
                Ok(p) => {
                    let proof_tree = ::formality_core::judgment::ProofTree::leaf(
                        format!(
                            "{} = {:?}", stringify!(FnBoundData { input_args, output_ty,
                            where_clauses, body }), p
                        ),
                    );
                    let FnBoundData { input_args, output_ty, where_clauses, body } = &p;
                    child_proof_trees.push(proof_tree);
                }
                Err(e) => {
                    let cause = e;
                    let file = file!();
                    let line = line!();
                    let column = column!();
                    if __matched {
                        tracing::debug!(
                            "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                            "test", cause = cause, file = file, line = line, column = column,
                        );
                        failed_rules
                            .insert(::formality_core::judgment::FailedRule {
                                rule_name: Some("test".to_string()),
                                file: file.to_string(),
                                line: line,
                                column: column,
                                cause: cause,
                            });
                    } else {
                        tracing::trace!(
                            "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                            "test", cause = cause, file = file, line = line, column = column,
                        );
                    };
                }
            };
        }
    "#]]
    .assert_eq(&s);
}

#[test]
fn codegen_if_let() {
    let pattern = syn::Pat::parse_multi_with_leading_vert
        .parse2(quote! {Some(places_live_on_continue)})
        .unwrap();
    let expression = syn::parse2(quote! {state.live_after_continue(label)}).unwrap();
    let if_let = ast::IfLet {
        pattern,
        expression,
    };

    let s = render_block(codegen::emit_if_let(if_let, STATE.clone()));
    expect![[r#"
        fn __dummy() {
            match ::formality_core::judgment::try_catch(|| Ok(
                state.live_after_continue(label),
            )) {
                Ok(value) => {
                    if let Some(places_live_on_continue) = &value {} else {
                        let cause = ::formality_core::judgment::RuleFailureCause::IfLetDidNotMatch {
                            pattern: stringify!(Some(places_live_on_continue)).to_string(),
                            value: format!("{:?}", value),
                        };
                        let file = file!();
                        let line = line!();
                        let column = column!();
                        if __matched {
                            tracing::debug!(
                                "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                                "test", cause = cause, file = file, line = line, column = column,
                            );
                            failed_rules
                                .insert(::formality_core::judgment::FailedRule {
                                    rule_name: Some("test".to_string()),
                                    file: file.to_string(),
                                    line: line,
                                    column: column,
                                    cause: cause,
                                });
                        } else {
                            tracing::trace!(
                                "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                                "test", cause = cause, file = file, line = line, column = column,
                            );
                        };
                    }
                }
                Err(e) => {
                    let cause = e;
                    let file = file!();
                    let line = line!();
                    let column = column!();
                    if __matched {
                        tracing::debug!(
                            "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                            "test", cause = cause, file = file, line = line, column = column,
                        );
                        failed_rules
                            .insert(::formality_core::judgment::FailedRule {
                                rule_name: Some("test".to_string()),
                                file: file.to_string(),
                                line: line,
                                column: column,
                                cause: cause,
                            });
                    } else {
                        tracing::trace!(
                            "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                            "test", cause = cause, file = file, line = line, column = column,
                        );
                    };
                }
            }
        }
    "#]]
    .assert_eq(&s);
}

#[test]
fn codegen_if() {
    let expression = syn::parse2(quote! {state.scope_has_label(label)}).unwrap();
    let if_ = ast::If { expression };

    let s = render_block(codegen::emit_if(if_, STATE.clone()));
    expect![[r#"
        fn __dummy() {
            let arg0 = state;
            let arg1 = label;
            let if_then = ::formality_core::judgment::IfThen::new(
                stringify!(state.scope_has_label(label)),
                vec![
                    (stringify!(state), ::formality_core::judgment::DebugString::new(arg0),),
                    (stringify!(label), ::formality_core::judgment::DebugString::new(arg1),),
                ],
            );
            #[allow(unused_braces)]
            if { arg0.scope_has_label(arg1) } {
                child_proof_trees
                    .push(::formality_core::judgment::ProofTree::leaf(format!("{:?}", if_then)));
            } else {
                let cause = ::formality_core::judgment::RuleFailureCause::IfFalse(if_then);
                let file = file!();
                let line = line!();
                let column = column!();
                if __matched {
                    tracing::debug!(
                        "rule {rn} failed because {cause} ({file}:{line}:{column})", rn = "test",
                        cause = cause, file = file, line = line, column = column,
                    );
                    failed_rules
                        .insert(::formality_core::judgment::FailedRule {
                            rule_name: Some("test".to_string()),
                            file: file.to_string(),
                            line: line,
                            column: column,
                            cause: cause,
                        });
                } else {
                    tracing::trace!(
                        "rule {rn} failed because {cause} ({file}:{line}:{column})", rn = "test",
                        cause = cause, file = file, line = line, column = column,
                    );
                };
            };
        }
    "#]]
    .assert_eq(&s);
}

#[test]
fn codegen_for_all() {
    let identifier = syn::parse2(quote! {variant}).unwrap();
    let collection = syn::parse2(quote! {variants}).unwrap();
    let state = vec![];
    let body = std::collections::VecDeque::from([ast::Premise {
        kind: ast::PremiseKind::If(ast::If {
            expression: syn::parse2(quote! { dummy_expression }).unwrap(),
        }),
        span: Span::mixed_site(),
        commit_point: None,
    }]);

    let for_all = ast::ForAll {
        identifier,
        collection,
        state,
        body,
    };

    let s = render_block(codegen::emit_for_all(for_all, STATE.clone()));
    expect![[r#"
        fn __dummy() {
            {
                let collection = variants;
                let (file, line, column) = (file!(), line!(), column!());
                let mut alternatives = ::formality_core::Map::new();
                ::formality_core::judgment::insert_smallest_proof(
                    &mut alternatives,
                    (),
                    ::formality_core::judgment::ProofTree::new("for_all", None, vec![]),
                );
                for variant in collection {
                    let mut next_alternatives = ::formality_core::Map::new();
                    for (loop_carried, for_all_proof_trees) in alternatives {
                        let variant = Clone::clone(&variant);
                        #[allow(unused)]
                        let () = &loop_carried;
                        let attributes = vec![("item".to_string(), format!("{:?}", variant))];
                        let mut item_proof_trees = vec![];
                        let mut next_carried_and_proof = vec![];
                        let if_then = ::formality_core::judgment::IfThen::new(
                            stringify!(dummy_expression),
                            vec![],
                        );
                        #[allow(unused_braces)]
                        if { dummy_expression } {
                            item_proof_trees
                                .push(
                                    ::formality_core::judgment::ProofTree::leaf(
                                        format!("{:?}", if_then),
                                    ),
                                );
                        } else {
                            let cause = ::formality_core::judgment::RuleFailureCause::IfFalse(
                                if_then,
                            );
                            let file = file!();
                            let line = line!();
                            let column = column!();
                            if __matched {
                                tracing::debug!(
                                    "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                    rn = "test", cause = cause, file = file, line = line, column
                                    = column,
                                );
                                failed_rules
                                    .insert(::formality_core::judgment::FailedRule {
                                        rule_name: Some("test".to_string()),
                                        file: file.to_string(),
                                        line: line,
                                        column: column,
                                        cause: cause,
                                    });
                            } else {
                                tracing::trace!(
                                    "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                    rn = "test", cause = cause, file = file, line = line, column
                                    = column,
                                );
                            };
                        };
                        for (next_carried, next_proof) in next_carried_and_proof {
                            let mut proofs = for_all_proof_trees.children.clone();
                            proofs
                                .push(
                                    ::formality_core::judgment::ProofTree::with_all(
                                        "for_all",
                                        attributes.clone(),
                                        None,
                                        &file[..],
                                        line,
                                        column,
                                        next_proof,
                                    ),
                                );
                            ::formality_core::judgment::insert_smallest_proof(
                                &mut next_alternatives,
                                next_carried,
                                ::formality_core::judgment::ProofTree::new(
                                    "for_all",
                                    None,
                                    proofs,
                                ),
                            );
                        }
                    }
                    alternatives = next_alternatives;
                    if alternatives.is_empty() {
                        break;
                    }
                }
                for (loop_carried, for_all_proof_trees) in alternatives {
                    #[allow(unused)]
                    let () = &loop_carried;
                    let len = child_proof_trees.len();
                    child_proof_trees.push(for_all_proof_trees);
                    child_proof_trees.truncate(len);
                }
            };
        }
    "#]]
    .assert_eq(&s);
}

#[test]
fn codegen_fail() {
    let expressions = vec![syn::parse2(quote! {true == false}).unwrap()];
    let message = syn::parse2(quote! { "an error {}" }).unwrap();
    let fail = ast::Fail {
        message,
        expressions,
    };

    let s = render_block(codegen::emit_fail(fail, STATE.clone()));
    expect![[r#"
        fn __dummy() {
            {
                #[allow(unused_variables)]
                let _ = &child_proof_trees;
                let message = format!("an error {}", true == false);
                #[allow(unused_assignments)]
                {
                    __matched = true;
                }
                let cause = ::formality_core::judgment::RuleFailureCause::ExplicitFailure {
                    message: message,
                };
                let file = file!();
                let line = line!();
                let column = column!();
                if __matched {
                    tracing::debug!(
                        "rule {rn} failed because {cause} ({file}:{line}:{column})", rn = "test",
                        cause = cause, file = file, line = line, column = column,
                    );
                    failed_rules
                        .insert(::formality_core::judgment::FailedRule {
                            rule_name: Some("test".to_string()),
                            file: file.to_string(),
                            line: line,
                            column: column,
                            cause: cause,
                        });
                } else {
                    tracing::trace!(
                        "rule {rn} failed because {cause} ({file}:{line}:{column})", rn = "test",
                        cause = cause, file = file, line = line, column = column,
                    );
                };
            }
        }
    "#]]
    .assert_eq(&s);
}

#[test]
fn codegen_implication_unit() {
    let hypothesis = syn::parse2(quote! {check_adt_variant_names_unique(adt)}).unwrap();
    let conclusion = syn::Pat::parse_multi_with_leading_vert
        .parse2(quote! { () })
        .unwrap();

    let implication = ast::Implication {
        hypothesis,
        conclusion,
    };

    let s = render_block(codegen::emit_implication(implication, STATE.clone()));
    expect![[r#"
        fn __dummy() {
            match ::formality_core::judgment::CheckProven::check_proven(
                check_adt_variant_names_unique(adt),
            ) {
                Ok(proof_tree) => {
                    child_proof_trees.push(proof_tree);
                }
                Err(e) => {
                    let cause = e;
                    let file = file!();
                    let line = line!();
                    let column = column!();
                    if __matched {
                        tracing::debug!(
                            "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                            "test", cause = cause, file = file, line = line, column = column,
                        );
                        failed_rules
                            .insert(::formality_core::judgment::FailedRule {
                                rule_name: Some("test".to_string()),
                                file: file.to_string(),
                                line: line,
                                column: column,
                                cause: cause,
                            });
                    } else {
                        tracing::trace!(
                            "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                            "test", cause = cause, file = file, line = line, column = column,
                        );
                    };
                }
            }
        }
    "#]]
    .assert_eq(&s);
}

#[test]
fn codegen_implication_general() {
    let hypothesis = syn::parse2(quote! {check_adt_variant_names_unique(adt)}).unwrap();
    let conclusion = syn::Pat::parse_multi_with_leading_vert
        .parse2(quote! { MyStruct { adt, flow } })
        .unwrap();

    let implication = ast::Implication {
        hypothesis,
        conclusion,
    };

    let s = render_block(codegen::emit_implication(implication, STATE.clone()));
    expect![[r#"
        fn __dummy() {
            if let Err(e) = ::formality_core::judgment::EachProof::each_proof(
                check_adt_variant_names_unique(adt),
                |(value, proof_tree)| {
                    #[allow(irrefutable_let_patterns)]
                    if let MyStruct { adt, flow } = &value {
                        let len = child_proof_trees.len();
                        child_proof_trees.push(proof_tree);
                        assert!(child_proof_trees.len() > len);
                        child_proof_trees.truncate(len);
                    } else {
                        let cause = ::formality_core::judgment::RuleFailureCause::IfLetDidNotMatch {
                            pattern: stringify!(MyStruct { adt, flow }).to_string(),
                            value: format!("{:?}", value),
                        };
                        let file = file!();
                        let line = line!();
                        let column = column!();
                        if __matched {
                            tracing::debug!(
                                "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                                "test", cause = cause, file = file, line = line, column = column,
                            );
                            failed_rules
                                .insert(::formality_core::judgment::FailedRule {
                                    rule_name: Some("test".to_string()),
                                    file: file.to_string(),
                                    line: line,
                                    column: column,
                                    cause: cause,
                                });
                        } else {
                            tracing::trace!(
                                "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                                "test", cause = cause, file = file, line = line, column = column,
                            );
                        };
                    }
                },
            ) {
                let cause = e;
                let file = file!();
                let line = line!();
                let column = column!();
                if __matched {
                    tracing::debug!(
                        "rule {rn} failed because {cause} ({file}:{line}:{column})", rn = "test",
                        cause = cause, file = file, line = line, column = column,
                    );
                    failed_rules
                        .insert(::formality_core::judgment::FailedRule {
                            rule_name: Some("test".to_string()),
                            file: file.to_string(),
                            line: line,
                            column: column,
                            cause: cause,
                        });
                } else {
                    tracing::trace!(
                        "rule {rn} failed because {cause} ({file}:{line}:{column})", rn = "test",
                        cause = cause, file = file, line = line, column = column,
                    );
                };
            }
        }
    "#]]
    .assert_eq(&s);
}

#[test]
fn codegen_in() {
    let expression = syn::parse2(
        quote! {a.where_clauses.iter().chain(&b.where_clauses).flat_map(|wc| wc.invert())},
    )
    .unwrap();
    let pattern = syn::Pat::parse_multi_with_leading_vert
        .parse2(quote! { wc })
        .unwrap();

    let in_ = ast::In {
        expression,
        pattern,
    };

    let s = render_block(codegen::emit_in(in_, STATE.clone()));
    expect![[r#"
        fn __dummy() {
            if let Err(e) = ::formality_core::judgment::member_of(
                a.where_clauses.iter().chain(&b.where_clauses).flat_map(|wc| wc.invert()),
                || {
                    stringify!(
                        a.where_clauses.iter().chain(& b.where_clauses).flat_map(| wc | wc
                        .invert())
                    )
                        .to_string()
                },
                |(value, proof_tree)| {
                    let wc = &value;
                    let len = child_proof_trees.len();
                    child_proof_trees.push(proof_tree);
                    assert!(child_proof_trees.len() > len);
                    child_proof_trees.truncate(len);
                },
            ) {
                let cause = e;
                let file = file!();
                let line = line!();
                let column = column!();
                if __matched {
                    tracing::debug!(
                        "rule {rn} failed because {cause} ({file}:{line}:{column})", rn = "test",
                        cause = cause, file = file, line = line, column = column,
                    );
                    failed_rules
                        .insert(::formality_core::judgment::FailedRule {
                            rule_name: Some("test".to_string()),
                            file: file.to_string(),
                            line: line,
                            column: column,
                            cause: cause,
                        });
                } else {
                    tracing::trace!(
                        "rule {rn} failed because {cause} ({file}:{line}:{column})", rn = "test",
                        cause = cause, file = file, line = line, column = column,
                    );
                };
            }
        }
    "#]]
    .assert_eq(&s);
}

#[test]
fn codegen_scope() {
    let expression =
        syn::parse2(quote! { enter_universally(env, &binder.explicit_binder) }).unwrap();
    let pattern = syn::Pat::parse_multi_with_leading_vert
        .parse2(quote! { (env, TraitBoundData { where_clauses, trait_items }) })
        .unwrap();

    let state = vec![];
    let body = std::collections::VecDeque::from([
        ast::Premise {
            kind: ast::PremiseKind::If(ast::If {
                expression: syn::parse2(quote! { dummy_expression }).unwrap(),
            }),
            span: Span::mixed_site(),
            commit_point: None,
        },
        ast::Premise {
            kind: ast::PremiseKind::Collect(ast::Collect::Scope {
                scope_proofs: crate::judgment::internal_ident("scope_proofs"),
                with_var: vec![],
                inner_proof_trees: crate::judgment::internal_ident("inner_proof_trees"),
            }),
            span: Span::mixed_site(),
            commit_point: None,
        },
    ]);

    let scope = ast::Scope {
        expression,
        inside: pattern,
        state,
        body,
    };

    let s = render_block(codegen::emit_scope(scope, STATE.clone()));
    expect![[r#"
        fn __dummy() {
            match ::formality_core::judgment::try_catch(|| Ok(
                enter_universally(env, &binder.explicit_binder),
            )) {
                Err(e) => {
                    let cause = e;
                    let file = file!();
                    let line = line!();
                    let column = column!();
                    if __matched {
                        tracing::debug!(
                            "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                            "test", cause = cause, file = file, line = line, column = column,
                        );
                        failed_rules
                            .insert(::formality_core::judgment::FailedRule {
                                rule_name: Some("test".to_string()),
                                file: file.to_string(),
                                line: line,
                                column: column,
                                cause: cause,
                            });
                    } else {
                        tracing::trace!(
                            "rule {rn} failed because {cause} ({file}:{line}:{column})", rn =
                            "test", cause = cause, file = file, line = line, column = column,
                        );
                    };
                }
                Ok((scope, inside)) => {
                    let mut scope_proofs = vec![];
                    {
                        #[allow(unused_variables)]
                        let (env, TraitBoundData { where_clauses, trait_items }) = &inside;
                        #[allow(unused_mut)]
                        let mut inner_proof_trees: Vec<::formality_core::judgment::ProofTree> = Vec::new();
                        let if_then = ::formality_core::judgment::IfThen::new(
                            stringify!(dummy_expression),
                            vec![],
                        );
                        #[allow(unused_braces)]
                        if { dummy_expression } {
                            inner_proof_trees
                                .push(
                                    ::formality_core::judgment::ProofTree::leaf(
                                        format!("{:?}", if_then),
                                    ),
                                );
                            scope_proofs.push(((), inner_proof_trees.clone()));
                        } else {
                            let cause = ::formality_core::judgment::RuleFailureCause::IfFalse(
                                if_then,
                            );
                            let file = file!();
                            let line = line!();
                            let column = column!();
                            if __matched {
                                tracing::debug!(
                                    "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                    rn = "test", cause = cause, file = file, line = line, column
                                    = column,
                                );
                                failed_rules
                                    .insert(::formality_core::judgment::FailedRule {
                                        rule_name: Some("test".to_string()),
                                        file: file.to_string(),
                                        line: line,
                                        column: column,
                                        cause: cause,
                                    });
                            } else {
                                tracing::trace!(
                                    "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                    rn = "test", cause = cause, file = file, line = line, column
                                    = column,
                                );
                            };
                        };
                    }
                    for (values, inner_proof_trees) in scope_proofs {
                        if let Err(e) = ::formality_core::judgment::EachProof::each_proof(
                            ::formality_core::judgment::Scope::leave(&scope, values),
                            |(values, leave_proof_tree)| {
                                #[allow(unused_variables)]
                                let () = &values;
                                let len = child_proof_trees.len();
                                let mut scope_proof_trees = inner_proof_trees.clone();
                                scope_proof_trees.push(leave_proof_tree);
                                child_proof_trees
                                    .push(
                                        ::formality_core::judgment::ProofTree::new(
                                            "scope",
                                            None,
                                            scope_proof_trees,
                                        ),
                                    );
                                assert!(child_proof_trees.len() > len);
                                child_proof_trees.truncate(len);
                            },
                        ) {
                            let cause = e;
                            let file = file!();
                            let line = line!();
                            let column = column!();
                            if __matched {
                                tracing::debug!(
                                    "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                    rn = "test", cause = cause, file = file, line = line, column
                                    = column,
                                );
                                failed_rules
                                    .insert(::formality_core::judgment::FailedRule {
                                        rule_name: Some("test".to_string()),
                                        file: file.to_string(),
                                        line: line,
                                        column: column,
                                        cause: cause,
                                    });
                            } else {
                                tracing::trace!(
                                    "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                    rn = "test", cause = cause, file = file, line = line, column
                                    = column,
                                );
                            };
                        }
                    }
                }
            };
        }
    "#]].assert_eq(&s);
}

#[test]
fn codegen_commit_point() {
    let ast = lower(
        parse(quote! {
            fn check_place_move(place: Place) => () {
                debug(place)

                (
                    (if let Place::Local(_) = place)!
                    --------------------------------------- ("local-ok")
                    (check_place_move(place) => ())
                )

                (
                    (if let Place::Deref(_) = place)!
                    (fail "cannot move out of `{:?}`, as it is behind a reference", place)
                    --------------------------------------- ("deref-fail")
                    (check_place_move(place) => ())
                )
            }
        })
        .unwrap(),
    )
    .unwrap();

    let s = render_function(codegen::emit(ast));
    expect![[r##"
        #[allow(clippy::blocks_in_conditions)]
        #[allow(clippy::needless_borrows_for_generic_args)]
        #[allow(clippy::needless_question_mark)]
        #[allow(clippy::suspicious_else_formatting)]
        #[allow(unused_variables)]
        fn check_place_move(
            place: impl ::formality_core::Upcast<Place>,
        ) -> ::formality_core::ProvenSet<()> {
            #[derive(Ord, PartialOrd, Eq, PartialEq, Hash, Clone)]
            struct __JudgmentStruct(Place);
            ::formality_core::cast_impl!(__JudgmentStruct);
            impl std::fmt::Debug for __JudgmentStruct {
                fn fmt(&self, fmt: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                    let mut f = fmt.debug_struct(stringify!(check_place_move));
                    let __JudgmentStruct(place) = self;
                    f.field(stringify!(place), place);
                    f.finish()
                }
            }
            let place: Place = ::formality_core::Upcast::upcast(place);
            {
                #[allow(unused_variables)]
                let place = &place;
            }
            let mut failed_rules = ::formality_core::set![];
            let input = __JudgmentStruct(place);
            let output = ::formality_core::judgment::execute_judgment::<
                __JudgmentStruct,
                (),
            >(
                |input| {
                    let __JudgmentStruct(place) = input;
                    tracing::debug_span!(stringify!(check_place_move), ? place)
                },
                {
                    thread_local! {
                        static R : ::formality_core::judgment::JudgmentCache < __JudgmentStruct,
                        () > = Default::default()
                    }
                    &R
                },
                input.clone(),
                |input: __JudgmentStruct| {
                    let mut output: ::formality_core::Map<
                        (),
                        ::formality_core::judgment::ProofTree,
                    > = ::formality_core::Map::new();
                    failed_rules.clear();
                    #[allow(unused)]
                    let input_string = format!("{:?}", input);
                    {
                        if let Some(__JudgmentStruct(place)) = Some(&input) {
                            let __judgment_name = stringify!(check_place_move);
                            let __attributes: Vec<(String, String)> = vec![
                                (stringify!(place) .to_string(), format!("{:?}", place))
                            ];
                            let mut __matched = false;
                            {
                                let place = place;
                                tracing::trace_span!(
                                    "matched rule", rule = "local-ok", judgment =
                                    stringify!(check_place_move)
                                )
                                    .in_scope(|| {
                                        tracing::debug!("matched rule {:?}", "local-ok");
                                        #[allow(unused_mut)]
                                        let mut child_proof_trees: Vec<
                                            ::formality_core::judgment::ProofTree,
                                        > = Vec::new();
                                        match ::formality_core::judgment::try_catch(|| Ok(place)) {
                                            Ok(value) => {
                                                if let Place::Local(_) = &value {
                                                    __matched = true;
                                                    {
                                                        let result = ::formality_core::Upcast::upcast(());
                                                        let mut attributes = __attributes.clone();
                                                        attributes
                                                            .push(("result".to_string(), format!("{:?}", result)));
                                                        let (file, line, column) = (file!(), line!(), column!());
                                                        let proof_tree = ::formality_core::judgment::ProofTree::with_all(
                                                            __judgment_name,
                                                            attributes,
                                                            Some("local-ok"),
                                                            file,
                                                            line,
                                                            column,
                                                            child_proof_trees.clone(),
                                                        );
                                                        tracing::debug!(
                                                            "produced {:?} from rule {:?} in judgment {:?}", result,
                                                            "local-ok", stringify!(check_place_move)
                                                        );
                                                        ::formality_core::judgment::insert_smallest_proof(
                                                            &mut output,
                                                            result,
                                                            proof_tree,
                                                        );
                                                    };
                                                } else {
                                                    let cause = ::formality_core::judgment::RuleFailureCause::IfLetDidNotMatch {
                                                        pattern: stringify!(Place::Local(_)).to_string(),
                                                        value: format!("{:?}", value),
                                                    };
                                                    let file = file!();
                                                    let line = line!();
                                                    let column = column!();
                                                    if __matched {
                                                        tracing::debug!(
                                                            "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                            rn = "local-ok", cause = cause, file = file, line = line,
                                                            column = column,
                                                        );
                                                        failed_rules
                                                            .insert(::formality_core::judgment::FailedRule {
                                                                rule_name: Some("local-ok".to_string()),
                                                                file: file.to_string(),
                                                                line: line,
                                                                column: column,
                                                                cause: cause,
                                                            });
                                                    } else {
                                                        tracing::trace!(
                                                            "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                            rn = "local-ok", cause = cause, file = file, line = line,
                                                            column = column,
                                                        );
                                                    };
                                                }
                                            }
                                            Err(e) => {
                                                let cause = e;
                                                let file = file!();
                                                let line = line!();
                                                let column = column!();
                                                if __matched {
                                                    tracing::debug!(
                                                        "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                        rn = "local-ok", cause = cause, file = file, line = line,
                                                        column = column,
                                                    );
                                                    failed_rules
                                                        .insert(::formality_core::judgment::FailedRule {
                                                            rule_name: Some("local-ok".to_string()),
                                                            file: file.to_string(),
                                                            line: line,
                                                            column: column,
                                                            cause: cause,
                                                        });
                                                } else {
                                                    tracing::trace!(
                                                        "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                        rn = "local-ok", cause = cause, file = file, line = line,
                                                        column = column,
                                                    );
                                                };
                                            }
                                        }
                                    });
                            };
                        }
                    };
                    {
                        if let Some(__JudgmentStruct(place)) = Some(&input) {
                            let __judgment_name = stringify!(check_place_move);
                            let __attributes: Vec<(String, String)> = vec![
                                (stringify!(place) .to_string(), format!("{:?}", place))
                            ];
                            let mut __matched = false;
                            {
                                let place = place;
                                tracing::trace_span!(
                                    "matched rule", rule = "deref-fail", judgment =
                                    stringify!(check_place_move)
                                )
                                    .in_scope(|| {
                                        tracing::debug!("matched rule {:?}", "deref-fail");
                                        #[allow(unused_mut)]
                                        let mut child_proof_trees: Vec<
                                            ::formality_core::judgment::ProofTree,
                                        > = Vec::new();
                                        match ::formality_core::judgment::try_catch(|| Ok(place)) {
                                            Ok(value) => {
                                                if let Place::Deref(_) = &value {
                                                    __matched = true;
                                                    {
                                                        #[allow(unused_variables)]
                                                        let _ = &child_proof_trees;
                                                        let message = format!(
                                                            "cannot move out of `{:?}`, as it is behind a reference",
                                                            place
                                                        );
                                                        #[allow(unused_assignments)]
                                                        {
                                                            __matched = true;
                                                        }
                                                        let cause = ::formality_core::judgment::RuleFailureCause::ExplicitFailure {
                                                            message: message,
                                                        };
                                                        let file = file!();
                                                        let line = line!();
                                                        let column = column!();
                                                        if __matched {
                                                            tracing::debug!(
                                                                "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                                rn = "deref-fail", cause = cause, file = file, line = line,
                                                                column = column,
                                                            );
                                                            failed_rules
                                                                .insert(::formality_core::judgment::FailedRule {
                                                                    rule_name: Some("deref-fail".to_string()),
                                                                    file: file.to_string(),
                                                                    line: line,
                                                                    column: column,
                                                                    cause: cause,
                                                                });
                                                        } else {
                                                            tracing::trace!(
                                                                "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                                rn = "deref-fail", cause = cause, file = file, line = line,
                                                                column = column,
                                                            );
                                                        };
                                                    }
                                                } else {
                                                    let cause = ::formality_core::judgment::RuleFailureCause::IfLetDidNotMatch {
                                                        pattern: stringify!(Place::Deref(_)).to_string(),
                                                        value: format!("{:?}", value),
                                                    };
                                                    let file = file!();
                                                    let line = line!();
                                                    let column = column!();
                                                    if __matched {
                                                        tracing::debug!(
                                                            "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                            rn = "deref-fail", cause = cause, file = file, line = line,
                                                            column = column,
                                                        );
                                                        failed_rules
                                                            .insert(::formality_core::judgment::FailedRule {
                                                                rule_name: Some("deref-fail".to_string()),
                                                                file: file.to_string(),
                                                                line: line,
                                                                column: column,
                                                                cause: cause,
                                                            });
                                                    } else {
                                                        tracing::trace!(
                                                            "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                            rn = "deref-fail", cause = cause, file = file, line = line,
                                                            column = column,
                                                        );
                                                    };
                                                }
                                            }
                                            Err(e) => {
                                                let cause = e;
                                                let file = file!();
                                                let line = line!();
                                                let column = column!();
                                                if __matched {
                                                    tracing::debug!(
                                                        "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                        rn = "deref-fail", cause = cause, file = file, line = line,
                                                        column = column,
                                                    );
                                                    failed_rules
                                                        .insert(::formality_core::judgment::FailedRule {
                                                            rule_name: Some("deref-fail".to_string()),
                                                            file: file.to_string(),
                                                            line: line,
                                                            column: column,
                                                            cause: cause,
                                                        });
                                                } else {
                                                    tracing::trace!(
                                                        "rule {rn} failed because {cause} ({file}:{line}:{column})",
                                                        rn = "deref-fail", cause = cause, file = file, line = line,
                                                        column = column,
                                                    );
                                                };
                                            }
                                        }
                                    });
                            };
                        }
                    };
                    output
                },
            );
            if !output.is_empty() {
                ::formality_core::ProvenSet::proven(output)
            } else {
                ::formality_core::ProvenSet::failed_rules(
                    &input,
                    ::formality_core::judgment::FailureLocation::caller(),
                    failed_rules,
                )
            }
        }
    "##]].assert_eq(&s);
}
