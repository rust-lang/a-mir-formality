//! Handwritten parser impls.

use formality_core::parse::{
    ActiveVariant, CoreParse, ParseResult, ParseSuccessType, Parser, Precedence, Scope,
};
use formality_core::seq;
use formality_core::Upcast;

use crate::grammar::{AdtId, AssociatedItemId, PtrKind, RefKind, RigidName, TraitId};

use super::{AliasTy, AssociatedTyName, Lt, Parameter, RigidTy, ScalarId, Ty};

use crate::rust::FormalityLang as Rust;

// ANCHOR: RigidTy_impl
// Implement custom parsing for rigid types.
impl CoreParse<Rust> for RigidTy {
    fn parse<'t>(scope: &Scope<Rust>, text: &'t str) -> ParseResult<'t, Self> {
        Parser::multi_variant(scope, text, "RigidTy", |parser| {
            // Parse a `ScalarId` (and upcast it to `RigidTy`) with the highest
            // precedence. If someone writes `u8`, we always interpret it as a
            // scalar-id.
            parser.parse_variant_cast::<ScalarId>(Precedence::default());

            // Parse something like `Id<...>` as an ADT.
            parser.parse_variant("Adt", Precedence::default(), |p| {
                // Don't accept scalar-ids as Adt names.
                p.reject_nonterminal::<ScalarId>()?;

                p.each_nonterminal(|name: AdtId, p| {
                    each_parse_parameters(p, |parameters, p| {
                        p.ok(RigidTy {
                            name: name.clone().upcast(),
                            parameters,
                        })
                    })
                })
            });

            // Parse `&`
            parser.parse_variant("Ref", Precedence::default(), |p| {
                p.expect_char('&')?;
                p.each_nonterminal(|lt: Lt, p| {
                    p.each_nonterminal(|ty: Ty, p| {
                        p.ok(RigidTy {
                            name: RigidName::Ref(RefKind::Shared),
                            parameters: seq![lt.clone().upcast(), ty.upcast()],
                        })
                    })
                })
            });

            parser.parse_variant("RefMut", Precedence::default(), |p| {
                p.expect_char('&')?;
                p.each_nonterminal(|lt: Lt, p| {
                    p.expect_keyword("mut")?;
                    p.each_nonterminal(|ty: Ty, p| {
                        p.ok(RigidTy {
                            name: RigidName::Ref(RefKind::Mut),
                            parameters: seq![lt.clone().upcast(), ty.upcast()],
                        })
                    })
                })
            });

            parser.parse_variant("RawConst", Precedence::default(), |p| {
                p.expect_char('*')?;
                p.expect_keyword("const")?;
                p.each_nonterminal(|ty: Ty, p| {
                    p.ok(RigidTy {
                        name: RigidName::Raw(PtrKind::Const),
                        parameters: seq![ty.upcast()],
                    })
                })
            });

            parser.parse_variant("RawMut", Precedence::default(), |p| {
                p.expect_char('*')?;
                p.expect_keyword("mut")?;
                p.each_nonterminal(|ty: Ty, p| {
                    p.ok(RigidTy {
                        name: RigidName::Raw(PtrKind::Mut),
                        parameters: seq![ty.upcast()],
                    })
                })
            });

            parser.parse_variant("Tuple", Precedence::default(), |p| {
                p.expect_char('(')?;
                p.reject_custom_keywords(&["alias", "rigid", "predicate"])?;
                p.each_comma_nonterminal(|types: Vec<Ty>, p| {
                    p.expect_char(')')?;
                    let name = RigidName::Tuple(types.len());
                    p.ok(RigidTy {
                        name,
                        parameters: types.upcast(),
                    })
                })
            });

            parser.parse_variant("ManuallyDrop", Precedence::default(), |p| {
                p.expect_keyword_in(&["core", "std"])?;
                p.expect_char(':')?;
                p.expect_char(':')?;
                p.expect_keyword("mem")?;
                p.expect_char(':')?;
                p.expect_char(':')?;
                p.expect_keyword("ManuallyDrop")?;
                p.expect_char('<')?;
                p.each_nonterminal(|ty: Ty, p| {
                    p.expect_char('>')?;
                    p.ok(RigidTy::new(RigidName::ManuallyDrop, vec![ty]))
                })
            });
        })
    }
}
// ANCHOR_END: RigidTy_impl

impl CoreParse<Rust> for AliasTy {
    fn parse<'t>(scope: &Scope<Rust>, text: &'t str) -> ParseResult<'t, Self> {
        Parser::multi_variant(scope, text, "AliasTy", |parser| {
            parser.parse_variant("associated type", Precedence::default(), |p| {
                p.expect_char('<')?;
                p.each_nonterminal(|ty0: Ty, p| {
                    p.expect_keyword("as")?;
                    p.each_nonterminal(|trait_id: TraitId, p| {
                        each_parse_parameters(p, |trait_parameters1, p| {
                            p.expect_char('>')?;
                            p.expect_char(':')?;
                            p.expect_char(':')?;
                            p.each_nonterminal(|item_id: AssociatedItemId, p| {
                                let trait_id = trait_id.clone();
                                let ty0 = ty0.clone();
                                let trait_parameters1 = trait_parameters1.clone();
                                each_parse_parameters(p, |item_parameters, p| {
                                    let name = AssociatedTyName {
                                        trait_id: trait_id.clone(),
                                        item_id: item_id.clone(),
                                        item_arity: item_parameters.len(),
                                    };
                                    let parameters: Vec<Parameter> =
                                        std::iter::once(ty0.clone().upcast())
                                            .chain(trait_parameters1.clone())
                                            .chain(item_parameters)
                                            .collect();
                                    p.ok(AliasTy {
                                        name: name.upcast(),
                                        parameters,
                                    })
                                })
                            })
                        })
                    })
                })
            });
        })
    }
}

fn each_parse_parameters<'s, 't, R: ParseSuccessType>(
    p: &mut ActiveVariant<'s, 't, Rust>,
    op: impl Fn(Vec<Parameter>, &mut ActiveVariant<'s, 't, Rust>) -> ParseResult<'t, R>,
) -> ParseResult<'t, R> {
    if p.expect_char('<').is_err() {
        return op(vec![], p);
    }
    p.each_comma_nonterminal(|parameters: Vec<Parameter>, p| {
        p.expect_char('>')?;
        op(parameters, p)
    })
}

impl CoreParse<Rust> for super::PredicateTy {
    fn parse<'t>(scope: &Scope<Rust>, text: &'t str) -> ParseResult<'t, Self> {
        Parser::multi_variant(scope, text, "PredicateTy", |parser| {
            parser.parse_variant("ForAll", Precedence::default(), |p| {
                p.expect_keyword("for_all")?;
                p.expect_char('(')?;
                p.each_nonterminal(|binder, p| {
                    p.expect_char(')')?;
                    p.ok(Self::ForAll(binder))
                })
            });
            parser.parse_variant("UnsafeBinder", Precedence::default(), |p| {
                p.expect_keyword("unsafe")?;
                p.expect_char('<')?;
                p.each_comma_nonterminal(
                    |bindings: Vec<formality_core::parse::Binding<Rust>>, p| {
                        p.expect_char('>')?;
                        let mut names = formality_core::Set::new();
                        for binding in &bindings {
                            if binding.bound_var.kind != super::ParameterKind::Lt {
                                return Err(formality_core::parse::ParseError::at(
                                    p.text(),
                                    "unsafe binders can bind only lifetimes".into(),
                                ));
                            }
                            if matches!(binding.name.as_str(), "'static" | "'_")
                                || scope.lookup(&binding.name).is_some()
                                || !names.insert(&binding.name)
                            {
                                return Err(formality_core::parse::ParseError::at(
                                    p.text(),
                                    format!("invalid lifetime binding `{}`", binding.name),
                                ));
                            }
                        }
                        let inner_scope =
                            scope.with_bindings(bindings.iter().map(|b| (&b.name, b.bound_var)));
                        let vars: Vec<_> = bindings.iter().map(|b| b.bound_var).collect();
                        p.with_scope(inner_scope, |p| {
                            p.each_nonterminal(|ty, p| {
                                p.ok(Self::UnsafeBinder(crate::grammar::Binder::new(&vars, ty)))
                            })
                        })
                    },
                )
            });
        })
    }
}
