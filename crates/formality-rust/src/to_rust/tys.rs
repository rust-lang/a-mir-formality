use std::ops::Deref;

use crate::grammar::{
    AliasTy, Const, Fallible, Lt, Parameter, Parameters, PtrKind, RefKind, RigidConstData,
    RigidName, RigidTy, ScalarId, ScalarValue, Ty, Variable,
};

use super::{context::Context, syntax};

pub fn lower_generic_arg(ctx: &mut Context, parameter: &Parameter) -> Fallible<syntax::GenericArg> {
    match parameter {
        Parameter::Ty(ty) => Ok(syntax::GenericArg::Type(lower_ty(ctx, ty)?)),
        Parameter::Lt(lt) => Ok(syntax::GenericArg::Lifetime(lower_lt(ctx, lt)?)),
        Parameter::Const(konst) => Ok(syntax::GenericArg::Const(lower_const(ctx, konst)?)),
    }
}

pub fn lower_const(ctx: &mut Context, konst: &Const) -> Fallible<syntax::ConstExpr> {
    match konst {
        Const::RigidValue(RigidConstData {
            name,
            parameters,
            values,
        }) => match name {
            RigidName::Tuple(arity) => {
                anyhow::ensure!(
                    parameters.is_empty(),
                    "tuple const has unexpected parameters"
                );
                if *arity != values.len() {
                    anyhow::bail!(
                        "tuple const value has arity {arity} but {} value(s)",
                        values.len()
                    );
                }
                let values = values
                    .iter()
                    .map(|value| lower_const(ctx, value))
                    .collect::<Fallible<Vec<_>>>()?;
                Ok(syntax::ConstExpr::Tuple(values))
            }
            other => anyhow::bail!(
                "lowering const values of shape `{other:?}` is not supported yet; only tuples are"
            ),
        },
        Const::Scalar(value) => {
            let (value, suffix) = match value {
                ScalarValue::U8(v) => (v.to_string(), "u8"),
                ScalarValue::U16(v) => (v.to_string(), "u16"),
                ScalarValue::U32(v) => (v.to_string(), "u32"),
                ScalarValue::U64(v) => (v.to_string(), "u64"),
                ScalarValue::U128(v) => (v.to_string(), "u128"),
                ScalarValue::I8(v) => (v.to_string(), "i8"),
                ScalarValue::I16(v) => (v.to_string(), "i16"),
                ScalarValue::I32(v) => (v.to_string(), "i32"),
                ScalarValue::I64(v) => (v.to_string(), "i64"),
                ScalarValue::I128(v) => (v.to_string(), "i128"),
                ScalarValue::Usize(v) => (v.to_string(), "usize"),
                ScalarValue::Isize(v) => (v.to_string(), "isize"),
                ScalarValue::Bool(v) => {
                    return Ok(syntax::ConstExpr::Ident(v.to_string()));
                }
            };

            Ok(syntax::ConstExpr::Scalar {
                value,
                suffix: suffix.to_owned(),
            })
        }
        Const::Block(block) => Ok(syntax::ConstExpr::Block(crate::to_rust::expr::lower_block(
            ctx, block,
        )?)),
        Const::Variable(core_variable) => Ok(syntax::ConstExpr::Ident(
            ctx.core_variable_to_string(&core_variable)?,
        )),
    }
}

pub fn lower_ty(ctx: &mut Context, ty: &Ty) -> Fallible<syntax::Type> {
    match ty {
        Ty::RigidTy(rigid_ty) => lower_rigid_ty(ctx, rigid_ty),
        Ty::AliasTy(alias) => lower_alias_ty(ctx, alias),
        Ty::PredicateTy(crate::grammar::PredicateTy::ForAll(_)) => {
            todo!("lowering predicate types is not implemented yet")
        }
        Ty::PredicateTy(crate::grammar::PredicateTy::UnsafeBinder(binder)) => {
            let opened = ctx.open_bounded(binder.clone());
            let names = opened.ctx.first().unwrap().clone();
            Ok(syntax::Type::UnsafeBinder(
                names,
                Box::new(lower_ty(opened.ctx, &opened.term)?),
            ))
        }
        Ty::Variable(core_variable) => Ok(syntax::Type::Path {
            name: ctx.core_variable_to_string(core_variable)?,
            args: Vec::new(),
        }),
    }
}

pub fn lower_rigid_ty(ctx: &mut Context, rigid_ty: &RigidTy) -> Fallible<syntax::Type> {
    match &rigid_ty.name {
        RigidName::AdtId(adt_id) => {
            let args = rigid_ty
                .parameters
                .iter()
                .map(|arg| lower_generic_arg(ctx, arg))
                .collect::<Result<Vec<_>, _>>()?;

            Ok(syntax::Type::Path {
                name: adt_id.deref().clone(),
                args,
            })
        }
        RigidName::ScalarId(scalar_id) => Ok(syntax::Type::Path {
            name: scalar_to_string(scalar_id),
            args: Vec::new(),
        }),
        RigidName::Ref(ref_kind) => lower_ref(ctx, ref_kind, &rigid_ty.parameters),
        RigidName::Raw(ptr_kind) => lower_ptr(ctx, ptr_kind, &rigid_ty.parameters),
        RigidName::Tuple(size) => lower_tuple(ctx, *size, &rigid_ty.parameters),
        RigidName::FnPtr(size) => lower_fn_ptr(ctx, *size, &rigid_ty.parameters),
        RigidName::FnDef(fn_id) => {
            todo!("lowering fn def type `{:?}` is not implemented yet", fn_id)
        }
        RigidName::Never => Ok(syntax::Type::Never),
        RigidName::ManuallyDrop => Ok(syntax::Type::Path {
            name: "::core::mem::ManuallyDrop".to_owned(),
            args: rigid_ty
                .parameters
                .iter()
                .map(|p| lower_generic_arg(ctx, p))
                .collect::<Fallible<_>>()?,
        }),
    }
}

pub fn lower_alias_ty(ctx: &mut Context, alias_ty: &AliasTy) -> Fallible<syntax::Type> {
    match &alias_ty.name {
        crate::grammar::AliasName::AssociatedTyId(associated_ty_name) => {
            let trait_arg_count = alias_ty
                .parameters
                .len()
                .checked_sub(associated_ty_name.item_arity)
                .ok_or_else(|| {
                    anyhow::anyhow!(
                        "alias type `{}::{}` expects {} associated-type parameter(s) in addition to the trait parameters, but only {} parameter(s) were provided in total",
                        associated_ty_name.trait_id.deref(),
                        associated_ty_name.item_id.deref(),
                        associated_ty_name.item_arity,
                        alias_ty.parameters.len(),
                    )
                })?;
            let (trait_parameters, assoc_parameters) =
                alias_ty.parameters.split_at(trait_arg_count);
            let (self_parameter, trait_args) = trait_parameters
                .split_first()
                .ok_or_else(|| anyhow::anyhow!("alias type is mising self type argument"))?;

            let ty = match self_parameter {
                Parameter::Ty(ty) => lower_ty(ctx, ty)?,
                Parameter::Lt(_) | Parameter::Const(_) => anyhow::bail!(
                    "alias type `{}::{}` must have a type as its self argument, found {}",
                    associated_ty_name.trait_id.deref(),
                    associated_ty_name.item_id.deref(),
                    match self_parameter {
                        Parameter::Lt(_) => "a lifetime",
                        _ => "a const",
                    },
                ),
            };

            let trait_args = trait_args
                .iter()
                .map(|arg| lower_generic_arg(ctx, arg))
                .collect::<Result<Vec<_>, _>>()?;
            let assoc_args = assoc_parameters
                .iter()
                .map(|arg| lower_generic_arg(ctx, arg))
                .collect::<Result<Vec<_>, _>>()?;

            Ok(syntax::Type::Alias {
                ty: Box::new(ty),
                trait_name: associated_ty_name.trait_id.deref().clone(),
                trait_args,
                assoc_name: associated_ty_name.item_id.deref().clone(),
                assoc_args,
            })
        }
    }
}

pub fn scalar_to_string(scalar_id: &ScalarId) -> String {
    match scalar_id {
        ScalarId::U8 => "u8",
        ScalarId::U16 => "u16",
        ScalarId::U32 => "u32",
        ScalarId::U64 => "u64",
        ScalarId::U128 => "u128",
        ScalarId::I8 => "i8",
        ScalarId::I16 => "i16",
        ScalarId::I32 => "i32",
        ScalarId::I64 => "i64",
        ScalarId::I128 => "i128",
        ScalarId::Bool => "bool",
        ScalarId::Usize => "usize",
        ScalarId::Isize => "isize",
    }
    .to_owned()
}

pub fn lower_ref(
    ctx: &mut Context,
    ref_kind: &RefKind,
    parameters: &Parameters,
) -> Fallible<syntax::Type> {
    let lifetime = parameters
        .first()
        .and_then(|p| match p {
            Parameter::Lt(lt) => Some(lt.deref().clone()),
            _ => None,
        })
        .ok_or_else(|| anyhow::anyhow!("reference type is missing lifetime argument"))?;

    let pointee = parameters
        .get(1)
        .and_then(|p| match p {
            Parameter::Ty(ty) => Some(ty),
            _ => None,
        })
        .ok_or_else(|| anyhow::anyhow!("reference type is missing pointee type argument"))?;

    let lifetime = match &lifetime {
        Lt::Variable(Variable::ExistentialVar(_)) => Some("'_".to_string()),
        _ => Some(lower_lt(ctx, &lifetime)?),
    };
    let pointee = lower_ty(ctx, pointee)?;

    Ok(syntax::Type::Ref {
        lifetime,
        mutable: matches!(ref_kind, RefKind::Mut),
        ty: Box::new(pointee),
    })
}

pub fn lower_ptr(
    ctx: &mut Context,
    ptr_kind: &PtrKind,
    parameters: &Parameters,
) -> Fallible<syntax::Type> {
    let pointee = parameters
        .first()
        .and_then(|p| match p {
            Parameter::Ty(ty) => Some(ty),
            _ => None,
        })
        .ok_or_else(|| anyhow::anyhow!("raw pointer type is missing pointee type argument"))?;

    Ok(syntax::Type::RawPtr {
        mutable: matches!(ptr_kind, PtrKind::Mut),
        ty: Box::new(lower_ty(ctx, pointee)?),
    })
}

pub fn lower_lt(ctx: &mut Context, lt: &Lt) -> Fallible<String> {
    match lt {
        Lt::Static => Ok("'static".to_owned()),
        Lt::Erased => Ok("'_".to_owned()),
        Lt::Variable(core_variable) => ctx.core_variable_to_string(&core_variable),
    }
}

pub fn lower_tuple(
    ctx: &mut Context,
    size: usize,
    parameters: &Parameters,
) -> Fallible<syntax::Type> {
    if size != parameters.len() {
        anyhow::bail!(
            "tuple arity mismatch: expected {size} arguments but found {}",
            parameters.len()
        );
    }

    let types = parameters
        .iter()
        .map(|p| match p {
            Parameter::Ty(ty) => lower_ty(ctx, ty),
            _ => anyhow::bail!("tuple parameters must all be types"),
        })
        .collect::<Result<Vec<_>, _>>()?;

    Ok(syntax::Type::Tuple(types))
}

pub fn lower_fn_ptr(
    ctx: &mut Context,
    size: usize,
    parameters: &Parameters,
) -> Fallible<syntax::Type> {
    if size != parameters.len() {
        anyhow::bail!(
            "function pointer arity mismatch: expected {size} arguments but found {}",
            parameters.len()
        );
    }

    if parameters.is_empty() {
        anyhow::bail!("function pointer must include a return type")
    }

    let mut types = parameters
        .iter()
        .map(|p| match p {
            Parameter::Ty(ty) => lower_ty(ctx, ty),
            _ => anyhow::bail!("function pointer parameters must all be types"),
        })
        .collect::<Result<Vec<_>, _>>()?;

    let output = types
        .pop()
        .ok_or_else(|| anyhow::anyhow!("function pointer must include a return type"))?;

    Ok(syntax::Type::FnPtr {
        inputs: types,
        output: Box::new(output),
    })
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::grammar::{
        AdtId, AliasName, AssociatedItemId, AssociatedTyName, BoundVar, DebruijnIndex,
        ExistentialVar, TraitId, VarIndex, Variable,
    };

    fn tuple_const(values: Vec<Const>) -> Const {
        Const::RigidValue(RigidConstData {
            name: RigidName::Tuple(values.len()),
            parameters: Vec::new(),
            values,
        })
    }

    fn u32_const(v: u32) -> Const {
        Const::Scalar(ScalarValue::U32(v))
    }

    fn bool_const(v: bool) -> Const {
        Const::Scalar(ScalarValue::Bool(v))
    }

    #[test]
    fn lower_tuple_const() {
        let mut ctx = Context::default();
        let konst = tuple_const(vec![u32_const(1), bool_const(true)]);
        assert_eq!(
            "(1_u32, true)",
            lower_const(&mut ctx, &konst).unwrap().to_string()
        );
    }

    #[test]
    fn lower_nested_tuple_const() {
        let mut ctx = Context::default();
        let konst = tuple_const(vec![
            tuple_const(vec![u32_const(1), u32_const(2)]),
            bool_const(true),
        ]);
        assert_eq!(
            "((1_u32, 2_u32), true)",
            lower_const(&mut ctx, &konst).unwrap().to_string()
        );
    }

    #[test]
    fn lower_one_element_and_empty_tuple_const() {
        let mut ctx = Context::default();
        assert_eq!(
            "(1_u32,)",
            lower_const(&mut ctx, &tuple_const(vec![u32_const(1)]))
                .unwrap()
                .to_string()
        );
        assert_eq!(
            "()",
            lower_const(&mut ctx, &tuple_const(vec![]))
                .unwrap()
                .to_string()
        );
    }

    #[test]
    fn tuple_const_generic_arg_is_braced() {
        let mut ctx = Context::default();
        let arg = Parameter::Const(tuple_const(vec![u32_const(1), bool_const(true)]).into());
        assert_eq!(
            "{ (1_u32, true) }",
            lower_generic_arg(&mut ctx, &arg).unwrap().to_string()
        );
    }

    #[test]
    fn tuple_const_generic_args_compile_and_execute() {
        let cases = [
            (tuple_const(vec![]), "()", "()"),
            (tuple_const(vec![u32_const(7)]), "(u32,)", "(7_u32,)"),
            (
                tuple_const(vec![u32_const(1), bool_const(true)]),
                "(u32, bool)",
                "(1_u32, true)",
            ),
            (
                tuple_const(vec![
                    tuple_const(vec![u32_const(2), u32_const(3)]),
                    bool_const(false),
                ]),
                "((u32, u32), bool)",
                "((2_u32, 3_u32), false)",
            ),
        ];
        // Supply gates in this Rust test wrapper until the input grammar supports them.
        let mut source = String::from(
            "#![feature(adt_const_params, unsized_const_params)]\n\
             #![allow(incomplete_features)]\n",
        );
        let mut body = String::from("fn main() {\n");
        let mut ctx = Context::default();
        for (i, (constant, ty, expected)) in cases.into_iter().enumerate() {
            let arg = Parameter::Const(constant.into());
            let rust_arg = lower_generic_arg(&mut ctx, &arg).unwrap();
            source.push_str(&format!("fn value_{i}<const V: {ty}>() -> {ty} {{ V }}\n"));
            body.push_str(&format!(
                "assert_eq!(value_{i}::<{rust_arg}>(), {expected});\n"
            ));
        }
        body.push_str("}\n");
        source.push_str(&body);

        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("tuple_consts.rs");
        let binary = dir
            .path()
            .join(format!("tuple_consts{}", std::env::consts::EXE_SUFFIX));
        std::fs::write(&path, &source).unwrap();
        let output = std::process::Command::new("rustc")
            .arg("--edition=2021")
            .arg(&path)
            .arg("-o")
            .arg(&binary)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "generated Rust:\n{source}\nrustc stderr:\n{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let output = std::process::Command::new(&binary).output().unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
    }

    #[test]
    fn tuple_const_arity_mismatch_is_an_error() {
        let mut ctx = Context::default();
        let konst = Const::RigidValue(RigidConstData {
            name: RigidName::Tuple(3),
            parameters: Vec::new(),
            values: vec![u32_const(1), u32_const(2)],
        });
        let err = lower_const(&mut ctx, &konst).unwrap_err();
        assert!(err.to_string().contains("arity"), "{err}");
    }

    #[test]
    fn tuple_const_unexpected_parameters_is_an_error() {
        let mut ctx = Context::default();
        let konst = Const::RigidValue(RigidConstData {
            name: RigidName::Tuple(1),
            parameters: vec![Parameter::Ty(crate::rust::term::<Ty>("u32").into())],
            values: vec![u32_const(7)],
        });
        let err = lower_const(&mut ctx, &konst).unwrap_err();
        assert!(err.to_string().contains("parameter"), "{err}");
    }

    #[test]
    fn unsupported_rigid_const_shape_is_an_error() {
        let mut ctx = Context::default();
        let konst = Const::RigidValue(RigidConstData {
            name: RigidName::AdtId(AdtId::new("Foo")),
            parameters: Vec::new(),
            values: vec![u32_const(1)],
        });
        let err = lower_const(&mut ctx, &konst).unwrap_err();
        assert!(err.to_string().contains("not supported"), "{err}");
    }

    fn alias(item_arity: usize, parameters: Vec<Parameter>) -> AliasTy {
        AliasTy {
            name: AliasName::AssociatedTyId(AssociatedTyName {
                trait_id: TraitId::new("Trait"),
                item_id: AssociatedItemId::new("Assoc"),
                item_arity,
            }),
            parameters,
        }
    }

    #[test]
    fn alias_with_too_few_arguments_is_an_error() {
        let mut ctx = Context::default();
        let err = lower_alias_ty(&mut ctx, &alias(2, Vec::new())).unwrap_err();
        assert!(err.to_string().contains("expects 2"), "{err}");
    }

    #[test]
    fn alias_with_lifetime_self_is_an_error() {
        let mut ctx = Context::default();
        let err = lower_alias_ty(&mut ctx, &alias(0, vec![Parameter::Lt(Lt::Static.into())]))
            .unwrap_err();
        assert!(err.to_string().contains("self argument"), "{err}");
    }

    #[test]
    fn pretty_print_adt() {
        let mut ctx = Context::default();
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::AdtId(AdtId::new("Foo")),
            parameters: Vec::new(),
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();

        assert_eq!("Foo", t);
    }

    #[test]
    fn pretty_print_scalar() {
        let mut ctx = Context::default();
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::ScalarId(ScalarId::U8),
            parameters: Vec::new(),
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();

        assert_eq!("u8", t);
    }

    #[test]
    fn pretty_print_128bit_integers() {
        let mut ctx = Context::default();
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::ScalarId(ScalarId::U128),
            parameters: Vec::new(),
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();

        assert_eq!("u128", t);

        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::ScalarId(ScalarId::I128),
            parameters: Vec::new(),
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();

        assert_eq!("i128", t);
    }

    #[test]
    fn pretty_print_shared_ref() {
        let mut ctx = Context::with(vec![vec!["'a0".into()]]);
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::Ref(RefKind::Shared),
            parameters: vec![
                Parameter::Lt(
                    Lt::Variable(Variable::BoundVar(BoundVar {
                        debruijn: Some(DebruijnIndex { index: 0 }),
                        var_index: VarIndex { index: 0 },
                        kind: crate::grammar::ParameterKind::Lt,
                    }))
                    .into(),
                ),
                Parameter::Ty(
                    Ty::RigidTy(RigidTy {
                        name: RigidName::ScalarId(ScalarId::U8),
                        parameters: Vec::new(),
                    })
                    .into(),
                ),
            ],
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();
        assert_eq!("&'a0 u8", t);
    }

    #[test]
    fn pretty_print_mutable_ref() {
        let mut ctx = Context::with(vec![vec!["'a0".into()]]);
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::Ref(RefKind::Mut),
            parameters: vec![
                Parameter::Lt(
                    Lt::Variable(Variable::BoundVar(BoundVar {
                        debruijn: Some(DebruijnIndex { index: 0 }),
                        var_index: VarIndex { index: 0 },
                        kind: crate::grammar::ParameterKind::Lt,
                    }))
                    .into(),
                ),
                Parameter::Ty(
                    Ty::RigidTy(RigidTy {
                        name: RigidName::ScalarId(ScalarId::U8),
                        parameters: Vec::new(),
                    })
                    .into(),
                ),
            ],
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();
        assert_eq!("&'a0 mut u8", t);
    }

    #[test]
    fn pretty_print_mutable_static_ref() {
        let mut ctx = Context::default();
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::Ref(RefKind::Mut),
            parameters: vec![
                Parameter::Lt(Lt::Static.into()),
                Parameter::Ty(
                    Ty::RigidTy(RigidTy {
                        name: RigidName::ScalarId(ScalarId::U8),
                        parameters: Vec::new(),
                    })
                    .into(),
                ),
            ],
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();
        assert_eq!("&'static mut u8", t);
    }

    #[test]
    fn pretty_print_existential_ref() {
        let mut ctx = Context::default();
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::Ref(RefKind::Mut),
            parameters: vec![
                Parameter::Lt(
                    Lt::Variable(Variable::ExistentialVar(ExistentialVar {
                        kind: crate::grammar::ParameterKind::Lt,
                        var_index: VarIndex { index: 0 },
                    }))
                    .into(),
                ),
                Parameter::Ty(
                    Ty::RigidTy(RigidTy {
                        name: RigidName::ScalarId(ScalarId::U8),
                        parameters: Vec::new(),
                    })
                    .into(),
                ),
            ],
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();
        assert_eq!("&'_ mut u8", t);
    }

    #[test]
    fn pretty_print_raw_ptr() {
        let mut ctx = Context::default();
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::Raw(PtrKind::Const),
            parameters: vec![Parameter::Ty(
                Ty::RigidTy(RigidTy {
                    name: RigidName::ScalarId(ScalarId::U8),
                    parameters: Vec::new(),
                })
                .into(),
            )],
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();
        assert_eq!("*const u8", t);

        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::Raw(PtrKind::Mut),
            parameters: vec![Parameter::Ty(
                Ty::RigidTy(RigidTy {
                    name: RigidName::ScalarId(ScalarId::U8),
                    parameters: Vec::new(),
                })
                .into(),
            )],
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();
        assert_eq!("*mut u8", t);
    }

    #[test]
    fn pretty_print_tuple() {
        let mut ctx = Context::default();
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::Tuple(2),
            parameters: vec![
                Parameter::Ty(
                    Ty::RigidTy(RigidTy {
                        name: RigidName::ScalarId(ScalarId::U8),
                        parameters: vec![],
                    })
                    .into(),
                ),
                Parameter::Ty(
                    Ty::RigidTy(RigidTy {
                        name: RigidName::ScalarId(ScalarId::I64),
                        parameters: vec![],
                    })
                    .into(),
                ),
            ],
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();

        assert_eq!("(u8, i64)", t);
    }

    #[test]
    fn pretty_print_fn_ptr() {
        let mut ctx = Context::default();
        let ty = Ty::RigidTy(RigidTy {
            name: RigidName::FnPtr(3),
            parameters: vec![
                Parameter::Ty(
                    Ty::RigidTy(RigidTy {
                        name: RigidName::ScalarId(ScalarId::U8),
                        parameters: vec![],
                    })
                    .into(),
                ),
                Parameter::Ty(
                    Ty::RigidTy(RigidTy {
                        name: RigidName::ScalarId(ScalarId::I64),
                        parameters: vec![],
                    })
                    .into(),
                ),
                Parameter::Ty(
                    Ty::RigidTy(RigidTy {
                        name: RigidName::ScalarId(ScalarId::Isize),
                        parameters: vec![],
                    })
                    .into(),
                ),
            ],
        });
        let t = lower_ty(&mut ctx, &ty).unwrap().to_string();

        assert_eq!("fn(u8, i64) -> isize", t);
    }

    #[test]
    fn alias_ty() {
        crate::assert_rust!(
            [
                crate Blub {
                    trait Foo {
                        type Assoc: [];
                    }
                    trait Bar<U> {}
                    impl<T, U> Bar<U> for T
                    where
                        <T as Foo>::Assoc: Bar<U> {}
                }
            ],
            expect_test::expect![[r#"
                pub trait Foo {
                    type Assoc;
                }

                pub trait Bar<T01> { }

                impl<T00, T01> Bar<T01> for T00 where <T00 as Foo>::Assoc: Bar<T01> {}"#]]
        );
    }

    #[test]
    fn alias_ty_with_trait_and_assoc_args() {
        crate::assert_rust!(
            [
                crate Blub {
                    impl<T, U, V> A for T
                    where
                        <T as B<U>>::C<V>: A {}
                }
            ],
            expect_test::expect!["impl<T00, T01, T02> A for T00 where <T00 as B<T01>>::C<T02>: A {}"]
        );
    }

    #[test]
    fn lower_nested_unsafe_binder_lifetimes() {
        let ty: Ty = crate::rust::term("unsafe<'a> unsafe<'b> (&'a u8, &'b u8)");
        let lowered = lower_ty(&mut Context::default(), &ty).unwrap();
        assert_eq!(
            lowered.to_string(),
            "unsafe<'a00> unsafe<'a10> (&'a00 u8, &'a10 u8)"
        );
    }
}
