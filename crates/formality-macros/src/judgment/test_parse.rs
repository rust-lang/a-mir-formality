#![cfg(test)]

use crate::judgment::ast;
use crate::judgment::parse::parse;

use expect_test::expect;
use quote::quote;

#[test]
fn parse_axiom() {
    let ast = parse(quote! {
        pub fn foo(
            program: Program,
            f: Fn,
            crate_id: CrateId,
        ) => () {
            debug(f, crate_id, program)

            (
                ------------------------------------------------------------ ("always true")
                (foo(program, f, crate_id) => ())
            )
        }
    })
    .unwrap();
    expect![[r#"
        Judgment {
            attributes: [],
            signature: Signature {
                visibility: Visibility::Public(
                    Pub,
                ),
                name: Ident {
                    sym: foo,
                },
                arguments: [
                    Argument {
                        name: Ident {
                            sym: program,
                        },
                        ty: Type::Path {
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: Program,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                    },
                    Argument {
                        name: Ident {
                            sym: f,
                        },
                        ty: Type::Path {
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: Fn,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                    },
                    Argument {
                        name: Ident {
                            sym: crate_id,
                        },
                        ty: Type::Path {
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: CrateId,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                    },
                ],
                return_: Type::Tuple {
                    paren_token: Paren,
                    elems: [],
                },
            },
            body: JudgmentBody {
                debug: Debug {
                    idents: [
                        Ident {
                            sym: f,
                        },
                        Ident {
                            sym: crate_id,
                        },
                        Ident {
                            sym: program,
                        },
                    ],
                },
                asserts: [],
                trivials: [],
                rules: [
                    Rule {
                        span: bytes(0..0),
                        premises: [],
                        label: Label {
                            name: LitStr {
                                token: "always true",
                            },
                        },
                        conclusion: Conclusion {
                            name: Ident {
                                sym: foo,
                            },
                            patterns: [
                                Pattern {
                                    pattern: Pat::Ident {
                                        attrs: [],
                                        by_ref: None,
                                        mutability: None,
                                        ident: Ident {
                                            sym: program,
                                        },
                                        subpat: None,
                                    },
                                },
                                Comma,
                                Pattern {
                                    pattern: Pat::Ident {
                                        attrs: [],
                                        by_ref: None,
                                        mutability: None,
                                        ident: Ident {
                                            sym: f,
                                        },
                                        subpat: None,
                                    },
                                },
                                Comma,
                                Pattern {
                                    pattern: Pat::Ident {
                                        attrs: [],
                                        by_ref: None,
                                        mutability: None,
                                        ident: Ident {
                                            sym: crate_id,
                                        },
                                        subpat: None,
                                    },
                                },
                            ],
                            result: Expr::Tuple {
                                attrs: [],
                                paren_token: Paren,
                                elems: [],
                            },
                        },
                    },
                ],
            },
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_assertion() {
    let ast: ast::Assert = syn::parse2(quote! {
        assert(f == f)
    })
    .unwrap();

    expect![[r#"
        Assert {
            assertion: Expr::Binary {
                attrs: [],
                left: Expr::Path {
                    attrs: [],
                    qself: None,
                    path: Path {
                        leading_colon: None,
                        segments: [
                            PathSegment {
                                ident: Ident {
                                    sym: f,
                                },
                                arguments: PathArguments::None,
                            },
                        ],
                    },
                },
                op: BinOp::Eq(
                    EqEq,
                ),
                right: Expr::Path {
                    attrs: [],
                    qself: None,
                    path: Path {
                        leading_colon: None,
                        segments: [
                            PathSegment {
                                ident: Ident {
                                    sym: f,
                                },
                                arguments: PathArguments::None,
                            },
                        ],
                    },
                },
            },
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_trivials() {
    let ast: ast::Trivial = syn::parse2(quote! {
            trivial(f => ())
    })
    .unwrap();
    expect![[r#"
        Trivial {
            span: bytes(0..0),
            hypothesis: Expr::Path {
                attrs: [],
                qself: None,
                path: Path {
                    leading_colon: None,
                    segments: [
                        PathSegment {
                            ident: Ident {
                                sym: f,
                            },
                            arguments: PathArguments::None,
                        },
                    ],
                },
            },
            conclusion: Expr::Tuple {
                attrs: [],
                paren_token: Paren,
                elems: [],
            },
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_if() {
    let ast: ast::Premise = syn::parse2(quote! {
        (if f == "this is a function")
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: If(
                If {
                    expression: Expr::Binary {
                        attrs: [],
                        left: Expr::Path {
                            attrs: [],
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: f,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                        op: BinOp::Eq(
                            EqEq,
                        ),
                        right: Expr::Lit {
                            attrs: [],
                            lit: Lit::Str {
                                token: "this is a function",
                            },
                        },
                    },
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_fail() {
    let ast: ast::Premise = syn::parse2(quote! {
        (fail "error")
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: Fail(
                Fail {
                    message: LitStr {
                        token: "error",
                    },
                    expressions: [],
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_fail_with_expr() {
    let ast: ast::Premise = syn::parse2(quote! {
        (fail "error {}", f)
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: Fail(
                Fail {
                    message: LitStr {
                        token: "error {}",
                    },
                    expressions: [
                        Expr::Path {
                            attrs: [],
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: f,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                    ],
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_implication() {
    let ast: ast::Premise = syn::parse2(quote! {
        (check_fn(program, Env::default(), Predicates::t(), f, crate_id) => ())
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: Implication(
                Implication {
                    hypothesis: Expr::Call {
                        attrs: [],
                        func: Expr::Path {
                            attrs: [],
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: check_fn,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                        paren_token: Paren,
                        args: [
                            Expr::Path {
                                attrs: [],
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: program,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                    ],
                                },
                            },
                            Comma,
                            Expr::Call {
                                attrs: [],
                                func: Expr::Path {
                                    attrs: [],
                                    qself: None,
                                    path: Path {
                                        leading_colon: None,
                                        segments: [
                                            PathSegment {
                                                ident: Ident {
                                                    sym: Env,
                                                },
                                                arguments: PathArguments::None,
                                            },
                                            PathSep,
                                            PathSegment {
                                                ident: Ident {
                                                    sym: default,
                                                },
                                                arguments: PathArguments::None,
                                            },
                                        ],
                                    },
                                },
                                paren_token: Paren,
                                args: [],
                            },
                            Comma,
                            Expr::Call {
                                attrs: [],
                                func: Expr::Path {
                                    attrs: [],
                                    qself: None,
                                    path: Path {
                                        leading_colon: None,
                                        segments: [
                                            PathSegment {
                                                ident: Ident {
                                                    sym: Predicates,
                                                },
                                                arguments: PathArguments::None,
                                            },
                                            PathSep,
                                            PathSegment {
                                                ident: Ident {
                                                    sym: t,
                                                },
                                                arguments: PathArguments::None,
                                            },
                                        ],
                                    },
                                },
                                paren_token: Paren,
                                args: [],
                            },
                            Comma,
                            Expr::Path {
                                attrs: [],
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: f,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                    ],
                                },
                            },
                            Comma,
                            Expr::Path {
                                attrs: [],
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: crate_id,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                    ],
                                },
                            },
                        ],
                    },
                    conclusion: Pat::Tuple {
                        attrs: [],
                        paren_token: Paren,
                        elems: [],
                    },
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_in() {
    let ast: ast::Premise = syn::parse2(quote! {
        (wc in a.where_clauses.iter().chain(&b.where_clauses).flat_map(|wc| wc.invert()))
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: In(
                In {
                    pattern: Pat::Ident {
                        attrs: [],
                        by_ref: None,
                        mutability: None,
                        ident: Ident {
                            sym: wc,
                        },
                        subpat: None,
                    },
                    expression: Expr::MethodCall {
                        attrs: [],
                        receiver: Expr::MethodCall {
                            attrs: [],
                            receiver: Expr::MethodCall {
                                attrs: [],
                                receiver: Expr::Field {
                                    attrs: [],
                                    base: Expr::Path {
                                        attrs: [],
                                        qself: None,
                                        path: Path {
                                            leading_colon: None,
                                            segments: [
                                                PathSegment {
                                                    ident: Ident {
                                                        sym: a,
                                                    },
                                                    arguments: PathArguments::None,
                                                },
                                            ],
                                        },
                                    },
                                    dot_token: Dot,
                                    member: Member::Named(
                                        Ident {
                                            sym: where_clauses,
                                        },
                                    ),
                                },
                                dot_token: Dot,
                                method: Ident {
                                    sym: iter,
                                },
                                turbofish: None,
                                paren_token: Paren,
                                args: [],
                            },
                            dot_token: Dot,
                            method: Ident {
                                sym: chain,
                            },
                            turbofish: None,
                            paren_token: Paren,
                            args: [
                                Expr::Reference {
                                    attrs: [],
                                    and_token: And,
                                    mutability: None,
                                    expr: Expr::Field {
                                        attrs: [],
                                        base: Expr::Path {
                                            attrs: [],
                                            qself: None,
                                            path: Path {
                                                leading_colon: None,
                                                segments: [
                                                    PathSegment {
                                                        ident: Ident {
                                                            sym: b,
                                                        },
                                                        arguments: PathArguments::None,
                                                    },
                                                ],
                                            },
                                        },
                                        dot_token: Dot,
                                        member: Member::Named(
                                            Ident {
                                                sym: where_clauses,
                                            },
                                        ),
                                    },
                                },
                            ],
                        },
                        dot_token: Dot,
                        method: Ident {
                            sym: flat_map,
                        },
                        turbofish: None,
                        paren_token: Paren,
                        args: [
                            Expr::Closure {
                                attrs: [],
                                lifetimes: None,
                                constness: None,
                                movability: None,
                                asyncness: None,
                                capture: None,
                                or1_token: Or,
                                inputs: [
                                    Pat::Ident {
                                        attrs: [],
                                        by_ref: None,
                                        mutability: None,
                                        ident: Ident {
                                            sym: wc,
                                        },
                                        subpat: None,
                                    },
                                ],
                                or2_token: Or,
                                output: ReturnType::Default,
                                body: Expr::MethodCall {
                                    attrs: [],
                                    receiver: Expr::Path {
                                        attrs: [],
                                        qself: None,
                                        path: Path {
                                            leading_colon: None,
                                            segments: [
                                                PathSegment {
                                                    ident: Ident {
                                                        sym: wc,
                                                    },
                                                    arguments: PathArguments::None,
                                                },
                                            ],
                                        },
                                    },
                                    dot_token: Dot,
                                    method: Ident {
                                        sym: invert,
                                    },
                                    turbofish: None,
                                    paren_token: Paren,
                                    args: [],
                                },
                            },
                        ],
                    },
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_let() {
    let ast: ast::Premise = syn::parse2(quote! {
        (let (env, a) = Env::default().instantiate_universally(&impl_a.binder))
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: Let(
                Let {
                    binding: Pattern {
                        pattern: Pat::Tuple {
                            attrs: [],
                            paren_token: Paren,
                            elems: [
                                Pat::Ident {
                                    attrs: [],
                                    by_ref: None,
                                    mutability: None,
                                    ident: Ident {
                                        sym: env,
                                    },
                                    subpat: None,
                                },
                                Comma,
                                Pat::Ident {
                                    attrs: [],
                                    by_ref: None,
                                    mutability: None,
                                    ident: Ident {
                                        sym: a,
                                    },
                                    subpat: None,
                                },
                            ],
                        },
                    },
                    expression: Expr::MethodCall {
                        attrs: [],
                        receiver: Expr::Call {
                            attrs: [],
                            func: Expr::Path {
                                attrs: [],
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: Env,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                        PathSep,
                                        PathSegment {
                                            ident: Ident {
                                                sym: default,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                    ],
                                },
                            },
                            paren_token: Paren,
                            args: [],
                        },
                        dot_token: Dot,
                        method: Ident {
                            sym: instantiate_universally,
                        },
                        turbofish: None,
                        paren_token: Paren,
                        args: [
                            Expr::Reference {
                                attrs: [],
                                and_token: And,
                                mutability: None,
                                expr: Expr::Field {
                                    attrs: [],
                                    base: Expr::Path {
                                        attrs: [],
                                        qself: None,
                                        path: Path {
                                            leading_colon: None,
                                            segments: [
                                                PathSegment {
                                                    ident: Ident {
                                                        sym: impl_a,
                                                    },
                                                    arguments: PathArguments::None,
                                                },
                                            ],
                                        },
                                    },
                                    dot_token: Dot,
                                    member: Member::Named(
                                        Ident {
                                            sym: binder,
                                        },
                                    ),
                                },
                            },
                        ],
                    },
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_for_all() {
    let ast: ast::Premise = syn::parse2(quote! {
        (for_all(field in fields)
            (let Field { ty, .. } = field))
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: ForAll(
                ForAll {
                    identifier: Ident {
                        sym: field,
                    },
                    collection: Expr::Path {
                        attrs: [],
                        qself: None,
                        path: Path {
                            leading_colon: None,
                            segments: [
                                PathSegment {
                                    ident: Ident {
                                        sym: fields,
                                    },
                                    arguments: PathArguments::None,
                                },
                            ],
                        },
                    },
                    state: [],
                    body: [
                        Premise {
                            kind: Let(
                                Let {
                                    binding: Pattern {
                                        pattern: Pat::Struct {
                                            attrs: [],
                                            qself: None,
                                            path: Path {
                                                leading_colon: None,
                                                segments: [
                                                    PathSegment {
                                                        ident: Ident {
                                                            sym: Field,
                                                        },
                                                        arguments: PathArguments::None,
                                                    },
                                                ],
                                            },
                                            brace_token: Brace,
                                            fields: [
                                                FieldPat {
                                                    attrs: [],
                                                    member: Member::Named(
                                                        Ident {
                                                            sym: ty,
                                                        },
                                                    ),
                                                    colon_token: None,
                                                    pat: Pat::Ident {
                                                        attrs: [],
                                                        by_ref: None,
                                                        mutability: None,
                                                        ident: Ident {
                                                            sym: ty,
                                                        },
                                                        subpat: None,
                                                    },
                                                },
                                                Comma,
                                            ],
                                            rest: Some(
                                                PatRest {
                                                    attrs: [],
                                                    dot2_token: DotDot,
                                                },
                                            ),
                                        },
                                    },
                                    expression: Expr::Path {
                                        attrs: [],
                                        qself: None,
                                        path: Path {
                                            leading_colon: None,
                                            segments: [
                                                PathSegment {
                                                    ident: Ident {
                                                        sym: field,
                                                    },
                                                    arguments: PathArguments::None,
                                                },
                                            ],
                                        },
                                    },
                                },
                            ),
                            span: bytes(0..0),
                            commit_point: None,
                        },
                    ],
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_for_all_with_state() {
    let ast: ast::Premise = syn::parse2(quote! {
        (for_all(field in fields) with(state)
            (let Field { ty, .. } = field))
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: ForAll(
                ForAll {
                    identifier: Ident {
                        sym: field,
                    },
                    collection: Expr::Path {
                        attrs: [],
                        qself: None,
                        path: Path {
                            leading_colon: None,
                            segments: [
                                PathSegment {
                                    ident: Ident {
                                        sym: fields,
                                    },
                                    arguments: PathArguments::None,
                                },
                            ],
                        },
                    },
                    state: [
                        Ident {
                            sym: state,
                        },
                    ],
                    body: [
                        Premise {
                            kind: Let(
                                Let {
                                    binding: Pattern {
                                        pattern: Pat::Struct {
                                            attrs: [],
                                            qself: None,
                                            path: Path {
                                                leading_colon: None,
                                                segments: [
                                                    PathSegment {
                                                        ident: Ident {
                                                            sym: Field,
                                                        },
                                                        arguments: PathArguments::None,
                                                    },
                                                ],
                                            },
                                            brace_token: Brace,
                                            fields: [
                                                FieldPat {
                                                    attrs: [],
                                                    member: Member::Named(
                                                        Ident {
                                                            sym: ty,
                                                        },
                                                    ),
                                                    colon_token: None,
                                                    pat: Pat::Ident {
                                                        attrs: [],
                                                        by_ref: None,
                                                        mutability: None,
                                                        ident: Ident {
                                                            sym: ty,
                                                        },
                                                        subpat: None,
                                                    },
                                                },
                                                Comma,
                                            ],
                                            rest: Some(
                                                PatRest {
                                                    attrs: [],
                                                    dot2_token: DotDot,
                                                },
                                            ),
                                        },
                                    },
                                    expression: Expr::Path {
                                        attrs: [],
                                        qself: None,
                                        path: Path {
                                            leading_colon: None,
                                            segments: [
                                                PathSegment {
                                                    ident: Ident {
                                                        sym: field,
                                                    },
                                                    arguments: PathArguments::None,
                                                },
                                            ],
                                        },
                                    },
                                },
                            ),
                            span: bytes(0..0),
                            commit_point: None,
                        },
                    ],
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_if_let() {
    let ast: ast::Premise = syn::parse2(quote! {
        (if let PlaceExpr::Var(id) = place)
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: IfLet(
                IfLet {
                    pattern: Pat::TupleStruct {
                        attrs: [],
                        qself: None,
                        path: Path {
                            leading_colon: None,
                            segments: [
                                PathSegment {
                                    ident: Ident {
                                        sym: PlaceExpr,
                                    },
                                    arguments: PathArguments::None,
                                },
                                PathSep,
                                PathSegment {
                                    ident: Ident {
                                        sym: Var,
                                    },
                                    arguments: PathArguments::None,
                                },
                            ],
                        },
                        paren_token: Paren,
                        elems: [
                            Pat::Ident {
                                attrs: [],
                                by_ref: None,
                                mutability: None,
                                ident: Ident {
                                    sym: id,
                                },
                                subpat: None,
                            },
                        ],
                    },
                    expression: Expr::Path {
                        attrs: [],
                        qself: None,
                        path: Path {
                            leading_colon: None,
                            segments: [
                                PathSegment {
                                    ident: Ident {
                                        sym: place,
                                    },
                                    arguments: PathArguments::None,
                                },
                            ],
                        },
                    },
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_comprehension_expression() {
    let ast: ast::Premise = syn::parse2(quote! {
        (let expected_names: Set<FieldName> = for_all field in fields => field.name)
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: Comprehension(
                Comprehesion {
                    binding: Identifier {
                        identifier: Ident {
                            sym: expected_names,
                        },
                        ty: Some(
                            Type::Path {
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: Set,
                                            },
                                            arguments: PathArguments::AngleBracketed {
                                                colon2_token: None,
                                                lt_token: Lt,
                                                args: [
                                                    GenericArgument::Type(
                                                        Type::Path {
                                                            qself: None,
                                                            path: Path {
                                                                leading_colon: None,
                                                                segments: [
                                                                    PathSegment {
                                                                        ident: Ident {
                                                                            sym: FieldName,
                                                                        },
                                                                        arguments: PathArguments::None,
                                                                    },
                                                                ],
                                                            },
                                                        },
                                                    ),
                                                ],
                                                gt_token: Gt,
                                            },
                                        },
                                    ],
                                },
                            },
                        ),
                    },
                    loop_var: Ident {
                        sym: field,
                    },
                    collection: Expr::Path {
                        attrs: [],
                        qself: None,
                        path: Path {
                            leading_colon: None,
                            segments: [
                                PathSegment {
                                    ident: Ident {
                                        sym: fields,
                                    },
                                    arguments: PathArguments::None,
                                },
                            ],
                        },
                    },
                    body: ComprehensionBody {
                        premises: [],
                        result: Expr::Field {
                            attrs: [],
                            base: Expr::Path {
                                attrs: [],
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: field,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                    ],
                                },
                            },
                            dot_token: Dot,
                            member: Member::Named(
                                Ident {
                                    sym: name,
                                },
                            ),
                        },
                    },
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_comprehension_with_premises() {
    let ast: ast::Premise = syn::parse2(quote! {
        (let expected_names: Set<u32> = for_all field in fields =>
            (expected_field_name(field) => (a, _))
            a)
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: Comprehension(
                Comprehesion {
                    binding: Identifier {
                        identifier: Ident {
                            sym: expected_names,
                        },
                        ty: Some(
                            Type::Path {
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: Set,
                                            },
                                            arguments: PathArguments::AngleBracketed {
                                                colon2_token: None,
                                                lt_token: Lt,
                                                args: [
                                                    GenericArgument::Type(
                                                        Type::Path {
                                                            qself: None,
                                                            path: Path {
                                                                leading_colon: None,
                                                                segments: [
                                                                    PathSegment {
                                                                        ident: Ident {
                                                                            sym: u32,
                                                                        },
                                                                        arguments: PathArguments::None,
                                                                    },
                                                                ],
                                                            },
                                                        },
                                                    ),
                                                ],
                                                gt_token: Gt,
                                            },
                                        },
                                    ],
                                },
                            },
                        ),
                    },
                    loop_var: Ident {
                        sym: field,
                    },
                    collection: Expr::Path {
                        attrs: [],
                        qself: None,
                        path: Path {
                            leading_colon: None,
                            segments: [
                                PathSegment {
                                    ident: Ident {
                                        sym: fields,
                                    },
                                    arguments: PathArguments::None,
                                },
                            ],
                        },
                    },
                    body: ComprehensionBody {
                        premises: [
                            Premise {
                                kind: Implication(
                                    Implication {
                                        hypothesis: Expr::Call {
                                            attrs: [],
                                            func: Expr::Path {
                                                attrs: [],
                                                qself: None,
                                                path: Path {
                                                    leading_colon: None,
                                                    segments: [
                                                        PathSegment {
                                                            ident: Ident {
                                                                sym: expected_field_name,
                                                            },
                                                            arguments: PathArguments::None,
                                                        },
                                                    ],
                                                },
                                            },
                                            paren_token: Paren,
                                            args: [
                                                Expr::Path {
                                                    attrs: [],
                                                    qself: None,
                                                    path: Path {
                                                        leading_colon: None,
                                                        segments: [
                                                            PathSegment {
                                                                ident: Ident {
                                                                    sym: field,
                                                                },
                                                                arguments: PathArguments::None,
                                                            },
                                                        ],
                                                    },
                                                },
                                            ],
                                        },
                                        conclusion: Pat::Tuple {
                                            attrs: [],
                                            paren_token: Paren,
                                            elems: [
                                                Pat::Ident {
                                                    attrs: [],
                                                    by_ref: None,
                                                    mutability: None,
                                                    ident: Ident {
                                                        sym: a,
                                                    },
                                                    subpat: None,
                                                },
                                                Comma,
                                                Pat::Wild {
                                                    attrs: [],
                                                    underscore_token: Underscore,
                                                },
                                            ],
                                        },
                                    },
                                ),
                                span: bytes(0..0),
                                commit_point: None,
                            },
                        ],
                        result: Expr::Path {
                            attrs: [],
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: a,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                    },
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_comprehension_with_premises2() {
    let ast: ast::Premise = syn::parse2(quote! {
        (let expected_names: Set<u32> = for_all field in fields =>
            (expected_field_name(field) => (a, _))
            (if a == "blub")
            a)
    })
    .unwrap();
    expect![[r#"
        Premise {
            kind: Comprehension(
                Comprehesion {
                    binding: Identifier {
                        identifier: Ident {
                            sym: expected_names,
                        },
                        ty: Some(
                            Type::Path {
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: Set,
                                            },
                                            arguments: PathArguments::AngleBracketed {
                                                colon2_token: None,
                                                lt_token: Lt,
                                                args: [
                                                    GenericArgument::Type(
                                                        Type::Path {
                                                            qself: None,
                                                            path: Path {
                                                                leading_colon: None,
                                                                segments: [
                                                                    PathSegment {
                                                                        ident: Ident {
                                                                            sym: u32,
                                                                        },
                                                                        arguments: PathArguments::None,
                                                                    },
                                                                ],
                                                            },
                                                        },
                                                    ),
                                                ],
                                                gt_token: Gt,
                                            },
                                        },
                                    ],
                                },
                            },
                        ),
                    },
                    loop_var: Ident {
                        sym: field,
                    },
                    collection: Expr::Path {
                        attrs: [],
                        qself: None,
                        path: Path {
                            leading_colon: None,
                            segments: [
                                PathSegment {
                                    ident: Ident {
                                        sym: fields,
                                    },
                                    arguments: PathArguments::None,
                                },
                            ],
                        },
                    },
                    body: ComprehensionBody {
                        premises: [
                            Premise {
                                kind: Implication(
                                    Implication {
                                        hypothesis: Expr::Call {
                                            attrs: [],
                                            func: Expr::Path {
                                                attrs: [],
                                                qself: None,
                                                path: Path {
                                                    leading_colon: None,
                                                    segments: [
                                                        PathSegment {
                                                            ident: Ident {
                                                                sym: expected_field_name,
                                                            },
                                                            arguments: PathArguments::None,
                                                        },
                                                    ],
                                                },
                                            },
                                            paren_token: Paren,
                                            args: [
                                                Expr::Path {
                                                    attrs: [],
                                                    qself: None,
                                                    path: Path {
                                                        leading_colon: None,
                                                        segments: [
                                                            PathSegment {
                                                                ident: Ident {
                                                                    sym: field,
                                                                },
                                                                arguments: PathArguments::None,
                                                            },
                                                        ],
                                                    },
                                                },
                                            ],
                                        },
                                        conclusion: Pat::Tuple {
                                            attrs: [],
                                            paren_token: Paren,
                                            elems: [
                                                Pat::Ident {
                                                    attrs: [],
                                                    by_ref: None,
                                                    mutability: None,
                                                    ident: Ident {
                                                        sym: a,
                                                    },
                                                    subpat: None,
                                                },
                                                Comma,
                                                Pat::Wild {
                                                    attrs: [],
                                                    underscore_token: Underscore,
                                                },
                                            ],
                                        },
                                    },
                                ),
                                span: bytes(0..0),
                                commit_point: None,
                            },
                            Premise {
                                kind: If(
                                    If {
                                        expression: Expr::Binary {
                                            attrs: [],
                                            left: Expr::Path {
                                                attrs: [],
                                                qself: None,
                                                path: Path {
                                                    leading_colon: None,
                                                    segments: [
                                                        PathSegment {
                                                            ident: Ident {
                                                                sym: a,
                                                            },
                                                            arguments: PathArguments::None,
                                                        },
                                                    ],
                                                },
                                            },
                                            op: BinOp::Eq(
                                                EqEq,
                                            ),
                                            right: Expr::Lit {
                                                attrs: [],
                                                lit: Lit::Str {
                                                    token: "blub",
                                                },
                                            },
                                        },
                                    },
                                ),
                                span: bytes(0..0),
                                commit_point: None,
                            },
                        ],
                        result: Expr::Path {
                            attrs: [],
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: a,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                    },
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
#[ignore = "With the new parser this does work, is this OK?"]
fn parse_fail_comprehension1() {
    let err = syn::parse2::<ast::Comprehesion>(quote! {
        let result: Vec<u32> = for_all value in values =>
            (double(value)) * 3
    })
    .unwrap_err();
    expect![[r#"
        Error(
            "unexpected end of input, expected end of comprehension body",
        )
    "#]]
    .assert_debug_eq(&err);
}

#[test]
fn parse_fail_comprehension2() {
    let err = syn::parse2::<ast::Comprehesion>(quote! {
        let result: Vec<u32> = for_all value in values =>
            (if *value > 0)
    })
    .unwrap_err();
    expect![[r#"
        Error(
            "unexpected end of input, end a for_all collection body with a value or `(judgment => binding)`",
        )
    "#]]
    .assert_debug_eq(&err);
}

#[test]
fn parse_fail_comprehension3() {
    let err = syn::parse2::<ast::Comprehesion>(quote! {
        let result: Vec<u32> = for_all value in values => (expr => MyStruct { value })
    })
    .unwrap_err();
    expect![[r#"
        Error(
            "unexpected end of input, after a destructuring judgment result, add an explicit final value to collect",
        )
    "#]]
    .assert_debug_eq(&err);
}

#[test]
fn parse_scope_with_empty_state() {
    let ast: ast::Premise = syn::parse2(quote! {
        (scope(enter_universally(env, &binder.explicit_binder) => (env, TraitBoundData { where_clauses, trait_items })) with())
    }).unwrap();
    expect![[r#"
        Premise {
            kind: Scope(
                Scope {
                    expression: Expr::Call {
                        attrs: [],
                        func: Expr::Path {
                            attrs: [],
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: enter_universally,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                        paren_token: Paren,
                        args: [
                            Expr::Path {
                                attrs: [],
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: env,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                    ],
                                },
                            },
                            Comma,
                            Expr::Reference {
                                attrs: [],
                                and_token: And,
                                mutability: None,
                                expr: Expr::Field {
                                    attrs: [],
                                    base: Expr::Path {
                                        attrs: [],
                                        qself: None,
                                        path: Path {
                                            leading_colon: None,
                                            segments: [
                                                PathSegment {
                                                    ident: Ident {
                                                        sym: binder,
                                                    },
                                                    arguments: PathArguments::None,
                                                },
                                            ],
                                        },
                                    },
                                    dot_token: Dot,
                                    member: Member::Named(
                                        Ident {
                                            sym: explicit_binder,
                                        },
                                    ),
                                },
                            },
                        ],
                    },
                    inside: Pat::Tuple {
                        attrs: [],
                        paren_token: Paren,
                        elems: [
                            Pat::Ident {
                                attrs: [],
                                by_ref: None,
                                mutability: None,
                                ident: Ident {
                                    sym: env,
                                },
                                subpat: None,
                            },
                            Comma,
                            Pat::Struct {
                                attrs: [],
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: TraitBoundData,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                    ],
                                },
                                brace_token: Brace,
                                fields: [
                                    FieldPat {
                                        attrs: [],
                                        member: Member::Named(
                                            Ident {
                                                sym: where_clauses,
                                            },
                                        ),
                                        colon_token: None,
                                        pat: Pat::Ident {
                                            attrs: [],
                                            by_ref: None,
                                            mutability: None,
                                            ident: Ident {
                                                sym: where_clauses,
                                            },
                                            subpat: None,
                                        },
                                    },
                                    Comma,
                                    FieldPat {
                                        attrs: [],
                                        member: Member::Named(
                                            Ident {
                                                sym: trait_items,
                                            },
                                        ),
                                        colon_token: None,
                                        pat: Pat::Ident {
                                            attrs: [],
                                            by_ref: None,
                                            mutability: None,
                                            ident: Ident {
                                                sym: trait_items,
                                            },
                                            subpat: None,
                                        },
                                    },
                                ],
                                rest: None,
                            },
                        ],
                    },
                    state: [],
                    body: [],
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn parse_scope_with_state() {
    let ast: ast::Premise = syn::parse2(quote! {
        (scope(enter_universally(env, &binder.explicit_binder) => (env, TraitBoundData { where_clauses, trait_items })) with(a_vec))
    }).unwrap();
    expect![[r#"
        Premise {
            kind: Scope(
                Scope {
                    expression: Expr::Call {
                        attrs: [],
                        func: Expr::Path {
                            attrs: [],
                            qself: None,
                            path: Path {
                                leading_colon: None,
                                segments: [
                                    PathSegment {
                                        ident: Ident {
                                            sym: enter_universally,
                                        },
                                        arguments: PathArguments::None,
                                    },
                                ],
                            },
                        },
                        paren_token: Paren,
                        args: [
                            Expr::Path {
                                attrs: [],
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: env,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                    ],
                                },
                            },
                            Comma,
                            Expr::Reference {
                                attrs: [],
                                and_token: And,
                                mutability: None,
                                expr: Expr::Field {
                                    attrs: [],
                                    base: Expr::Path {
                                        attrs: [],
                                        qself: None,
                                        path: Path {
                                            leading_colon: None,
                                            segments: [
                                                PathSegment {
                                                    ident: Ident {
                                                        sym: binder,
                                                    },
                                                    arguments: PathArguments::None,
                                                },
                                            ],
                                        },
                                    },
                                    dot_token: Dot,
                                    member: Member::Named(
                                        Ident {
                                            sym: explicit_binder,
                                        },
                                    ),
                                },
                            },
                        ],
                    },
                    inside: Pat::Tuple {
                        attrs: [],
                        paren_token: Paren,
                        elems: [
                            Pat::Ident {
                                attrs: [],
                                by_ref: None,
                                mutability: None,
                                ident: Ident {
                                    sym: env,
                                },
                                subpat: None,
                            },
                            Comma,
                            Pat::Struct {
                                attrs: [],
                                qself: None,
                                path: Path {
                                    leading_colon: None,
                                    segments: [
                                        PathSegment {
                                            ident: Ident {
                                                sym: TraitBoundData,
                                            },
                                            arguments: PathArguments::None,
                                        },
                                    ],
                                },
                                brace_token: Brace,
                                fields: [
                                    FieldPat {
                                        attrs: [],
                                        member: Member::Named(
                                            Ident {
                                                sym: where_clauses,
                                            },
                                        ),
                                        colon_token: None,
                                        pat: Pat::Ident {
                                            attrs: [],
                                            by_ref: None,
                                            mutability: None,
                                            ident: Ident {
                                                sym: where_clauses,
                                            },
                                            subpat: None,
                                        },
                                    },
                                    Comma,
                                    FieldPat {
                                        attrs: [],
                                        member: Member::Named(
                                            Ident {
                                                sym: trait_items,
                                            },
                                        ),
                                        colon_token: None,
                                        pat: Pat::Ident {
                                            attrs: [],
                                            by_ref: None,
                                            mutability: None,
                                            ident: Ident {
                                                sym: trait_items,
                                            },
                                            subpat: None,
                                        },
                                    },
                                ],
                                rest: None,
                            },
                        ],
                    },
                    state: [
                        Ident {
                            sym: a_vec,
                        },
                    ],
                    body: [],
                },
            ),
            span: bytes(0..0),
            commit_point: None,
        }
    "#]]
    .assert_debug_eq(&ast);
}

#[test]
fn implication_over_for_all_premise() {
    let ast: ast::Premise = syn::parse2(quote! {
        (for_all(decls) => c2)
    })
    .unwrap();

    assert!(matches!(ast.kind, ast::PremiseKind::Implication(_)));
}

#[test]
fn conclusion_with_ident_and_type() {
    let _ast: ast::Conclusion = syn::parse2(quote! {
        (loan_not_required_by_parameter(loan, live_lt: Lt) => ())
    })
    .unwrap();
}

#[test]
fn conclusion_with_pattern_matching() {
    let _ast: ast::Conclusion = syn::parse2(quote! {
        (borrow_check_statement(state, Stmt::Let { label, id, ty, init: Some(Init { expr }) }) => ())

    }).unwrap();
}

#[test]
fn parse_assert() {
    let _ast: ast::Premise = syn::parse2(quote! {
        (assert a.name == *name)
    })
    .unwrap();
}
