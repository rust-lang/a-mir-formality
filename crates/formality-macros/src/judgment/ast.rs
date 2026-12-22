use proc_macro2::Span;
use syn::punctuated::Punctuated;
use syn::{Attribute, Expr, Ident, LitStr, Pat, Token, Type, TypeInfer, Visibility};

use std::borrow::Cow;
use std::collections::VecDeque;

pub type Ast = Judgment;
pub type Premises = VecDeque<Premise>;

/// Judgment ::= Signature Body
#[derive(Debug, Clone)]
pub struct Judgment {
    pub attributes: Vec<Attribute>,
    pub signature: Signature,
    pub body: JudgmentBody,
}

/// Signature ::= Visibility "fn" Identifier "(" { Argument ","} ")" "=>" Type
#[derive(Debug, Clone)]
pub struct Signature {
    pub visibility: Visibility,
    pub name: Ident,
    pub arguments: Vec<Argument>,
    pub return_: Type,
}

/// Argument ::= Identifier ":" Type
#[derive(Debug, Clone)]
pub struct Argument {
    pub name: Ident,
    pub ty: Type,
}

/// JudgmentBody ::= Debug Asserts Trivials Rules
#[derive(Debug, Clone)]
pub struct JudgmentBody {
    pub debug: Debug,
    pub asserts: Vec<Assert>,
    pub trivials: Vec<Trivial>,
    pub rules: Vec<Rule>,
}

/// Debug ::= "debug" "(" Identifier "," ")"
#[derive(Debug, Clone)]
pub struct Debug {
    pub idents: Vec<Ident>,
}

/// Assert ::= "assert" "(" Expression ")"
#[derive(Debug, Clone)]
pub struct Assert {
    pub assertion: Expr,
}

/// Trivial ::= "trivial" "(" Expression "=>" Expression ")"
#[derive(Debug, Clone)]
pub struct Trivial {
    pub span: Span,
    pub hypothesis: Expr,
    pub conclusion: Expr,
}

/// Rule ::= "(" Premises "---" {-} Label Conclusion ")"
#[derive(Debug, Clone)]
pub struct Rule {
    pub span: Span,
    pub premises: Premises,
    pub label: Label,
    pub conclusion: Conclusion,
}

/// "(" String ")"
#[derive(Debug, Clone)]
pub struct Label {
    pub name: LitStr,
}

/// Premise ::= (xxxx)[!]
#[derive(Debug, Clone)]
pub struct Premise {
    pub kind: PremiseKind,
    pub span: Span,
    pub commit_point: Option<Token![!]>,
}

#[derive(Debug, Clone)]
pub enum PremiseKind {
    Assert(AssertPremise),
    IfLet(IfLet),
    If(If),
    ForAll(ForAll),
    Fail(Fail),
    Implication(Implication),
    Let(Let),
    Comprehension(Comprehesion),
    In(In),
    Scope(Scope),
    Collect(Collect),
}

#[derive(Debug, Clone)]
pub struct AssertPremise {
    pub expression: Expr,
}

#[derive(Debug, Clone)]
pub struct IfLet {
    pub pattern: Pat,
    pub expression: Expr,
}

#[derive(Debug, Clone)]
pub struct If {
    pub expression: Expr,
}

/// ForAll ::= "for_all" "(" Ident "in" Expression ("with" "(" {Ident, } ")" )? ")" "(" Premises ")"
#[derive(Debug, Clone)]
pub struct ForAll {
    pub identifier: Ident,
    pub collection: Expr,
    pub state: Vec<Ident>,
    pub body: VecDeque<Premise>,
}

/// `(fail "message")` or `(fail "format {}", arg)` -- explicitly fail the rule with
/// a descriptive message. Used to document intentionally unsupported cases (e.g., moving
/// out of a reference is not permitted) and to produce clear error messages.
/// Unlike other conditions, this always terminates the rule -- it never continues.
#[derive(Debug, Clone)]
pub struct Fail {
    pub message: LitStr,
    pub expressions: Vec<Expr>,
}

#[derive(Debug, Clone)]
pub struct Implication {
    pub hypothesis: Expr,
    pub conclusion: Pat,
}

#[derive(Debug, Clone)]
pub struct Let {
    pub binding: Binding,
    pub expression: Expr,
}

/// Comprehension ::= "let" Binding = "for_all" Ident "in" Expression "=>" ComprehensionBody
#[derive(Debug, Clone)]
pub struct Comprehesion {
    pub binding: Binding,
    pub loop_var: Ident,
    pub collection: Expr,
    pub body: ComprehensionBody,
}

/// ComprehensionBody ::= Premises Expr | Premises (Expr => Expr)
#[derive(Debug, Clone)]
pub struct ComprehensionBody {
    pub premises: VecDeque<Premise>,
    pub result: Expr,
}

#[derive(Debug, Clone)]
pub struct In {
    pub pattern: Pat,
    pub expression: Expr,
}

/// `(scope(<expr> => <pat>) with(<vars>) <conditions>)`: prove the nested
/// conditions inside a scope. Each of their proofs leaves the scope with
/// its values for `<vars>`, and the rest of the rule continues with the
/// result.
#[derive(Debug, Clone)]
pub struct Scope {
    pub expression: Expr,
    pub inside: Pat,
    pub state: Vec<Ident>,
    pub body: VecDeque<Premise>,
}

#[derive(Debug, Clone)]
pub enum Binding {
    Pattern { pattern: Pat },
    Identifier { identifier: Ident, ty: Option<Type> },
}

/// Conclusion ::= Identifier "(" { Pattern } ")" "=>" Expression
#[derive(Debug, Clone)]
pub struct Conclusion {
    pub name: Ident,
    pub patterns: Punctuated<Binding, Token![,]>,
    pub result: Expr,
}

#[derive(Debug, Clone)]
pub enum Collect {
    Judgment {
        judgment_name: Ident,
        result_value: Expr,
    },
    Scope {
        scope_proofs: Ident,
        with_var: Vec<Ident>,
        inner_proof_trees: Ident,
    },
    Loop {
        next: Ident,
        with_var: Vec<Ident>,
        item_proof_trees: Ident,
    },
}

impl Judgment {
    pub fn name(&self) -> &Ident {
        &self.signature.name
    }

    pub fn input_tys(&self) -> Vec<&Type> {
        self.signature
            .arguments
            .iter()
            .map(|Argument { name: _, ty }| ty)
            .collect()
    }

    pub fn input_names(&self) -> Vec<&Ident> {
        self.signature
            .arguments
            .iter()
            .map(|Argument { name, ty: _ }| name)
            .collect()
    }

    pub fn output(&self) -> &Type {
        &self.signature.return_
    }

    pub fn debug_input_names(&self) -> &[Ident] {
        &self.body.debug.idents
    }

    pub fn assertions(&self) -> &[Assert] {
        &self.body.asserts
    }

    pub fn rules(&self) -> &[Rule] {
        &self.body.rules
    }
}

impl Binding {
    pub fn identifier(&self) -> Option<&Ident> {
        Some(match self {
            Binding::Pattern {
                pattern: Pat::Ident(i),
            } => &i.ident,
            Binding::Identifier { identifier, ty: _ } => identifier,
            Binding::Pattern { pattern: _ } => {
                return None;
            }
        })
    }

    pub fn ty(&self) -> Option<&Type> {
        match self {
            Binding::Identifier {
                identifier: _,
                ty: Some(ty),
            } => Some(ty),
            _ => None,
        }
    }

    pub fn ty_or_infer(&self) -> Cow<'_, Type> {
        self.ty().map(Cow::Borrowed).unwrap_or_else(|| {
            Cow::Owned(Type::Infer(TypeInfer {
                underscore_token: <Token![_]>::default(),
            }))
        })
    }
}

impl Rule {
    pub fn has_commit_point(&self) -> bool {
        self.premises.iter().any(Premise::has_commit_point)
    }
}

impl Premise {
    pub fn has_commit_point(&self) -> bool {
        self.commit_point.is_some()
    }
}

impl Scope {
    pub fn scope_proofs(&self) -> Option<&Ident> {
        match self.body.back() {
            Some(Premise {
                kind:
                    PremiseKind::Collect(Collect::Scope {
                        scope_proofs,
                        with_var: _,
                        inner_proof_trees: _,
                    }),
                span: _,
                commit_point: _,
            }) => Some(scope_proofs),
            _ => None,
        }
    }

    pub fn inner_proof_trees(&self) -> Option<&Ident> {
        match self.body.back() {
            Some(Premise {
                kind:
                    PremiseKind::Collect(Collect::Scope {
                        scope_proofs: _,
                        with_var: _,
                        inner_proof_trees,
                    }),
                span: _,
                commit_point: _,
            }) => Some(inner_proof_trees),
            _ => None,
        }
    }
}

pub fn is_unit_pattern(pat: &syn::Pat) -> bool {
    match pat {
        Pat::Tuple(pat_tuple) => pat_tuple.elems.is_empty(),
        _ => false,
    }
}

impl quote::ToTokens for Binding {
    fn to_tokens(&self, tokens: &mut proc_macro2::TokenStream) {
        match self {
            Binding::Pattern { pattern } => tokens.extend(quote::quote! { #pattern }),
            Binding::Identifier { identifier, ty } => {
                tokens.extend(quote::quote! { #identifier: #ty });
            }
        }
    }
}

impl quote::ToTokens for Assert {
    fn to_tokens(&self, tokens: &mut proc_macro2::TokenStream) {
        self.assertion.to_tokens(tokens);
    }
}
