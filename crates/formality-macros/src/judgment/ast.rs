use proc_macro2::Span;
use syn::punctuated::Punctuated;
use syn::{Attribute, Expr, Ident, LitStr, Pat, Token, Type, TypeInfer, Visibility};

use std::collections::VecDeque;

pub type Ast = Judgment;

#[derive(Debug, Eq, PartialEq)]
pub enum JudgmentError {
    CodegenError,
}

impl std::fmt::Display for JudgmentError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let out = match self {
            JudgmentError::CodegenError => "Error during code generation",
        };

        write!(f, "{out}")
    }
}

impl std::error::Error for JudgmentError {}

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
    pub asserts: Asserts,
    pub trivials: Trivials,
    pub rules: Rules,
}

/// Debug ::= "debug" "(" Identifier "," ")"
#[derive(Debug, Clone)]
pub struct Debug {
    pub idents: Vec<Ident>,
}

/// Asserts ::= {Assert}
#[derive(Debug, Clone)]
pub struct Asserts {
    pub assertions: Vec<Assert>,
}

/// Assert ::= "assert" "(" Expression ")"
#[derive(Debug, Clone)]
pub struct Assert {
    pub assertion: Expr,
}

/// Trivials ::= {Trivial}
#[derive(Debug, Clone)]
pub struct Trivials {
    pub trivials: Vec<Trivial>,
}

/// Trivial ::= "trivial" "(" Expression "=>" Expression ")"
#[derive(Debug, Clone)]
pub struct Trivial {
    pub span: Span,
    pub hypothesis: Expr,
    pub conclusion: Expr,
}

/// Rules ::= {"(" Rule ")"}
#[derive(Debug, Clone)]
pub struct Rules {
    pub rules: Vec<Rule>,
}

/// Rule ::= Premises "---" {-} Label Conclusion
#[derive(Debug, Clone)]
pub struct Rule {
    pub premises: Premises,
    pub label: Label,
    pub conclusion: Conclusion,
}

/// "(" String ")"
#[derive(Debug, Clone)]
pub struct Label {
    pub name: LitStr,
}

/// Premises ::= {Premise}
#[derive(Debug, Clone)]
pub struct Premises {
    pub premises: VecDeque<Premise>,
}

/// Premise ::= (xxxx)!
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
    pub body: Premises,
}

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
    pub premises: Premises,
    pub result: Expr,
}

#[derive(Debug, Clone)]
pub struct In {
    pub pattern: Pat,
    pub expression: Expr,
}

#[derive(Debug, Clone)]
pub struct Scope {
    pub expression: Expr,
    pub inside: Pat,
    pub state: Vec<Ident>,
    pub body: Premises,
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
        label: Label,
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

    pub fn debug_input_names(&self) -> &Vec<Ident> {
        &self.body.debug.idents
    }

    pub fn assertions(&self) -> Vec<&Expr> {
        self.body
            .asserts
            .assertions
            .iter()
            .map(|Assert { assertion }| assertion)
            .collect()
    }

    pub fn rules(&self) -> Vec<&Rule> {
        self.body.rules.rules.iter().collect()
    }
}

impl Binding {
    pub fn identifier(&self) -> Result<Ident, JudgmentError> {
        Ok(match self {
            Binding::Pattern {
                pattern: Pat::Ident(i),
            } => &i.ident,
            Binding::Identifier { identifier, ty: _ } => identifier,
            _ => {
                return Err(JudgmentError::CodegenError);
            }
        }
        .clone())
    }

    pub fn ty(&self) -> Type {
        match self {
            Binding::Identifier {
                identifier: _,
                ty: Some(ty),
            } => ty.clone(),
            _ => Type::Infer(TypeInfer {
                underscore_token: Default::default(),
            }),
        }
    }
}

impl Rule {
    pub fn has_commit_point(&self) -> bool {
        self.premises.premises.iter().any(|p| p.has_commit_point())
    }
}

impl Premise {
    pub fn has_commit_point(&self) -> bool {
        self.commit_point.is_some()
    }
}

impl Scope {
    pub fn scope_proofs(&self) -> Option<Ident> {
        match self.body.premises.back() {
            Some(Premise {
                kind:
                    PremiseKind::Collect(Collect::Scope {
                        scope_proofs,
                        with_var: _,
                        inner_proof_trees: _,
                    }),
                span: _,
                commit_point: _,
            }) => Some(scope_proofs.clone()),
            _ => None,
        }
    }

    pub fn inner_proof_trees(&self) -> Option<Ident> {
        match self.body.premises.back() {
            Some(Premise {
                kind:
                    PremiseKind::Collect(Collect::Scope {
                        scope_proofs: _,
                        with_var: _,
                        inner_proof_trees,
                    }),
                span: _,
                commit_point: _,
            }) => Some(inner_proof_trees.clone()),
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
                tokens.extend(quote::quote! { #identifier: #ty })
            }
        }
    }
}
