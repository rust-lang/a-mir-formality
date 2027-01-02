use proc_macro2::{Span, TokenStream};
use quote::{quote, quote_spanned, ToTokens};
use syn::{
    spanned::Spanned, Attribute, BinOp, Expr, ExprBinary, ExprCall, ExprMethodCall, ExprUnary,
    Ident, LitStr, Pat, UnOp,
};

use crate::judgment::{
    ast::{
        self, Argument, AssertPremise, Ast, Binding, Collect, Fail, ForAll, If, IfLet, Implication,
        In, Judgment, Let, PremiseKind, Premises, Rule, Scope, Signature,
    },
    internal_ident,
};

/// Records information required to generate Rust code for a given [`Premise`].
#[derive(Debug, Clone)]
pub(crate) struct PremiseContext<'a> {
    /// The [`Span`] of the Premise.
    pub span: Span,
    /// The name of the [`Rule`]
    pub rule_name: &'a LitStr,
    pub proof_trees: &'a Ident,
    /// Contains the tokens for commiting the current rule, or empty if there is no commit point in this premise.
    /// See [`emit_commit_point`].
    pub commit_point: TokenStream,
    pub remaining_premises: Premises,
}

pub fn emit(judgment: Ast) -> TokenStream {
    let attributes = emit_attributes(&judgment.attributes);
    let signature_tokens = emit_signature(&judgment.signature);
    let judgment_struct = emit_judgment_struct(&judgment);
    let function_body = emit_function_body(&judgment);

    quote! {
        #[allow(clippy::blocks_in_conditions)]
        #[allow(clippy::needless_borrows_for_generic_args)]
        #[allow(clippy::needless_question_mark)]
        #[allow(clippy::suspicious_else_formatting)]
        #[allow(unused_variables)]
        #attributes
        #signature_tokens {
            #judgment_struct

            #function_body
        }
    }
}

fn emit_attributes(attributes: &Vec<Attribute>) -> TokenStream {
    quote! {
        #(#attributes)*
    }
}

fn emit_signature(
    Signature {
        visibility,
        name,
        arguments,
        return_,
    }: &Signature,
) -> TokenStream {
    let args: Vec<_> = arguments
        .iter()
        .map(|Argument { name, ty }| quote! { #name: impl ::formality_core::Upcast<#ty> })
        .collect();

    quote! {
        #visibility fn #name(#(#args),*) -> ::formality_core::ProvenSet<#return_>
    }
}

fn emit_judgment_struct(judgment: &Judgment) -> TokenStream {
    let input_tys = judgment.input_tys();
    let input_names = judgment.input_names();

    let name = judgment.name();
    let debug_input_names = judgment.debug_input_names();

    let f = internal_ident("f");
    let fmt = internal_ident("fmt");

    quote! {
        #[derive(Ord, PartialOrd, Eq, PartialEq, Hash, Clone)]
        struct __JudgmentStruct(#(#input_tys),*);

        ::formality_core::cast_impl!(__JudgmentStruct);

        impl std::fmt::Debug for __JudgmentStruct {
            fn fmt(&self, #fmt: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                let mut #f = #fmt.debug_struct(stringify!(#name));
                let __JudgmentStruct(#(#input_names),*) = self;
                #(
                    #f.field(stringify!(#debug_input_names), #debug_input_names);
                )*
                #f.finish()
            }
        }
    }
}

fn emit_function_body(judgment: &Judgment) -> TokenStream {
    let assertions = emit_assertions(judgment);
    let trivials = emit_trivials(judgment);
    let rules = emit_rules(judgment);

    let input_name: Vec<_> = judgment.input_names();
    let input_ty: Vec<_> = judgment.input_tys();
    let output_ty = judgment.output();
    let name = judgment.name();
    let debug_input_name = judgment.debug_input_names();

    let input = internal_ident("input");
    let input_string = internal_ident("input_string");
    let output = internal_ident("output");
    let failed_rules = internal_ident("failed_rules");
    let cache = internal_ident("R");

    quote! {
        #(let #input_name: #input_ty = ::formality_core::Upcast::upcast(#input_name);)*

        #assertions
        #trivials

        let mut #failed_rules = ::formality_core::set![];
        let #input = __JudgmentStruct(#(#input_name),*);
        let #output = ::formality_core::judgment::execute_judgment::<
            __JudgmentStruct,
            #output_ty,
        >(
            // Tracing span:
            |input| {
                let __JudgmentStruct(#(#input_name),*) = input;
                tracing::debug_span!(
                    stringify!(#name),
                    #(?#debug_input_name),*
                )
            },

            // Per-judgmnet cache:
            {
                thread_local! {
                    static #cache: ::formality_core::judgment::JudgmentCache<__JudgmentStruct, #output_ty> = Default::default()
                }
                &#cache
            },

            // Input:
            #input.clone(),

            // Execute rules:
            |input: __JudgmentStruct| {
                let mut #output: ::formality_core::Map<#output_ty, ::formality_core::judgment::ProofTree> = ::formality_core::Map::new();

                #failed_rules.clear();

                #[allow(unused)]
                let #input_string = format!("{:?}", input);
                #rules
                #output
            },
        );

        if !#output.is_empty() {
            ::formality_core::ProvenSet::proven(#output)
        } else {
            ::formality_core::ProvenSet::failed_rules(
                &#input,
                ::formality_core::judgment::FailureLocation::caller(),
                #failed_rules,
            )
        }
    }
}

fn emit_assertions(judgment: &Judgment) -> TokenStream {
    let input_name = judgment.input_names();
    let assert_expr = judgment.assertions();

    let assertions = assert_expr
        .iter()
        .fold(TokenStream::new(), |mut stream, expr| {
            let span = expr.span();
            stream.extend(quote_spanned!(span=> ::formality_core::judgment::JudgmentAssertion::assert(#expr, stringify!(#expr));));
            stream
        });

    quote! {
        {
            #(
                #[allow(unused_variables)]
                let #input_name = &#input_name;
            )*
            #assertions
        }
    }
}

fn emit_trivials(judgment: &Judgment) -> TokenStream {
    let trivial_result = internal_ident("trivial_result");
    let file = internal_ident("file");
    let line = internal_ident("line");
    let column = internal_ident("column");
    let proof_tree = internal_ident("proof_tree");

    judgment
        .body
        .trivials
        .iter()
        .fold(TokenStream::new(), |mut stream, trivial| {
            let span = trivial.span;
            let expr = &trivial.hypothesis;
            let result = &trivial.conclusion;
            stream.extend(quote_spanned!{span=>
                                         // Trivial cases are an (important) optimization that lets
                                         // you cut out all the normal rules.
                                         if #expr {
                                             let #trivial_result = #result;
                                             let (#file, #line, #column) = (file!(), line!(), column!());
                                             let #proof_tree = ::formality_core::judgment::ProofTree::with_all(
                                                 format!("trivial, as {} is true: {:?}", stringify!(#expr), #trivial_result),
                                                 Default::default(),
                                                 None,
                                                 #file,
                                                 #line,
                                                 #column,
                                                 Default::default(),
                                             );
                                             return ::formality_core::ProvenSet::singleton((#trivial_result, #proof_tree));
                                         }
            });
            stream
        })
}

fn emit_rules(judgment: &Judgment) -> TokenStream {
    let rules = judgment
        .body
        .rules
        .iter()
        .map(|rule| emit_rule(judgment, rule));

    quote! {
        #(#rules)*
    }
}

fn emit_rule(judgment: &Judgment, rule: &Rule) -> TokenStream {
    let input_names = judgment.input_names();
    let judgment_name = judgment.name();
    let match_default = !rule.has_commit_point();

    let child_proof_trees = internal_ident("child_proof_trees");
    let matched = internal_ident("__matched");

    let premises = emit_premises(rule.premises.clone(), &rule.label.name, &child_proof_trees);
    let token_stream = emit_match(judgment, rule, premises);

    quote! {
        {
            if let Some(__JudgmentStruct(#(#input_names),*)) = Some(&input) {
                let __judgment_name = stringify!(#judgment_name);
                let __attributes: Vec<(String, String)> = vec![
                    #((stringify!(#input_names).to_string(), format!("{:?}", #input_names))),*
                ];
                let mut #matched = #match_default;
                #token_stream
            }
        };
    }
}

fn emit_match(judgment: &Judgment, rule: &Rule, premises: TokenStream) -> TokenStream {
    let judgment_name = judgment.name();
    let rule_name = &rule.label.name;
    let child_proof_trees = internal_ident("child_proof_trees");

    let token_stream = quote! {
        tracing::trace_span!("matched rule", rule = #rule_name, judgment = stringify!(#judgment_name)).in_scope(|| {
            tracing::debug!("matched rule {:?}", #rule_name);
            #[allow(unused_mut)]
            let mut #child_proof_trees: Vec<::formality_core::judgment::ProofTree> = Vec::new();

            #premises
        });
    };

    rule.conclusion
        .patterns
        .iter()
        .zip(&judgment.signature.arguments)
        .rev()
        .fold(
            token_stream,
            |acc, (binding, Argument { name, ty: _ })| match binding {
                Binding::Pattern {
                    pattern: Pat::Ident(syn::PatIdent { attrs:_, by_ref: _, mutability:_, ident, subpat: None }),
                } => {
                    quote! { { let #ident = #name; #acc }; }
                }
                Binding::Pattern { pattern } => {
                    let ty = binding.ty();
                    quote! {
                        if let Some(#pattern) = &::formality_core::Downcast::downcast::<#ty>(#name) {
                            #acc
                        };
                    }
                }
                Binding::Identifier { identifier, ty } => {
                    quote! {
                        if let Some(#identifier) = &::formality_core::Downcast::downcast::<#ty>(#name) {
                            #acc
                        };
                    }
                }
            },
        )
}

/// Emits code for all premises in `premises`.
///
/// Pops the first premise from `premises` and dispatches to the appropriate emit function based on its [`PremiseKind`].
/// Those emit functions recursively call this function with the remaining
/// premises, generating code until `premises` is empty.
///
/// When `premises` is empty, an empty [`TokenStream`] is returned.
fn emit_premises(mut premises: Premises, rule_name: &LitStr, proof_trees: &Ident) -> TokenStream {
    let Some(premise) = premises.pop_front() else {
        return TokenStream::new();
    };

    let state = PremiseContext {
        span: premise.span,
        rule_name,
        proof_trees,
        commit_point: emit_commit_point(premise.has_commit_point()),
        remaining_premises: premises,
    };

    match premise.kind {
        PremiseKind::Assert(assert) => emit_assert(assert, state),
        PremiseKind::IfLet(if_let) => emit_if_let(if_let, state),
        PremiseKind::If(if_) => emit_if(if_, state),
        PremiseKind::ForAll(for_all) => emit_for_all(for_all, state),
        PremiseKind::Fail(fail) => emit_fail(fail, state),
        PremiseKind::Implication(implication) => emit_implication(implication, state),
        PremiseKind::Let(let_) => emit_let(let_, state),
        PremiseKind::Comprehension(_) => {
            unreachable!("Comprehension is consumed during the lowering phase")
        }
        PremiseKind::In(in_) => emit_in(in_, state),
        PremiseKind::Scope(scope) => emit_scope(scope, state),
        PremiseKind::Collect(collect) => emit_collect(collect, state),
    }
}

pub(crate) fn emit_assert(
    assert: AssertPremise,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point,
        remaining_premises: rest,
    }: PremiseContext,
) -> TokenStream {
    let body = emit_premises(rest, rule_name, proof_trees);
    let expression = &assert.expression;

    quote_spanned! {span=>
                    assert!(#expression);
                    #commit_point
                    #body
    }
}

pub(crate) fn emit_if_let(
    if_let: IfLet,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point,
        remaining_premises: rest,
    }: PremiseContext,
) -> TokenStream {
    let body = emit_premises(rest, rule_name, proof_trees);
    let record_failure = emit_record_failure(rule_name, span);

    let expr = &if_let.expression;
    let p = &if_let.pattern;

    let value = internal_ident("value");
    let err = internal_ident("e");
    let cause = internal_ident("cause");

    quote_spanned! {span=>
        match ::formality_core::judgment::try_catch(|| Ok(#expr)) {
            Ok(#value) => {
                if let #p = &#value {
                    #commit_point
                    #body
                } else {
                    let #cause = ::formality_core::judgment::RuleFailureCause::IfLetDidNotMatch {
                        pattern: stringify!(#p).to_string(),
                        value: format!("{:?}", #value),
                    };
                    #record_failure
                }
            }
            Err(#err) => {
                let #cause = #err;
                #record_failure
            }
        }
    }
}

pub(crate) fn emit_if(
    if_: If,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point,
        remaining_premises: rest,
    }: PremiseContext,
) -> TokenStream {
    let body = emit_premises(rest, rule_name, proof_trees);
    let record_failure = emit_record_failure(rule_name, span);

    let (identifiers, expressions, cond) = if_helper(&if_.expression);
    let origcond = &if_.expression;

    let if_then = internal_ident("if_then");
    let cause = internal_ident("cause");

    quote_spanned! {span=>
        #(
            let #identifiers = #expressions;
        )*
        let #if_then = ::formality_core::judgment::IfThen::new(
            stringify!(#origcond),
            vec![
                #(
                    (
                        stringify!(#expressions),
                        ::formality_core::judgment::DebugString::new(#identifiers),
                    ),
                )*
            ],
        );
        #[allow(unused_braces)]
        if {
            #cond
        } {
            #proof_trees.push(::formality_core::judgment::ProofTree::leaf(format!("{:?}", #if_then)));
            #commit_point
            #body
        } else {
            let #cause = ::formality_core::judgment::RuleFailureCause::IfFalse(#if_then);
            #record_failure
        };
    }
}

fn if_helper(expression: &Expr) -> (Vec<Ident>, Vec<&Expr>, TokenStream) {
    match &expression {
        Expr::Call(expr_call) => if_helper_call(expr_call),
        Expr::MethodCall(expr_method) => if_helper_method_call(expr_method),
        Expr::Binary(expr_binary) => if_helper_binary(expr_binary),
        Expr::Unary(expr_unary) => if_helper_unary(expr_unary),
        _ => (vec![], vec![], quote! { #expression }),
    }
}

fn if_helper_call(expr_call: &ExprCall) -> (Vec<Ident>, Vec<&Expr>, TokenStream) {
    let (identifiers, expressions): (Vec<_>, Vec<_>) = expr_call
        .args
        .iter()
        .enumerate()
        .map(|(i, arg)| (internal_ident(&format!("arg{i}")), arg))
        .unzip();

    let ident = &expr_call.func;
    let condition = quote! { #ident(#(#identifiers,)*) };

    (identifiers, expressions, condition)
}

fn if_helper_method_call(
    expr_method_call: &ExprMethodCall,
) -> (Vec<Ident>, Vec<&Expr>, TokenStream) {
    if matches!(expr_method_call.receiver.as_ref(), Expr::Path(_)) {
        let receiver = internal_ident("arg0");
        let method = &expr_method_call.method;
        let (mut args, mut expressions): (Vec<_>, Vec<_>) = expr_method_call
            .args
            .iter()
            .zip(1..)
            .map(|(arg, i)| (internal_ident(&format!("arg{i}")), arg))
            .unzip();

        let stream = quote! { #receiver.#method(#(#args,)*)};
        args.insert(0, receiver);
        expressions.insert(0, &expr_method_call.receiver);

        (args, expressions, stream)
    } else {
        (vec![], vec![], quote! { #expr_method_call })
    }
}

fn if_helper_binary(expr_binary: &ExprBinary) -> (Vec<Ident>, Vec<&Expr>, TokenStream) {
    // TODO: Add support for arbiraray expressions on the left and right.
    if matches!(
        expr_binary.op,
        BinOp::Ne(_) | BinOp::Eq(_) | BinOp::Lt(_) | BinOp::Le(_) | BinOp::Gt(_) | BinOp::Ge(_)
    ) && matches!(
        (expr_binary.left.as_ref(), expr_binary.right.as_ref()),
        (Expr::Path(_), Expr::Path(_))
    ) {
        let left = internal_ident("arg0");
        let right = internal_ident("arg1");
        let expressions = vec![expr_binary.left.as_ref(), expr_binary.right.as_ref()];

        let op = &expr_binary.op;
        let stream = quote! { #left #op #right };

        (vec![left, right], expressions, stream)
    } else {
        (vec![], vec![], expr_binary.to_token_stream())
    }
}

fn if_helper_unary(expr_unary: &ExprUnary) -> (Vec<Ident>, Vec<&Expr>, TokenStream) {
    if matches!(expr_unary.op, UnOp::Not(_)) {
        let (identifiers, expressions, stream) = if_helper(&expr_unary.expr);
        (identifiers, expressions, quote! { !#stream })
    } else {
        (vec![], vec![], expr_unary.to_token_stream())
    }
}

pub(crate) fn emit_for_all(
    for_all: ForAll,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point,
        remaining_premises: rest,
    }: PremiseContext,
) -> TokenStream {
    let item_proof_trees = internal_ident("item_proof_trees");
    let inner = emit_premises(for_all.body, rule_name, &item_proof_trees);
    let body = emit_premises(rest, rule_name, proof_trees);

    let collection = &for_all.collection;
    let loop_var = &for_all.identifier;
    let with_var = &for_all.state;

    let next_carried_and_proof = internal_ident("next_carried_and_proof");
    let collection_var = internal_ident("collection");
    let alternatives = internal_ident("alternatives");
    let next_alternatives = internal_ident("next_alternatives");
    let attributes = internal_ident("attributes");
    let file = internal_ident("file");
    let line = internal_ident("line");
    let column = internal_ident("column");
    let loop_carried = internal_ident("loop_carried");
    let for_all_proof_trees = internal_ident("for_all_proof_trees");
    let next_carried = internal_ident("next_carried");
    let next_proof = internal_ident("next_proof");
    let proofs = internal_ident("proofs");
    let len = internal_ident("len");

    let collection_span = collection.span();
    let debug_information = quote_spanned!(collection_span=> (file!(), line!(), column!()));

    quote_spanned! {span=>
        {
            let #collection_var = #collection;
            let (#file, #line, #column) = #debug_information;

            let mut #alternatives = ::formality_core::Map::new();
            ::formality_core::judgment::insert_smallest_proof(
                &mut #alternatives,
                (#(#with_var.clone(),)*),
                ::formality_core::judgment::ProofTree::new("for_all", None, vec![]),
            );
            for #loop_var in #collection_var {
                let mut #next_alternatives = ::formality_core::Map::new();
                for (#loop_carried, #for_all_proof_trees) in #alternatives {
                    let #loop_var = Clone::clone(&#loop_var);
                    #[allow(unused)]
                    let (#(#with_var,)*) = &#loop_carried;

                    let #attributes = vec![("item".to_string(), format!("{:?}", #loop_var))];
                    let mut #item_proof_trees = vec![];
                    let mut #next_carried_and_proof = vec![];
                    #inner

                    for (#next_carried, #next_proof) in #next_carried_and_proof {
                        let mut #proofs = #for_all_proof_trees.children.clone();
                        #proofs.push(::formality_core::judgment::ProofTree::with_all(
                            "for_all",
                            #attributes.clone(),
                            None,
                            &#file[..],
                            #line,
                            #column,
                            #next_proof,
                        ));
                        ::formality_core::judgment::insert_smallest_proof(
                            &mut #next_alternatives,
                            #next_carried,
                            ::formality_core::judgment::ProofTree::new("for_all", None, #proofs),
                        );
                    }
                }
                #alternatives = #next_alternatives;
                if #alternatives.is_empty() {
                    break;
                }
            }

            for (#loop_carried, #for_all_proof_trees) in #alternatives {
                #[allow(unused)]
                let (#(#with_var,)*) = &#loop_carried;

                let #len = #proof_trees.len();
                #proof_trees.push(#for_all_proof_trees);
                #commit_point
                #body
                #proof_trees.truncate(#len);
            }
        };
    }
}

pub(crate) fn emit_fail(
    fail: Fail,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point: _,
        remaining_premises: _,
    }: PremiseContext,
) -> TokenStream {
    let record_failure = emit_record_failure(rule_name, span);

    let fmt = &fail.message;
    let arg = &fail.expressions;

    let cause = internal_ident("cause");
    let matched = internal_ident("__matched");
    let message = internal_ident("message");

    quote! {
        {
            #[allow(unused_variables)]
            let _ = &#proof_trees;
            let #message = format!(#fmt #(, #arg)*);
            #[allow(unused_assignments)]
            { #matched = true; }
            let #cause = ::formality_core::judgment::RuleFailureCause::ExplicitFailure { message: #message };
            #record_failure
        }
    }
}

pub(crate) fn emit_let(
    let_: Let,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point,
        remaining_premises: rest,
    }: PremiseContext,
) -> TokenStream {
    let body = emit_premises(rest, rule_name, proof_trees);
    let record_failure = emit_record_failure(rule_name, span);

    let expression = &let_.expression;
    let t = &let_.binding.ty();
    let p = match &let_.binding {
        Binding::Pattern { pattern } => quote! { #pattern },
        Binding::Identifier { identifier, ty: _ } => quote! { #identifier },
    };

    let proof_tree = internal_ident("proof_tree");
    let p_var = internal_ident("p");
    let e = internal_ident("e");
    let cause = internal_ident("cause");

    quote_spanned! {span=>
        match ::formality_core::judgment::try_catch::<#t>(|| Ok(#expression)) {
            Ok(#p_var) => {
                let #proof_tree = ::formality_core::judgment::ProofTree::leaf(format!("{} = {:?}", stringify!(#p), #p_var));
                let #p = &#p_var;
                #proof_trees.push(#proof_tree);
                #commit_point
                #body
            }

            Err(#e) => {
                let #cause = #e;
                #record_failure
            }
        };
    }
}

pub(crate) fn emit_in(
    in_: In,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point,
        remaining_premises: rest,
    }: PremiseContext,
) -> TokenStream {
    let body = emit_premises(rest, rule_name, proof_trees);
    let record_failure = emit_record_failure(rule_name, span);

    let expression = &in_.expression;
    let pattern = &in_.pattern;

    let e = internal_ident("e");
    let value = internal_ident("value");
    let proof_tree = internal_ident("proof_tree");
    let len = internal_ident("len");
    let cause = internal_ident("cause");

    quote_spanned! {span=>
        if let Err(#e) = ::formality_core::judgment::member_of(
            #expression,
            || stringify!(#expression).to_string(),
            |(#value, #proof_tree)| {
                let #pattern = &#value;

                // Remember the size of the child proof tree stack
                let #len = #proof_trees.len();

                // Push this child proof tree
                #proof_trees.push(#proof_tree);

                #commit_point
                #body

                // Restore the original child proof tree stack; note that there may be multiple entries
                // in case "non-iterative" steps like `(let ...)` and `(if ...)` are interspersed.
                assert!(#proof_trees.len() > #len);
                #proof_trees.truncate(#len);
            },
        ) {
            let #cause = #e;
            #record_failure
        }
    }
}

pub(crate) fn emit_implication(implication: Implication, state: PremiseContext) -> TokenStream {
    if ast::is_unit_pattern(&implication.conclusion) {
        emit_implication_unit(implication, state)
    } else {
        emit_implication_general(implication, state)
    }
}

/// Special case for `(expr => ())` - since `()` is a singleton type, there's at most
/// one successful path. This avoids the closure in `each_proof`, which makes borrowing
/// easier in the judgment body.
fn emit_implication_unit(
    implication: Implication,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point,
        remaining_premises: rest,
    }: PremiseContext,
) -> TokenStream {
    let record_failure = emit_record_failure(rule_name, span);
    let body = emit_premises(rest, rule_name, proof_trees);

    let i = &implication.hypothesis;

    let proof_tree = internal_ident("proof_tree");
    let err = internal_ident("e");
    let cause = internal_ident("cause");

    quote_spanned! {span=>
        match ::formality_core::judgment::CheckProven::check_proven(
            #i,
        ) {
            Ok(#proof_tree) => {
                #proof_trees.push(#proof_tree);
                #commit_point
                #body
            }
            Err(#err) => {
                let #cause = #err;
                #record_failure
            }
        }
    }
}

fn emit_implication_general(
    implication: Implication,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point,
        remaining_premises: rest,
    }: PremiseContext,
) -> TokenStream {
    let record_failure = emit_record_failure(rule_name, span);
    let body = emit_premises(rest, rule_name, proof_trees);

    let i = &implication.hypothesis;
    let p = &implication.conclusion;

    let e = internal_ident("e");
    let value = internal_ident("value");
    let proof_tree = internal_ident("proof_tree");
    let len = internal_ident("len");
    let cause = internal_ident("cause");

    quote_spanned! {span=>
        if let Err(#e) = ::formality_core::judgment::EachProof::each_proof(
            #i,
            |(#value, #proof_tree)| {
                #[allow(irrefutable_let_patterns)]
                if let #p = &#value {
                    // Remember the size of the child proof tree stack
                    let #len = #proof_trees.len();

                    // Push this child proof tree
                    #proof_trees.push(#proof_tree);

                    #commit_point
                    #body

                    // Restore the original child proof tree stack; note that there may be multiple entries
                    // in case "non-iterative" steps like `(let ...)` and `(if ...)` are interspersed.
                    assert!(#proof_trees.len() > #len);
                    #proof_trees.truncate(#len);
                } else {
                    let #cause = ::formality_core::judgment::RuleFailureCause::IfLetDidNotMatch {
                        pattern: stringify!(#p).to_string(),
                        value: format!("{:?}", #value),
                    };
                    #record_failure
                }
            },
        ) {
            let #cause = #e;
            #record_failure
        }

    }
}

pub(crate) fn emit_scope(
    scope: Scope,
    PremiseContext {
        span,
        rule_name,
        proof_trees,
        commit_point,
        remaining_premises: rest,
    }: PremiseContext,
) -> TokenStream {
    let inner_proof_trees = scope
        .inner_proof_trees()
        .expect("is availabel when lowered")
        .clone();
    let scope_proofs = scope
        .scope_proofs()
        .expect("is availabel when lowered")
        .clone();

    let inner = emit_premises(scope.body, rule_name, &inner_proof_trees);
    let body = emit_premises(rest, rule_name, proof_trees);
    let record_failure = emit_record_failure(rule_name, span);

    let expression = &scope.expression;
    let inside = &scope.inside;
    let with_var = &scope.state;

    let e = internal_ident("e");
    let cause = internal_ident("cause");
    let scope_var = internal_ident("scope");
    let values = internal_ident("values");
    let leave_proof_tree = internal_ident("leave_proof_tree");
    let len = internal_ident("len");
    let scope_proof_trees = internal_ident("scope_proof_trees");
    let inside_var = internal_ident("inside");

    quote_spanned! {span=>
        match ::formality_core::judgment::try_catch(|| Ok(#expression)) {
            Err(#e) => {
                let #cause = #e;
                #record_failure
            }

            Ok((#scope_var, #inside_var)) => {
                // Prove the nested conditions. They see what is inside the scope
                // (and, being in a block, what they bind ends with it). Collect
                // each proof's values for the `with` variables.
                let mut #scope_proofs = vec![];
                {
                    #[allow(unused_variables)]
                    let #inside = &#inside_var;
                    #[allow(unused_mut)]
                    let mut #inner_proof_trees: Vec<::formality_core::judgment::ProofTree> = Vec::new();
                    #inner
                }

                // Leave the scope with each, and continue with what comes out.
                for (#values, #inner_proof_trees) in #scope_proofs {
                    if let Err(#e) = ::formality_core::judgment::EachProof::each_proof(
                        ::formality_core::judgment::Scope::leave(&#scope_var, #values),
                        |(#values, #leave_proof_tree)| {
                            #[allow(unused_variables)]
                            let (#(#with_var,)*) = &#values;

                            let #len = #proof_trees.len();

                            let mut #scope_proof_trees = #inner_proof_trees.clone();
                            #scope_proof_trees.push(#leave_proof_tree);
                            #proof_trees.push(::formality_core::judgment::ProofTree::new(
                                "scope",
                                None,
                                #scope_proof_trees,
                            ));

                            #commit_point
                            #body

                            assert!(#proof_trees.len() > #len);
                            #proof_trees.truncate(#len);
                        },
                    ) {
                        let #cause = #e;
                        #record_failure
                    }
                }
            }
        };
    }
}

fn emit_record_failure(rule_name: &LitStr, span: Span) -> TokenStream {
    let file = internal_ident("file");
    let line = internal_ident("line");
    let column = internal_ident("column");
    let cause = internal_ident("cause");
    let failed_rules = internal_ident("failed_rules");
    let matched = internal_ident("__matched");

    quote_spanned! {span=>
        let #file = file!();
        let #line = line!();
        let #column = column!();

        if #matched {
            tracing::debug!(
                "rule {rn} failed because {cause} ({file}:{line}:{column})",
                rn = #rule_name,
                cause = #cause,
                file = #file,
                line = #line,
                column = #column,
            );
            #failed_rules.insert(
                ::formality_core::judgment::FailedRule {
                    rule_name: Some(#rule_name.to_string()),
                    file: #file.to_string(),
                    line: #line,
                    column: #column,
                    cause: #cause,
                }
            );
        } else {
            tracing::trace!(
                "rule {rn} failed because {cause} ({file}:{line}:{column})",
                rn = #rule_name,
                cause = #cause,
                file = #file,
                line = #line,
                column = #column,
            );
        };
    }
}

fn emit_collect(collect: Collect, state: PremiseContext) -> TokenStream {
    match collect {
        Collect::Judgment {
            judgment_name,
            result_value,
        } => emit_collect_judgment(judgment_name, result_value, state.rule_name),
        Collect::Scope {
            scope_proofs,
            with_var,
            inner_proof_trees,
        } => {
            let span = state.span;
            quote_spanned! (span=> #scope_proofs.push(((#(#with_var.clone(),)*), #inner_proof_trees.clone())); )
        }
        Collect::Loop {
            next,
            with_var,
            item_proof_trees,
        } => {
            let span = state.span;
            quote_spanned! (span=> #next.push(((#(#with_var.clone(),)*), #item_proof_trees.clone())); )
        }
    }
}

fn emit_collect_judgment(
    judgment_name: Ident,
    result_value: Expr,
    rule_name: &LitStr,
) -> TokenStream {
    let span = rule_name.span();

    let output = internal_ident("output");
    let child_proof_trees = internal_ident("child_proof_trees");
    let file = internal_ident("file");
    let line = internal_ident("line");
    let column = internal_ident("column");
    let attributes = internal_ident("attributes");
    let proof_tree = internal_ident("proof_tree");
    let result = internal_ident("result");

    let location =
        quote_spanned! (span=> let (#file, #line, #column) = (file!(), line!(), column!()););

    quote! {
        {
            let #result = ::formality_core::Upcast::upcast(#result_value);
            let mut #attributes = __attributes.clone();
            #attributes.push(("result".to_string(), format!("{:?}", #result)));
            #location
            let #proof_tree = ::formality_core::judgment::ProofTree::with_all(
                __judgment_name,
                #attributes,
                Some(#rule_name),
                #file,
                #line,
                #column,
                #child_proof_trees.clone(),
            );
            tracing::debug!("produced {:?} from rule {:?} in judgment {:?}", #result, #rule_name, stringify!(#judgment_name));
            ::formality_core::judgment::insert_smallest_proof(&mut #output, #result, #proof_tree);
        };
    }
}

fn emit_commit_point(emit: bool) -> TokenStream {
    let matched = internal_ident("__matched");
    if emit {
        quote! { #matched = true; }
    } else {
        TokenStream::new()
    }
}
