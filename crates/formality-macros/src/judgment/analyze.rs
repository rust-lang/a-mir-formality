use crate::judgment::ast::{Ast, Premise, PremiseKind, Rule};
use syn::spanned::Spanned;

pub fn analyze(ast: Ast) -> syn::Result<Ast> {
    for rule in ast.rules() {
        let _ = check_rule(&ast, rule)?;
    }

    Ok(ast)
}

fn check_rule(ast: &Ast, rule: &Rule) -> syn::Result<()> {
    let _ = check_patterns_match(&ast, rule)?;
    let _ = check_conclusion_matches(&ast, rule)?;
    let _ = check_premise(&ast, rule)?;

    Ok(())
}

/// Check that the number of patterns in the conclusion matches the number of arguments in the judgment function.
fn check_patterns_match(ast: &Ast, rule: &Rule) -> syn::Result<()> {
    if rule.conclusion.patterns.len() > ast.signature.arguments.len() {
        Err(syn::Error::new(
            rule.conclusion.patterns.span(),
            "more patterns in rule than arguments on fn",
        ))
    } else if rule.conclusion.patterns.len() < ast.signature.arguments.len() {
        Err(syn::Error::new(
            rule.conclusion.patterns.span(),
            "fewer patterns in rule than arguments on fn",
        ))
    } else {
        Ok(())
    }
}

/// Checks that the name in the conclusion matches the name of the judgment function.
fn check_conclusion_matches(ast: &Ast, rule: &Rule) -> syn::Result<()> {
    if rule.conclusion.name != *ast.name() {
        Err(syn::Error::new(
            rule.conclusion.name.span(),
            format!(
                "Wrong name in the conclusion: Got {}, expected {}",
                rule.conclusion.name,
                ast.name()
            ),
        ))
    } else {
        Ok(())
    }
}

/// Perform various checks based on [Rule]
fn check_premise(ast: &Ast, rule: &Rule) -> syn::Result<()> {
    for premise in &rule.premises.premises {
        let _ = check_scoped_commit_point(&ast, premise)?;
    }

    Ok(())
}

fn check_scoped_commit_point(ast: &Ast, premise: &Premise) -> syn::Result<()> {
    match &premise.kind {
        PremiseKind::ForAll(for_all) => {
            for p in &for_all.body.premises {
                check_scoped_commit_point(ast, p)?;
            }
        }

        PremiseKind::Scope(scope) => {
            if scope.body.premises.iter().any(|p| p.has_commit_point()) {
                return Err(syn::Error::new(
                    premise.span,
                    "a match commit point `!` cannot be nested in a `scope`",
                ));
            }
        }
        PremiseKind::Assert(_) => {}
        PremiseKind::IfLet(_) => {}
        PremiseKind::If(_) => {}
        PremiseKind::Fail(_) => {}
        PremiseKind::Implication(_) => {}
        PremiseKind::Let(_) => {}
        PremiseKind::Comprehension(_) => {}
        PremiseKind::In(_) => {}
        PremiseKind::Collect(_) => {}
    }

    Ok(())
}
