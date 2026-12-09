use crate::judgment::ast::{Ast, Premise, PremiseKind, Rule};
use syn::spanned::Spanned;

/// Checks the judgment for semantical correctnes.
pub fn analyze(ast: Ast) -> syn::Result<Ast> {
    for rule in ast.rules() {
        check_rule(&ast, rule)?;
    }

    Ok(ast)
}

fn check_rule(ast: &Ast, rule: &Rule) -> syn::Result<()> {
    check_patterns_match(ast, rule)?;
    check_conclusion_matches(ast, rule)?;
    check_multiple_commit_points(rule)?;

    for premise in &rule.premises {
        check_premise(premise)?;
    }

    Ok(())
}

/// Check that the number of patterns in the conclusion matches the number of arguments in the judgment function.
fn check_patterns_match(ast: &Ast, rule: &Rule) -> syn::Result<()> {
    match rule
        .conclusion
        .patterns
        .len()
        .cmp(&ast.signature.arguments.len())
    {
        std::cmp::Ordering::Greater => Err(syn::Error::new(
            rule.conclusion.patterns.span(),
            "more patterns in rule than arguments on fn",
        )),
        std::cmp::Ordering::Less => Err(syn::Error::new(
            rule.conclusion.patterns.span(),
            "Fewer patterns in rule than arguments on fn.",
        )),
        std::cmp::Ordering::Equal => Ok(()),
    }
}

/// Checks that the name in the conclusion matches the name of the judgment function.
fn check_conclusion_matches(ast: &Ast, rule: &Rule) -> syn::Result<()> {
    if rule.conclusion.name == *ast.name() {
        Ok(())
    } else {
        Err(syn::Error::new(
            rule.conclusion.name.span(),
            format!(
                "Wrong name in the conclusion: Got {}, expected {}.",
                rule.conclusion.name,
                ast.name()
            ),
        ))
    }
}

fn check_multiple_commit_points(rule: &Rule) -> syn::Result<()> {
    if rule
        .premises
        .iter()
        .map(|p| if p.has_commit_point() { 1 } else { 0 })
        .sum::<usize>()
        > 1
    {
        return Err(syn::Error::new(
            rule.span,
            "Multiple commit points (!) in rule. At most one commit point possible.",
        ));
    }

    Ok(())
}

/// Perform various checks based on [Rule]
fn check_premise(premise: &Premise) -> syn::Result<()> {
    check_scoped_commit_point(premise)?;

    Ok(())
}

fn check_scoped_commit_point(premise: &Premise) -> syn::Result<()> {
    match &premise.kind {
        PremiseKind::ForAll(for_all) => {
            for p in &for_all.body {
                check_scoped_commit_point(p)?;
            }
        }

        PremiseKind::Scope(scope) => {
            if scope.body.iter().any(Premise::has_commit_point) {
                return Err(syn::Error::new(
                    premise.span,
                    "A match commit point `!` cannot be nested in a `scope`.",
                ));
            }
        }
        PremiseKind::Assert(_)
        | PremiseKind::IfLet(_)
        | PremiseKind::If(_)
        | PremiseKind::Fail(_)
        | PremiseKind::Implication(_)
        | PremiseKind::Let(_)
        | PremiseKind::Comprehension(_)
        | PremiseKind::In(_)
        | PremiseKind::Collect(_) => {}
    }

    Ok(())
}
