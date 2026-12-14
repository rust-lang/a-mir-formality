use crate::judgment::ast::{Ast, PremiseKind, Premises, Rule};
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
    check_commit_point(&rule.premises)?;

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

/// Check that all rules regarding match commit points are fulfilled in a [`Premises`].
/// The rules are:
/// - in a rule at most one commit point (!) can exists
/// - a commit point can not exists inside a nested premise such as the bodies of `for_all` or `scope`
fn check_commit_point(premises: &Premises) -> syn::Result<bool> {
    premises
        .into_iter()
        .try_fold(false, |found_commit_point, premise| {
            let has_commit_point = premise.has_commit_point();

            if found_commit_point && has_commit_point {
                return Err(syn::Error::new(
                    premise.span,
                    "Multiple commit points (!) in rule. At most one commit point possible.",
                ));
            }

            let nested_commit_point_error = match &premise.kind {
                PremiseKind::ForAll(for_all) => check_commit_point(&for_all.body)?
                    .then_some("A match commit point `!` cannot be nested in a `for_all`."),
                PremiseKind::Scope(scope) => check_commit_point(&scope.body)?
                    .then_some("A match commit point `!` cannot be nested in a `scope`."),
                _ => None,
            };

            if let Some(message) = nested_commit_point_error {
                return Err(syn::Error::new(premise.span, message));
            }

            Ok(found_commit_point || has_commit_point)
        })
}
