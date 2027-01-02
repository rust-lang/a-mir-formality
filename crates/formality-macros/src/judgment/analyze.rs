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

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CommitPointStatus {
    Present,
    Absent,
}

impl CommitPointStatus {
    #[must_use]
    pub const fn is_present(self) -> bool {
        matches!(self, Self::Present)
    }

    #[must_use]
    pub const fn from_bool(has_commit_point: bool) -> Self {
        if has_commit_point {
            Self::Present
        } else {
            Self::Absent
        }
    }

    /// Returns [`CommitPointStatus::Present`] if either `self` or `other` is [`CommitPointStatus::Present`].
    ///
    /// Otherwise, returns [`CommitPointStatus::Absent`].
    pub const fn or(self, other: Self) -> Self {
        if self.is_present() || other.is_present() {
            Self::Present
        } else {
            Self::Absent
        }
    }
}

/// Validates the placement of the commit-point (`!`) marker in a [`Premises`] list.
///
/// Returns:
/// - `Ok(CommitPointStatus::Present)` if a commit point (`!`) is present at
///   the current rule level and no commit-point rules are violated.
/// - `Ok(CommitPointStatus::Absent)` if no commit point (`!`) is present at
///   the current rule level.
/// - `Err` if a commit-point rule is violated.
///
/// Enforced rules:
/// - At most one commit point (`!`) may appear in the current rule-level
///   premise list.
/// - A commit point (`!`) may not appear inside a nested premise group, such
///   as `for_all` or `scope`.
fn check_commit_point(premises: &Premises) -> syn::Result<CommitPointStatus> {
    premises
        .into_iter()
        .try_fold(CommitPointStatus::Absent, |found_commit_point, premise| {
            let premise_commit_point = CommitPointStatus::from_bool(premise.has_commit_point());

            if found_commit_point.is_present() && premise_commit_point.is_present() {
                return Err(syn::Error::new(
                    premise.span,
                    "Multiple commit points (!) in rule. At most one commit point possible.",
                ));
            }

            let nested_commit_point_status = match &premise.kind {
                PremiseKind::ForAll(for_all) => check_commit_point(&for_all.body)?,
                PremiseKind::Scope(scope) => check_commit_point(&scope.body)?,
                _ => CommitPointStatus::Absent,
            };

            let nested_commit_point_error = match (&premise.kind, nested_commit_point_status) {
                (PremiseKind::ForAll(_), CommitPointStatus::Present) => {
                    Some("A match commit point `!` cannot be nested in a `for_all`.")
                }
                (PremiseKind::Scope(_), CommitPointStatus::Present) => {
                    Some("A match commit point `!` cannot be nested in a `scope`.")
                }
                _ => None,
            };

            if let Some(message) = nested_commit_point_error {
                return Err(syn::Error::new(premise.span, message));
            }

            Ok(found_commit_point.or(premise_commit_point))
        })
}
