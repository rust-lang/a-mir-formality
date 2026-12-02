use formality_core::judgment::{FailureLocation, ProofTree, Scope};
use formality_core::{cast_impl, ProvenSet};
use formality_macros::judgment_fn;

fn main() {}

#[derive(Ord, PartialOrd, Eq, PartialEq, Clone, Debug, Hash)]
struct Num(u32);

cast_impl!(Num);

/// A scope in which numbers are `offset` higher. Only numbers above
/// `2 * offset` can leave it.
struct Raised {
    offset: u32,
}

/// Enter the scope: inside is `num`, raised.
fn raise(num: &Num, offset: u32) -> (Raised, Num) {
    (Raised { offset }, Num(num.0 + offset))
}

impl Scope<(Num,)> for Raised {
    fn leave(&self, (n,): (Num,)) -> ProvenSet<(Num,)> {
        if n.0 > 2 * self.offset {
            let lowered = Num(n.0 - self.offset);
            ProvenSet::singleton(((lowered,), ProofTree::leaf("lowered")))
        } else {
            ProvenSet::failed(
                "leave",
                FailureLocation::caller(),
                format!("{n:?} cannot leave a scope raised by {}", self.offset),
            )
        }
    }
}

fn successors(n: &Num) -> Vec<Num> {
    vec![Num(n.0 + 1), Num(n.0 + 2)]
}

judgment_fn! {
    /// The successors of `num`, computed in a scope raised by 10.
    fn raised_successors(
        num: Num,
    ) => Num {
        debug(num)

        (
            (scope(raise(num, 10) => num) with(next)
                (next in successors(num))!)
            // `num` is the input again, `next` has left the scope
            (if next.0 > num.0)
            --------------------------------------- ("successors")
            (raised_successors(num) => next)
        )
    }
}
