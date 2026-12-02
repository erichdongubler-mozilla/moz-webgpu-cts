//! Holds the [`Expected`] property type.

use std::{
    fmt::{self, Debug, Display, Formatter},
    num::NonZeroUsize,
    ops::{BitOr, BitOrAssign},
};

use enumset::{EnumSet, EnumSetType};
use serde::Serialize;

/// A non-empty set of expected outcomes in a [`Test`] or [`Subtest`]. See also the `expected`
/// entry in [WPT upstream documentation].
///
/// [WPT upstream]: https://web-platform-tests.org/tools/wptrunner/docs/expectation.html#web-platform-tests-metadata
///
/// The default expected test outcome is a "good" outcome, where testing passes. The `Out` type
/// parameter should return this value in its implementation of `Default`.
///
/// Internally, this type is represented as a computationally efficient bitset.
///
/// [`Test`]: crate::metadata::Test
/// [`Subtest`]: crate::metadata::Subtest
#[derive(Clone, Copy, Serialize)]
pub struct Expected<Out>(EnumSet<Out>)
where
    Out: EnumSetType;

impl<Out> Default for Expected<Out>
where
    Out: Default + EnumSetType,
{
    fn default() -> Self {
        Self::permanent(Out::default())
    }
}

impl<Out> Expected<Out>
where
    Out: EnumSetType,
{
    /// Returns [`None`] if `outcomes` is empty.
    #[track_caller]
    pub fn new(outcomes: EnumSet<Out>) -> Option<Self> {
        (!outcomes.is_empty()).then_some(Self(outcomes))
    }

    pub fn permanent(outcome: Out) -> Self {
        Self(EnumSet::from_iter([outcome]))
    }

    #[track_caller]
    pub fn intermittent(outcomes: EnumSet<Out>) -> Option<Self> {
        if outcomes.len() <= 1 {
            None
        } else {
            Some(Self::new(outcomes).unwrap())
        }
    }

    pub fn inner(&self) -> EnumSet<Out> {
        let Self(inner) = self;
        *inner
    }

    pub fn len(&self) -> NonZeroUsize {
        self.inner()
            .len()
            .try_into()
            .expect("invariant violation: empty `Expected`")
    }

    pub fn is_permanent(&self) -> bool {
        self.len().get() == 1
    }

    pub fn as_permanent(&self) -> Option<Out> {
        self.is_permanent().then(|| self.iter().next().unwrap())
    }

    pub fn iter(&self) -> impl Iterator<Item = Out> {
        self.inner().iter()
    }

    pub fn is_disjoint(&self, rep: EnumSet<Out>) -> bool {
        self.inner().is_disjoint(rep)
    }

    pub fn is_superset(&self, rep: &Self) -> bool
    where
        Out: std::fmt::Debug + Default + EnumSetType,
    {
        self.inner().is_superset(rep.inner())
    }
}

impl<Out> Display for Expected<Out>
where
    Out: Display + EnumSetType,
{
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        if let Some(perma) = self.as_permanent() {
            write!(f, "{perma}")
        } else {
            f.debug_list()
                .entries({
                    struct Debug<T>(T)
                    where
                        T: Fn(&mut Formatter<'_>) -> fmt::Result;

                    impl<T> fmt::Debug for Debug<T>
                    where
                        T: Fn(&mut Formatter<'_>) -> fmt::Result,
                    {
                        fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
                            self.0(f)
                        }
                    }

                    self.iter().map(|out| Debug(move |f| write!(f, "{out}")))
                })
                .finish()
        }
    }
}

impl<Out> Debug for Expected<Out>
where
    Out: Debug + EnumSetType,
{
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        f.debug_list().entries(self.iter()).finish()
    }
}

impl<Out> BitOr for Expected<Out>
where
    Out: EnumSetType,
{
    type Output = Self;

    fn bitor(self, rhs: Self) -> Self::Output {
        let Self(lhs) = self;
        let Self(rhs) = rhs;

        Self(lhs | rhs)
    }
}

impl<Out> BitOrAssign for Expected<Out>
where
    Out: EnumSetType,
{
    fn bitor_assign(&mut self, rhs: Self) {
        *self = *self | rhs;
    }
}

impl<Out> BitOr<EnumSet<Out>> for Expected<Out>
where
    Out: EnumSetType,
{
    type Output = Self;

    fn bitor(self, rhs: EnumSet<Out>) -> Self::Output {
        let Self(lhs) = self;

        Self(lhs | rhs)
    }
}

impl<Out> BitOrAssign<EnumSet<Out>> for Expected<Out>
where
    Out: EnumSetType,
{
    fn bitor_assign(&mut self, rhs: EnumSet<Out>) {
        *self = *self | rhs;
    }
}

impl<Out> BitOr<Out> for Expected<Out>
where
    Out: EnumSetType,
{
    type Output = Self;

    fn bitor(self, rhs: Out) -> Self::Output {
        let Self(lhs) = self;

        Self(lhs | rhs)
    }
}

impl<Out> BitOrAssign<Out> for Expected<Out>
where
    Out: EnumSetType,
{
    fn bitor_assign(&mut self, rhs: Out) {
        *self = *self | rhs;
    }
}

impl<Out> PartialEq for Expected<Out>
where
    Out: EnumSetType + Eq,
{
    fn eq(&self, other: &Self) -> bool {
        self.inner() == other.inner()
    }
}

impl<Out> PartialEq<Out> for Expected<Out>
where
    Out: EnumSetType + Eq,
{
    fn eq(&self, other: &Out) -> bool {
        self.inner() == *other
    }
}

impl<Out> Eq for Expected<Out> where Out: EnumSetType + Eq {}
