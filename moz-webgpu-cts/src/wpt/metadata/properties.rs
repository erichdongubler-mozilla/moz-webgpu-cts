//! WPT properties' value representation for `moz-webgpu-cts`.

use std::{
    collections::BTreeMap,
    fmt::Debug,
    ops::{Deref, Index, IndexMut},
};

use enum_map::EnumMap;
use itertools::Itertools;
use serde::Serialize;

use crate::wpt::metadata::{maybe_collapsed::MaybeCollapsed, BuildProfile, Platform};

pub use self::{
    // common::{CommonTestProp, CommonTestPropKind, CommonTestProps},
    disabled_string::DisabledString,
    expected::Expected,
    implementation_status::ImplementationStatus,
    prefs::PreferencesList,
};

mod common;
mod disabled_string;
mod expected;
mod implementation_status;
mod prefs;

/// A completely flat representation of [`NormalizedPropertyValue`] suitable for byte
/// representation in memory.
#[derive(Debug, Default, Clone, Copy, Eq, PartialEq, Serialize)]
pub struct ExpandedPropertyValue<T>(ExpandedPropertyValueData<T>);

impl<T> Index<(Platform, BuildProfile)> for ExpandedPropertyValue<T> {
    type Output = T;

    fn index(&self, (platform, build_profile): (Platform, BuildProfile)) -> &Self::Output {
        &self.0[platform][build_profile]
    }
}

impl<Out> IndexMut<(Platform, BuildProfile)> for ExpandedPropertyValue<Out> {
    fn index_mut(
        &mut self,
        (platform, build_profile): (Platform, BuildProfile),
    ) -> &mut Self::Output {
        &mut self.0[platform][build_profile]
    }
}

impl<T> ExpandedPropertyValue<T>
where
    T: Clone,
{
    pub fn unconditional(value: T) -> Self {
        Self::from_query(|_, _| value.clone())
    }
}

impl<T> ExpandedPropertyValue<T> {
    pub(crate) fn into_iter(self) -> impl Iterator<Item = ((Platform, BuildProfile), T)> {
        let Self(inner) = self;
        inner.into_iter().flat_map(|(platform, outcomes)| {
            outcomes
                .into_iter()
                .map(move |(build_profile, outcomes)| ((platform, build_profile), outcomes))
        })
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = ((Platform, BuildProfile), &T)> {
        self.inner().iter().flat_map(|(platform, outcomes)| {
            outcomes
                .iter()
                .map(move |(build_profile, outcomes)| ((platform, build_profile), outcomes))
        })
    }

    pub(crate) fn iter_mut(&mut self) -> impl Iterator<Item = ((Platform, BuildProfile), &mut T)> {
        self.inner_mut()
            .iter_mut()
            .flat_map(|(platform, outcomes)| {
                outcomes
                    .iter_mut()
                    .map(move |(build_profile, outcomes)| ((platform, build_profile), outcomes))
            })
    }

    pub(crate) fn map<U, F>(self, f: F) -> ExpandedPropertyValue<U>
    where
        F: FnMut(T) -> U,
    {
        let mut f = f;
        ExpandedPropertyValue(
            self.into_inner()
                .map(|_platform, by_build_profile| by_build_profile.map(|_build_profile, t| f(t))),
        )
    }

    pub(crate) fn map_with<U, F>(self, f: F) -> ExpandedPropertyValue<U>
    where
        F: FnMut((Platform, BuildProfile), T) -> U,
    {
        let mut f = f;
        ExpandedPropertyValue(self.into_inner().map(|platform, by_build_profile| {
            by_build_profile.map(|build_profile, t| f((platform, build_profile), t))
        }))
    }

    fn into_inner(self) -> ExpandedPropertyValueData<T> {
        let Self(inner) = self;
        inner
    }

    pub(crate) fn inner(&self) -> &ExpandedPropertyValueData<T> {
        let Self(inner) = self;
        inner
    }

    fn inner_mut(&mut self) -> &mut ExpandedPropertyValueData<T> {
        let Self(inner) = self;
        inner
    }

    pub(crate) fn as_deref(&self) -> ExpandedPropertyValue<&<T as Deref>::Target>
    where
        T: Deref,
    {
        ExpandedPropertyValue::from_query(|platform, build_profile| {
            &*self[(platform, build_profile)]
        })
    }
}

impl<T> ExpandedPropertyValue<T> {
    pub fn from_query<F>(f: F) -> Self
    where
        F: FnMut(Platform, BuildProfile) -> T,
    {
        let mut f = f;
        Self(EnumMap::from_fn(|platform| {
            EnumMap::from_fn(|build_profile| f(platform, build_profile))
        }))
    }
}

pub type ExpandedPropertyValueData<T> = EnumMap<Platform, EnumMap<BuildProfile, T>>;

#[test]
fn expanded_expected_is_tiny() {
    use crate::metadata::{SubtestOutcome, TestOutcome};
    use std::mem::size_of;

    assert_eq!(size_of::<ExpandedPropertyValue<Expected<TestOutcome>>>(), 6);
    assert_eq!(
        size_of::<ExpandedPropertyValue<Expected<SubtestOutcome>>>(),
        6
    );
}

/// A normalized representation of a property in [`CommonTestProps`], which collapses backwards along the
/// following branching factors:
///
/// * [`Platform`]
/// * [`BuildProfile`]
///
/// Yes, the type is _gnarly_. Sorry about that. This is some complex domain, okay? 😆😭
///
/// [`CommonTestProps`]: crate::metadata::CommonTestProps
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct NormalizedPropertyValue<T>(NormalizedPropertyValueData<T>);

impl<T> Default for NormalizedPropertyValue<T>
where
    T: Default,
{
    fn default() -> Self {
        Self(MaybeCollapsed::Collapsed(MaybeCollapsed::Collapsed(
            Default::default(),
        )))
    }
}

impl<T> NormalizedPropertyValue<T> {
    pub fn inner(&self) -> &NormalizedPropertyValueData<T> {
        let Self(inner) = self;
        inner
    }
}

impl<T> NormalizedPropertyValue<T>
where
    T: Clone + Eq,
{
    pub(crate) fn from_expanded(outcomes: ExpandedPropertyValue<T>) -> Self {
        Self(
            if let Ok(uniform) = outcomes
                .iter()
                .map(|(_, outcome)| outcome)
                .all_equal_value()
            {
                MaybeCollapsed::Collapsed(MaybeCollapsed::Collapsed(uniform.clone()))
            } else {
                let per_bp = |outcomes_by_bp: &EnumMap<_, _>| {
                    outcomes_by_bp
                        .iter()
                        .map(|(bp, outcomes): (_, &T)| (bp, outcomes.clone()))
                        .collect()
                };
                if let Ok(uniform_per_platform) = outcomes
                    .inner()
                    .iter()
                    .map(|(_, outcomes)| outcomes)
                    .all_equal_value()
                {
                    MaybeCollapsed::Collapsed(MaybeCollapsed::Expanded(per_bp(
                        uniform_per_platform,
                    )))
                } else {
                    MaybeCollapsed::Expanded(
                        outcomes
                            .inner()
                            .iter()
                            .map(|(platform, outcomes_by_bp)| {
                                if let Ok(uniform_per_bp) = outcomes_by_bp
                                    .iter()
                                    .map(|(_, outcomes)| outcomes.clone())
                                    .all_equal_value()
                                {
                                    (platform, MaybeCollapsed::Collapsed(uniform_per_bp))
                                } else {
                                    (platform, MaybeCollapsed::Expanded(per_bp(outcomes_by_bp)))
                                }
                            })
                            .collect(),
                    )
                }
            },
        )
    }
}

/// Data from a [`NormalizedPropertyValue`]. A normalized form of [`NonNormalizedPropertyValue`].
pub type NormalizedPropertyValueData<T> = Normalized<Platform, Normalized<BuildProfile, T>>;

/// A value that is either `V` or a set of `V`s branched on by `K`.
pub type Normalized<K, V> = MaybeCollapsed<V, BTreeMap<K, V>>;

pub type NonNormalizedPropertyValue<T> = BTreeMap<Platform, BTreeMap<BuildProfile, T>>;
