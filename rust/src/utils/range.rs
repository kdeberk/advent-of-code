use std::{ops::Index, str::FromStr};

use crate::utils::error::InputError;
use num_traits::PrimInt;

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct InclusiveRange<T> {
    pub first: T,
    pub last: T,
}

impl<T: FromStr + PrimInt> InclusiveRange<T> {
    #[allow(unused)]
    pub fn new(first: T, last: T) -> InclusiveRange<T> {
        return InclusiveRange { first, last };
    }

    pub fn from_line(line: &str) -> Result<InclusiveRange<T>, InputError> {
        let mut parts = line.split("-");

        let (first, last) = match (parts.next(), parts.next()) {
            (Some(start), Some(end)) => (start, end),
            _ => {
                return Err(InputError::InvalidContents(format!(
                    "missing component: {line}"
                )));
            }
        };

        let (first, last) = match (first.parse::<T>(), last.parse::<T>()) {
            (Ok(start), Ok(end)) => (start, end),
            _ => {
                return Err(InputError::InvalidContents(format!(
                    "could not parse digits: {line}"
                )));
            }
        };

        Ok(InclusiveRange { first, last })
    }

    pub fn overlap(&self, other: InclusiveRange<T>) -> bool {
        if other.last < self.last {
            return other.overlap(*self);
        } else if self.last < other.first {
            return false;
        } else {
            return true;
        }
    }

    pub fn merge(&self, other: InclusiveRange<T>) -> Option<InclusiveRange<T>> {
        if !self.overlap(other) {
            return None;
        }

        let first = self.first.min(other.first);
        let last = self.last.max(other.last);
        return Some(InclusiveRange { first, last });
    }

    pub fn contains(&self, item: &T) -> bool {
        self.first <= *item && *item <= self.last
    }

    pub fn size(&self) -> T {
        (self.last - self.first) + T::one()
    }
}

impl Index<InclusiveRange<usize>> for String {
    type Output = str;

    fn index(&self, range: InclusiveRange<usize>) -> &Self::Output {
        return &self[range.first..=range.last];
    }
}
