use crate::{error::ValueError, util::indent::impl_display_indent};
use std::{
    fmt::{self, Display},
    num::ParseFloatError,
    ops::{Add, Div, Mul, Neg, Rem, Sub},
    str::FromStr,
};

/// A 64-bit float
///
/// Big ints are *not* supported. All numbers are treated as floats.
///
/// Conversions to/from integers are either lossless or fallible.
#[derive(Copy, Clone, Debug, PartialEq, PartialOrd)]
#[cfg_attr(feature = "serde", derive(serde::Serialize, serde::Deserialize))]
#[cfg_attr(feature = "serde", serde(transparent))]
pub struct Number(f64);

impl Number {
    /// Not a Number
    ///
    /// <https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/NaN>
    pub const NAN: Self = Self(f64::NAN);

    /// `false` if this value is 0 or `NaN`, `true` otherwise
    pub fn to_bool(self) -> bool {
        self.0 != 0.0 && !self.0.is_nan()
    }

    /// Return `true` if this value is NaN. See [`Number::NAN`]
    pub fn is_nan(self) -> bool {
        self.0.is_nan()
    }
}

impl Display for Number {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let float = self.0;
        if float.fract() == 0.0 {
            // Omit the decimal for integers
            write!(f, "{float:.0}")
        } else {
            write!(f, "{float}")
        }
    }
}

impl_display_indent!(Number);

impl Neg for Number {
    type Output = Self;

    /// Apply arithmetic negation to this number
    fn neg(self) -> Self::Output {
        Self(-self.0)
    }
}

impl FromStr for Number {
    type Err = ParseFloatError;

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        f64::from_str(s).map(Self)
    }
}

impl From<Number> for f64 {
    fn from(value: Number) -> Self {
        value.0
    }
}

/// Implement a numeric binary operator for `Number`
macro_rules! impl_numeric_binary_op {
    ($trait:ident, $func:ident, $op:tt) => {
        impl $trait for Number {
            type Output = Self;

            fn $func(self, rhs: Self) -> Self::Output {
                Self(self.0 $op rhs.0)
            }
        }
    };
}

/// Implement `From<T> for Number`, for infallible conversions
macro_rules! impl_from {
    ($type:ty) => {
        impl From<$type> for $crate::value::Number {
            fn from(value: $type) -> Self {
                Self(value.into())
            }
        }
    };
}

/// Implement `TryFrom<T> for Number`, for number types that may be out of range
macro_rules! impl_try_from {
    ($type:ty) => {
        impl TryFrom<$type> for Number {
            type Error = ValueError;

            fn try_from(value: $type) -> Result<Self, Self::Error> {
                use num_traits::ToPrimitive;
                value.to_f64().map(Self).ok_or_else(|| ValueError::Number {
                    expected: "64-bit float",
                    number: value.to_string(),
                })
            }
        }
    };
}

/// Implement `TryFrom<Number> for T`
///
/// This is implemented for all numeric types, because converting from `Number`
/// is always fallible. The `Number` could be an int and the output a float, or
/// vice versa.
macro_rules! impl_try_from_number {
    ($type:ty, $f:ident) => {
        impl TryFrom<Number> for $type {
            type Error = ValueError;

            fn try_from(number: Number) -> Result<Self, Self::Error> {
                use num_traits::ToPrimitive;
                number.0.$f().ok_or_else(|| ValueError::Number {
                    expected: std::any::type_name::<$type>(),
                    number: number.to_string(),
                })
            }
        }
    };
}

impl_numeric_binary_op!(Add, add, +);
impl_numeric_binary_op!(Sub, sub, -);
impl_numeric_binary_op!(Mul, mul, *);
impl_numeric_binary_op!(Div, div, /);
impl_numeric_binary_op!(Rem, rem, %);

impl_from!(i8);
impl_from!(u8);
impl_from!(i16);
impl_from!(u16);
impl_from!(i32);
impl_from!(u32);
impl_from!(f32);
impl_from!(f64);

impl_try_from!(i64);
impl_try_from!(u64);
impl_try_from!(i128);
impl_try_from!(u128);

impl_try_from_number!(u8, to_u8);
impl_try_from_number!(i8, to_i8);
impl_try_from_number!(u16, to_u16);
impl_try_from_number!(i16, to_i16);
impl_try_from_number!(u32, to_u32);
impl_try_from_number!(i32, to_i32);
impl_try_from_number!(u64, to_u64);
impl_try_from_number!(i64, to_i64);
impl_try_from_number!(u128, to_u128);
impl_try_from_number!(i128, to_i128);
impl_try_from_number!(f32, to_f32);

#[cfg(test)]
mod tests {
    use super::*;
    use test_case::test_case;

    /// Test boolean coercion
    #[test_case(0i32, false; "int zero")]
    #[test_case(-1i32, true; "int negative")]
    #[test_case(1i32, true; "int position")]
    #[test_case(0.0f64, false; "float zero")]
    #[test_case(-0.0f64, false; "float negative zero")]
    #[test_case(Number::NAN, false; "float nan")]
    #[test_case(-1.0f64, true; "float negative")]
    #[test_case(1.0f64, true; "float position")]
    fn to_bool(n: impl Into<Number>, expected: bool) {
        assert_eq!(n.into().to_bool(), expected);
    }
}
