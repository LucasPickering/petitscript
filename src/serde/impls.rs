//! Custom implementations of `Serialize` and `Deserialize`. This is in its own
//! module so the implementations don't clutter the main value modules.

use crate::{
    serde::FunctionPool,
    value::{Array, Number, Object, Value, function::Function},
};
use serde::{
    Deserialize, Serialize,
    de::{
        self, MapAccess, Visitor,
        value::{
            EnumAccessDeserializer, MapAccessDeserializer,
            SeqAccessDeserializer,
        },
    },
    ser,
};
use std::fmt;

impl serde::Serialize for Value {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        match self {
            // undefined => (), null => None
            Value::Undefined => serializer.serialize_unit(),
            Value::Null => serializer.serialize_none(),
            Value::Boolean(b) => b.serialize(serializer),
            Value::Number(number) => number.serialize(serializer),
            Value::String(string) => string.serialize(serializer),
            Value::Array(array) => array.serialize(serializer),
            Value::Object(object) => object.serialize(serializer),
            Value::Function(function) => function.serialize(serializer),
            Value::Promise(_) => {
                // We *could* serialize promises like functions, but I don't
                // feel like doing that right now
                Err(ser::Error::custom("cannot serialize Promise"))
            }
            #[cfg(feature = "buffer")]
            Value::Buffer(buffer) => buffer.serialize(serializer),
        }
    }
}

impl<'de> serde::Deserialize<'de> for Value {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        struct ValueVisitor;

        impl<'de> Visitor<'de> for ValueVisitor {
            type Value = Value;

            fn expecting(&self, f: &mut fmt::Formatter) -> fmt::Result {
                write!(f, "any value")
            }

            fn visit_unit<E>(self) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                Ok(Value::Undefined)
            }

            fn visit_none<E>(self) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                Ok(Value::Null)
            }

            fn visit_bool<E>(self, b: bool) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                Ok(Value::Boolean(b))
            }

            fn visit_i64<E>(self, i: i64) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                let number = Number::try_from(i).map_err(de::Error::custom)?;
                Ok(Value::Number(number))
            }

            fn visit_u64<E>(self, i: u64) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                let number = Number::try_from(i).map_err(de::Error::custom)?;
                Ok(Value::Number(number))
            }

            fn visit_f64<E>(self, f: f64) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                Ok(Value::Number(f.into()))
            }

            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                Ok(Value::String(v.into()))
            }

            fn visit_string<E>(self, v: String) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                Ok(Value::String(v.into()))
            }

            #[cfg(feature = "buffer")]
            fn visit_bytes<E>(self, v: &[u8]) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                Ok(Value::Buffer(v.to_owned().into()))
            }

            #[cfg(feature = "buffer")]
            fn visit_byte_buf<E>(self, v: Vec<u8>) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                Ok(Value::Buffer(v.into()))
            }

            fn visit_seq<A>(self, seq: A) -> Result<Self::Value, A::Error>
            where
                A: de::SeqAccess<'de>,
            {
                Array::deserialize(SeqAccessDeserializer::new(seq))
                    .map(Value::Array)
            }

            fn visit_map<A>(self, map: A) -> Result<Self::Value, A::Error>
            where
                A: MapAccess<'de>,
            {
                Object::deserialize(MapAccessDeserializer::new(map))
                    .map(Value::Object)
            }

            fn visit_enum<A>(self, data: A) -> Result<Self::Value, A::Error>
            where
                A: de::EnumAccess<'de>,
            {
                // Deserialize into an externally tagged object:
                // {Variant1: {field1: 1, field2: 2}}
                Object::deserialize(EnumAccessDeserializer::new(data))
                    .map(Value::Object)
            }

            fn visit_newtype_struct<D>(
                self,
                deserializer: D,
            ) -> Result<Self::Value, D::Error>
            where
                D: de::Deserializer<'de>,
            {
                Function::deserialize(deserializer).map(Value::Function)
            }
        }

        deserializer.deserialize_any(ValueVisitor)
    }
}

impl Serialize for Function {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        // Serialize a function into a function: we put it in the pool and the
        // serializer will take it back out
        let id = FunctionPool::insert(self.clone());
        serializer.serialize_newtype_struct(FunctionPool::STRUCT_NAME, &id)
    }
}

impl<'de> Deserialize<'de> for Function {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: de::Deserializer<'de>,
    {
        struct FunctionVisitor;

        impl<'de> Visitor<'de> for FunctionVisitor {
            type Value = Function;

            fn expecting(&self, f: &mut fmt::Formatter) -> fmt::Result {
                write!(f, "newtype struct {}(u64)", FunctionPool::STRUCT_NAME)
            }

            // We end up hitting both of these visitor fns because of the
            // circuitous code path serde takes. I tried and failed to eliminate
            // one of them

            fn visit_u64<E>(self, id: u64) -> Result<Self::Value, E>
            where
                E: de::Error,
            {
                FunctionPool::take(id).map_err(de::Error::custom)
            }

            fn visit_newtype_struct<D>(
                self,
                deserializer: D,
            ) -> Result<Self::Value, D::Error>
            where
                D: de::Deserializer<'de>,
            {
                let id = u64::deserialize(deserializer)?;
                self.visit_u64(id)
            }
        }

        // Deserialize a function into a function: the deserializer put it in
        // the pool and created a newtype struct to hold the ID. We'll take the
        // ID and redeem it for the original function.
        //
        // The struct name doesn't actually matter here because we can't check
        // it in visit_newtype_struct anyway. We're trusting that if a newtype
        // struct is actually present, it's the one put there for the function.
        // Otherwise we'll get an error trying to read the ID
        deserializer.deserialize_newtype_struct(
            FunctionPool::STRUCT_NAME,
            FunctionVisitor,
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    /// Test serializing a function to an external data format
    ///
    /// It should fail because we only support serialization back to
    /// PetitScript. It serializes just as the ID from the function pool.
    ///
    /// This isn't "correct", it should probably fail. But that's more work, so
    /// for now this test at least makes it well-defined.
    #[test]
    fn serialize_function_json() {
        let function = Function::native("func", |_, _: Value| 0);
        assert_eq!(serde_json::to_value(function).unwrap(), json!(0));
    }

    /// Test derializing a function from an external data format
    ///
    /// It should fail because we only support deserialization from PetitScript.
    #[test]
    fn deserialize_function_json() {
        // This is shaped like a function pool ID, but it's invalid so it fails
        serde_json::from_value::<Function>(json!(0)).unwrap_err();
    }
}
