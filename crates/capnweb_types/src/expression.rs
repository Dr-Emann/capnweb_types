//! Types for capnweb expressions.

use crate::{Id, Str, StringOrArray};
use serde_core::de::{MapAccess, SeqAccess, Unexpected};
use serde_core::ser::{SerializeMap, SerializeSeq};
use serde_core::{Deserialize, Deserializer, Serialize, Serializer};
use std::borrow::Cow;
use std::collections::BTreeMap;
use std::fmt::{Formatter, Write};

/// A segment in a property path, either a property name or an array index.
#[derive(Debug)]
pub enum PathSegment<'a> {
    /// A property name
    Name(Str<'a>),
    /// An array index
    Index(u64),
}

impl Serialize for PathSegment<'_> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        match self {
            PathSegment::Name(name) => serializer.serialize_str(name),
            PathSegment::Index(index) => serializer.serialize_u64(*index),
        }
    }
}

impl<'de> Deserialize<'de> for PathSegment<'de> {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct Visitor;
        impl<'de> serde_core::de::Visitor<'de> for Visitor {
            type Value = PathSegment<'de>;

            fn expecting(&self, formatter: &mut Formatter) -> std::fmt::Result {
                formatter.write_str("a string or a number")
            }

            fn visit_u64<E>(self, v: u64) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(PathSegment::Index(v))
            }

            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                self.visit_string(String::from(v))
            }

            fn visit_borrowed_str<E>(self, v: &'de str) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(PathSegment::Name(Cow::Borrowed(v)))
            }

            fn visit_string<E>(self, v: String) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(PathSegment::Name(Cow::Owned(v)))
            }
        }
        deserializer.deserialize_any(Visitor)
    }
}

/// A list of property names (strings or numbers) leading to a specific property of the import's target
pub type Path<'a> = Box<[PathSegment<'a>]>;

/// The type of Resolution for an import or export
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub enum Resolution {
    /// A promise must be replaced by their resolution before being delivered to the application
    Promise,
    /// A stub will be delivered as a stub to the application without waiting for resolution
    Stub,
}

/// An operation to perform on an import
#[derive(Debug)]
pub enum ImportOperation<'a> {
    /// Access a (possibly nested) property on an import
    Prop {
        /// The path to the property
        path: Path<'a>,
    },
    /// Call a (possibly nested) method on an import
    Call {
        /// The path to the property to call
        path: Path<'a>,
        /// The arguments to the call
        args: Box<[Expression<'a>]>,
    },
}

/// A JavaScript Error value
#[derive(Debug)]
#[non_exhaustive]
pub struct Error<'a> {
    /// The name of the error type (e.g. "TypeError")
    ///
    /// This _should_ be one of a small set of "well-known" error types
    pub ty: Str<'a>,

    /// A string containing the error message
    pub message: Str<'a>,

    /// An optional string containing the stack trace
    ///
    /// This should often be omitted, as it may contain sensitive information
    pub stack: Option<Str<'a>>,

    /// Extra enumerable properties on the error, including `cause` and `errors` for [`AggregateError`].
    ///
    /// When present, [`stack`] is serialized as `null` rather than being omitted, so that
    /// [`props`] always occupies the fifth positional element.
    ///
    /// [`stack`]: Error::stack
    /// [`props`]: Error::props
    /// [`AggregateError`]: https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/AggregateError
    pub props: Option<BTreeMap<Str<'a>, Expression<'a>>>,
}

impl<'a> Error<'a> {
    /// Creates an error with the given type and message, leaving `stack` and `props` unset.
    pub fn new(ty: impl Into<Str<'a>>, message: impl Into<Str<'a>>) -> Self {
        Self {
            ty: ty.into(),
            message: message.into(),
            stack: None,
            props: None,
        }
    }
}

/// A `map()` operation on an import
#[derive(Debug)]
pub struct Remap<'a> {
    /// The ID of the import being remapped
    pub import_id: Id,
    /// The path to the property of the import being remapped
    pub property_path: Path<'a>,
    /// The captured imports/exports used in the remap instructions
    pub captures: Box<[Capture]>,
    /// A list of expressions to apply to each item of the import being remapped
    ///
    /// Expressions which reference imports and exports have special semantics:
    ///
    /// For the purpose of the instructions in a mapper, there is no export table.
    /// The import table, meanwhile, is defined as follows:
    /// * Negative values refer to the `captures` list, starting from -1. So, -1
    ///   is `captures[0]`, -2 is `captures[1]`, and so on.
    /// * Zero refers to the input value of the map function.
    /// * Positive values refer to the results of previous instructions,
    ///   starting from 1. So, 1 is the result of evaluating `instructions[0]`,
    ///   2 is the result of evaluating `instructions[1]`, and so on.
    ///
    /// The instructions are always evaluated in order. Each instruction may only import
    /// results of instructions that came before it. The last instruction evaluates to
    /// the return value of the map function.
    pub instructions: Box<[Expression<'a>]>,
}

/// Initialization parameters for a [`Expression::Request`] expression.
///
/// Only the most common fields are given dedicated typed members; every other
/// init property is preserved verbatim in [`other`](RequestInit::other).
#[derive(Debug, Default)]
#[non_exhaustive]
pub struct RequestInit<'a> {
    /// The request body, evaluating to `null`, a string, `Uint8Array`, or `ReadableStream`.
    ///
    /// Unlike the other parameters, the body is an expression rather than a plain value, so it
    /// cannot live in [`other`](RequestInit::other).
    pub body: Option<Box<Expression<'a>>>,
    /// The HTTP method (e.g., `"GET"`, `"POST"`).
    pub method: Option<Str<'a>>,
    /// The request headers as `[name, value]` string pairs.
    pub headers: Option<Box<[(Str<'a>, Str<'a>)]>>,
    /// Any remaining init properties (e.g. `mode`, `credentials`, `referrerPolicy`), keyed by
    /// their wire name.
    ///
    /// Keys here must not duplicate `body`, `method`, or `headers`, which are serialized from
    /// their dedicated fields.
    pub other: BTreeMap<Str<'a>, RawValue<'a>>,
}

impl Serialize for RequestInit<'_> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        let RequestInit {
            body,
            method,
            headers,
            other,
        } = self;
        let count = usize::from(body.is_some())
            + usize::from(method.is_some())
            + usize::from(headers.is_some())
            + other.len();

        let mut map = serializer.serialize_map(Some(count))?;
        if let Some(body) = body {
            map.serialize_entry("body", body)?;
        }
        if let Some(method) = method {
            map.serialize_entry("method", method)?;
        }
        if let Some(headers) = headers {
            map.serialize_entry("headers", headers)?;
        }
        for (key, value) in other {
            map.serialize_entry(key, value)?;
        }
        map.end()
    }
}

impl<'de> Deserialize<'de> for RequestInit<'de> {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct Visitor;
        impl<'de> serde_core::de::Visitor<'de> for Visitor {
            type Value = RequestInit<'de>;

            fn expecting(&self, formatter: &mut Formatter) -> std::fmt::Result {
                formatter.write_str("a request init object")
            }

            fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
            where
                A: MapAccess<'de>,
            {
                let mut body = None;
                let mut method = None;
                let mut headers = None;
                let mut other = BTreeMap::new();

                while let Some(key) = map.next_key::<Str<'de>>()? {
                    let known = match key.as_ref() {
                        "body" => {
                            if body.is_some() {
                                return Err(serde_core::de::Error::duplicate_field("body"));
                            }
                            body = Some(map.next_value()?);
                            true
                        }
                        "method" => {
                            if method.is_some() {
                                return Err(serde_core::de::Error::duplicate_field("method"));
                            }
                            method = Some(map.next_value()?);
                            true
                        }
                        "headers" => {
                            if headers.is_some() {
                                return Err(serde_core::de::Error::duplicate_field("headers"));
                            }
                            headers = Some(map.next_value()?);
                            true
                        }
                        _ => false,
                    };
                    if !known {
                        other.insert(key, map.next_value()?);
                    }
                }

                Ok(RequestInit {
                    body,
                    method,
                    headers,
                    other,
                })
            }
        }

        deserializer.deserialize_map(Visitor)
    }
}

/// Initialization parameters for a [`Expression::Response`] expression.
///
/// Only the most common fields are given dedicated typed members; every other
/// init property is preserved verbatim in [`other`](ResponseInit::other).
#[derive(Debug, Default)]
#[non_exhaustive]
pub struct ResponseInit<'a> {
    /// The HTTP status code.
    pub status: Option<u16>,
    /// The HTTP status message.
    pub status_text: Option<Str<'a>>,
    /// The response headers as `[name, value]` string pairs.
    pub headers: Option<Box<[(Str<'a>, Str<'a>)]>>,
    /// Any remaining init properties, keyed by their wire name.
    ///
    /// Keys here must not duplicate `status`, `statusText`, or `headers`, which are serialized
    /// from their dedicated fields.
    pub other: BTreeMap<Str<'a>, RawValue<'a>>,
}

impl Serialize for ResponseInit<'_> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        let ResponseInit {
            status,
            status_text,
            headers,
            other,
        } = self;
        let count = usize::from(status.is_some())
            + usize::from(status_text.is_some())
            + usize::from(headers.is_some())
            + other.len();

        let mut map = serializer.serialize_map(Some(count))?;
        if let Some(status) = status {
            map.serialize_entry("status", status)?;
        }
        if let Some(status_text) = status_text {
            map.serialize_entry("statusText", status_text)?;
        }
        if let Some(headers) = headers {
            map.serialize_entry("headers", headers)?;
        }
        for (key, value) in other {
            map.serialize_entry(key, value)?;
        }
        map.end()
    }
}

impl<'de> Deserialize<'de> for ResponseInit<'de> {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct Visitor;
        impl<'de> serde_core::de::Visitor<'de> for Visitor {
            type Value = ResponseInit<'de>;

            fn expecting(&self, formatter: &mut Formatter) -> std::fmt::Result {
                formatter.write_str("a response init object")
            }

            fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
            where
                A: MapAccess<'de>,
            {
                let mut status = None;
                let mut status_text = None;
                let mut headers = None;
                let mut other = BTreeMap::new();

                while let Some(key) = map.next_key::<Str<'de>>()? {
                    let known = match key.as_ref() {
                        "status" => {
                            if status.is_some() {
                                return Err(serde_core::de::Error::duplicate_field("status"));
                            }
                            status = Some(map.next_value()?);
                            true
                        }
                        "statusText" => {
                            if status_text.is_some() {
                                return Err(serde_core::de::Error::duplicate_field("statusText"));
                            }
                            status_text = Some(map.next_value()?);
                            true
                        }
                        "headers" => {
                            if headers.is_some() {
                                return Err(serde_core::de::Error::duplicate_field("headers"));
                            }
                            headers = Some(map.next_value()?);
                            true
                        }
                        _ => false,
                    };
                    if !known {
                        other.insert(key, map.next_value()?);
                    }
                }

                Ok(ResponseInit {
                    status,
                    status_text,
                    headers,
                    other,
                })
            }
        }

        deserializer.deserialize_map(Visitor)
    }
}

/// The main expression type, representing values and references
#[derive(Debug)]
#[non_exhaustive]
pub enum Expression<'a> {
    /// JSON null
    Null,
    /// A 64-bit signed integer
    Int(i64),
    /// A 64-bit floating point number
    Float(f64),
    /// A UTF-8 string
    String(Str<'a>),
    /// A boolean
    Bool(bool),
    /// A JSON object, with Expression values
    Object(BTreeMap<Str<'a>, Expression<'a>>),
    /// A JSON array, with Expression values
    Array(Box<[Expression<'a>]>),

    /// A Javascript Error value
    Error(Box<Error<'a>>),

    /// A JavaScript Date value, represented as a number of milliseconds since the Unix epoch
    Date(f64),

    /// A byte array, encoded as a base64 string
    Bytes(Str<'a>),
    /// A BigInt value, encoded as a string
    BigInt(Str<'a>),
    /// The JavaScript `undefined` value
    Undefined,

    /// A `Blob` value.
    ///
    /// Because reading a `Blob`'s bytes is inherently asynchronous, the pipe path is always used —
    /// there is no inline fast path even for small blobs. The receiver must collect all chunks from
    /// the stream before delivering the value to application code.
    #[doc(alias = "blob")]
    Blob {
        /// The MIME type string (`blob.type`), which may be empty.
        mime_type: Str<'a>,
        /// An expression evaluating to a `ReadableStream` carrying the blob's bytes.
        ///
        /// In practice, the encoder always uses a [`Expression::Readable`] expression backed by a pipe.
        readable: Box<Expression<'a>>,
    },

    /// A `Headers` object from the Fetch API, encoded as `[name, value]` string pairs.
    #[doc(alias = "headers")]
    Headers {
        /// The header name-value pairs.
        pairs: Box<[(Str<'a>, Str<'a>)]>,
    },

    /// A `Request` object from the Fetch API.
    ///
    /// `url` and `init` are the parameters to pass to `Request`'s constructor.
    /// The sender should omit properties from `init` when their value is the default.
    #[doc(alias = "request")]
    Request {
        /// The request URL.
        url: Str<'a>,
        /// Optional initialization parameters.
        init: RequestInit<'a>,
    },

    /// A `Response` object from the Fetch API.
    ///
    /// `body` and `init` are the parameters to pass to `Response`'s constructor.
    #[doc(alias = "response")]
    Response {
        /// The response body, evaluating to `null`, a string, `Uint8Array`, or `ReadableStream`.
        body: Box<Expression<'a>>,
        /// Optional initialization parameters.
        init: ResponseInit<'a>,
    },

    /// Reference an imported value, possibly performing actions on it
    #[doc(alias = "pipeline")]
    #[doc(alias = "import")]
    Import {
        /// The ID of the import being referenced
        id: Id,
        /// An optional operation to perform on the import
        operation: Option<ImportOperation<'a>>,
        /// The type of resolution (promise or stub)
        resolution: Resolution,
    },

    /// A `map()` operation on an import
    Remap(Box<Remap<'a>>),

    /// The sender is exporting a new stub (or re-exporting a stub that was exported before)
    ///
    /// The expression evaluates to a stub or promise
    ///
    /// If this resolves to a promise, the id should always be a newly allocated ID, and
    /// The sender will proactively send a "resolve" (or "reject") message for this ID when the
    /// promise resolves (unless it is released first). The recipient does not need to "pull" the
    /// promise explicitly; it is assumed that the recipient always wants the resolution.
    #[doc(alias = "promise")]
    #[doc(alias = "export")]
    Export {
        /// The ID of the export
        id: Id,
        /// The type of resolution (promise or stub)
        resolution: Resolution,
    },
    /// Represents a `WritableStream`.
    ///
    /// The sender has called `getWriter()` on the stream, locking it, and holds the writer to
    /// handle incoming operations.
    ///
    /// If the export is released without `close()` having been called, the sender will abort the
    /// stream, indicating an abnormal termination (e.g., network disconnect).
    ///
    /// The receiver does not need to wait for each `write()` call to complete before sending the
    /// next one, nor before sending `close()`. The sender will process writes in order.
    /// The receiver should wait for `close()` to complete to verify that all writes were
    /// successful; if any write failed, `close()` will also fail with that error.
    ///
    /// See also [`Message::Pipe`](crate::Message::Pipe) for how writable streams are created
    /// in the context of piping a `ReadableStream` over RPC.
    Writable {
        /// An entry on the export table that accepts the following method calls:
        ///
        /// - `write(chunk)` - Write a chunk to the stream. The chunk can be any RPC-compatible value.
        /// - `close()` - Close the stream normally, indicating all data has been written.
        /// - `abort(reason?)` - Abort the stream with an optional reason.
        ///
        /// These methods correspond to the methods of `WritableStreamDefaultWriter`.
        export_id: Id,
    },

    /// References the readable end of a pipe previously created by a [`Pipe`] message.
    ///
    /// This expression can only be used once per pipe. Once the readable end has been retrieved,
    /// it is removed from the pipe entry.
    ///
    /// See the description of [`Pipe`] in the top-level messages section for an explanation of
    /// how pipes and readable streams work together.
    ///
    /// [`Pipe`]: crate::Message::Pipe
    Readable {
        /// Refers to an import table entry that was created as a pipe.
        ///
        /// The expression evaluates to a `ReadableStream`.
        import_id: Id,
    },
}

/// A raw (json) value
///
/// e.g. the `["request", url, init]` expression treats init as a raw json value
pub enum RawValue<'a> {
    /// JSON null
    Null,
    /// A boolean
    Bool(bool),
    /// A 64-bit signed integer
    Int(i64),
    /// A 64-bit floating point number
    Float(f64),
    /// A UTF-8 string
    String(Str<'a>),
    /// A JSON array, with raw json values inside
    Array(Box<[RawValue<'a>]>),
    /// A JSON object, with raw json values inside
    Object(BTreeMap<Str<'a>, RawValue<'a>>),
}

impl std::fmt::Debug for RawValue<'_> {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        match self {
            RawValue::Null => f.write_str("null"),
            RawValue::Bool(x) => x.fmt(f),
            RawValue::Int(x) => x.fmt(f),
            RawValue::Float(x) => x.fmt(f),
            RawValue::String(x) => x.fmt(f),
            RawValue::Array(arr) => {
                f.write_char('[')?;
                for (i, item) in arr.iter().enumerate() {
                    if i != 0 {
                        f.write_str(", ")?;
                    }
                    item.fmt(f)?;
                }
                f.write_char(']')?;
                Ok(())
            }
            RawValue::Object(obj) => {
                f.write_char('{')?;
                for (i, (k, v)) in obj.iter().enumerate() {
                    if i != 0 {
                        f.write_str(", ")?;
                    }
                    write!(f, "{k:?}: {v:?}")?;
                }
                f.write_char('}')?;
                Ok(())
            }
        }
    }
}

impl Serialize for RawValue<'_> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        match *self {
            RawValue::Null => serializer.serialize_none(),
            RawValue::Bool(v) => serializer.serialize_bool(v),
            RawValue::Int(v) => serializer.serialize_i64(v),
            RawValue::Float(v) => serializer.serialize_f64(v),
            RawValue::String(ref v) => serializer.serialize_str(v),
            RawValue::Array(ref arr) => {
                let mut seq = serializer.serialize_seq(Some(arr.len()))?;
                for item in arr {
                    seq.serialize_element(item)?;
                }
                seq.end()
            }
            RawValue::Object(ref obj) => {
                let mut map = serializer.serialize_map(Some(obj.len()))?;
                for (k, v) in obj {
                    map.serialize_entry(k, v)?;
                }
                map.end()
            }
        }
    }
}

impl<'de> Deserialize<'de> for RawValue<'de> {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct Visitor;

        impl<'de> serde_core::de::Visitor<'de> for Visitor {
            type Value = RawValue<'de>;

            fn expecting(&self, formatter: &mut Formatter) -> std::fmt::Result {
                formatter.write_str("any valid JSON value")
            }

            fn visit_bool<E>(self, v: bool) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(RawValue::Bool(v))
            }

            fn visit_i64<E>(self, v: i64) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(RawValue::Int(v))
            }

            fn visit_u64<E>(self, v: u64) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                if let Ok(v) = i64::try_from(v) {
                    Ok(RawValue::Int(v))
                } else {
                    Err(E::invalid_value(
                        serde_core::de::Unexpected::Unsigned(v),
                        &"a 64 bit signed integer",
                    ))
                }
            }

            fn visit_f64<E>(self, v: f64) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(RawValue::Float(v))
            }

            fn visit_borrowed_str<E>(self, v: &'de str) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(RawValue::String(Str::Borrowed(v)))
            }

            fn visit_string<E>(self, v: String) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(RawValue::String(Str::Owned(v)))
            }

            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                self.visit_string(v.to_string())
            }

            fn visit_none<E>(self) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(RawValue::Null)
            }

            fn visit_unit<E>(self) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(RawValue::Null)
            }

            fn visit_some<D>(self, deserializer: D) -> Result<Self::Value, D::Error>
            where
                D: Deserializer<'de>,
            {
                Deserialize::deserialize(deserializer)
            }

            fn visit_seq<V>(self, mut visitor: V) -> Result<Self::Value, V::Error>
            where
                V: SeqAccess<'de>,
            {
                let mut vec = Vec::with_capacity(visitor.size_hint().unwrap_or(0));

                while let Some(elem) = visitor.next_element()? {
                    vec.push(elem);
                }

                Ok(RawValue::Array(vec.into_boxed_slice()))
            }

            fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
            where
                A: MapAccess<'de>,
            {
                let mut items = BTreeMap::new();

                while let Some((key, value)) = map.next_entry()? {
                    items.insert(key, value);
                }

                Ok(RawValue::Object(items))
            }
        }
        deserializer.deserialize_any(Visitor)
    }
}

/// An import or export captured for use in a [`Expression::Remap`] instruction
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub struct Capture {
    /// The type of the captured import or export
    pub ty: CaptureType,
    /// The ID of the captured import or export
    pub id: Id,
}

/// The type of a captured import or export for a [`Expression::Remap`] instruction
#[derive(Debug, Copy, Clone, PartialEq, Eq)]
pub enum CaptureType {
    /// Capture an import for the remap instructions
    Import,
    /// Capture an export for the remap instructions
    Export,
}

impl Serialize for CaptureType {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        match self {
            CaptureType::Import => serializer.serialize_str("import"),
            CaptureType::Export => serializer.serialize_str("export"),
        }
    }
}

impl<'de> Deserialize<'de> for CaptureType {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct Visitor;
        impl<'de> serde_core::de::Visitor<'de> for Visitor {
            type Value = CaptureType;

            fn expecting(&self, formatter: &mut Formatter) -> std::fmt::Result {
                formatter.write_str("import or export string")
            }

            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                match v {
                    "import" => Ok(CaptureType::Import),
                    "export" => Ok(CaptureType::Export),
                    other => Err(E::invalid_value(Unexpected::Str(other), &self)),
                }
            }
        }
        deserializer.deserialize_str(Visitor)
    }
}

impl Serialize for Capture {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        (self.ty, self.id).serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for Capture {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        let (ty, id) = <(CaptureType, Id)>::deserialize(deserializer)?;
        Ok(Capture { ty, id })
    }
}

impl Serialize for Expression<'_> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: Serializer,
    {
        match self {
            Expression::Null => serializer.serialize_unit(),
            Expression::Int(i) => serializer.serialize_i64(*i),
            Expression::Float(f) => {
                if f.is_nan() {
                    ("nan",).serialize(serializer)
                } else if *f == f64::INFINITY {
                    ("inf",).serialize(serializer)
                } else if *f == f64::NEG_INFINITY {
                    ("-inf",).serialize(serializer)
                } else {
                    serializer.serialize_f64(*f)
                }
            }
            Expression::String(s) => serializer.serialize_str(s),
            Expression::Bool(b) => serializer.serialize_bool(*b),
            Expression::Object(o) => o.serialize(serializer),

            Expression::Error(e) => {
                let Error {
                    ty,
                    message,
                    stack,
                    props,
                } = &**e;
                match props {
                    None => match stack.as_deref() {
                        None => ("error", ty.as_ref(), message.as_ref()).serialize(serializer),
                        Some(s) => {
                            ("error", ty.as_ref(), message.as_ref(), s).serialize(serializer)
                        }
                    },
                    Some(props) => {
                        let v = (
                            "error",
                            ty.as_ref(),
                            message.as_ref(),
                            stack.as_deref(),
                            props,
                        );
                        v.serialize(serializer)
                    }
                }
            }
            Expression::Date(i) => ("date", i).serialize(serializer),
            Expression::Bytes(data) => ("bytes", data).serialize(serializer),
            Expression::Undefined => ("undefined",).serialize(serializer),
            Expression::BigInt(data) => ("bigint", data).serialize(serializer),
            Expression::Blob {
                mime_type,
                readable,
            } => ("blob", mime_type, readable).serialize(serializer),
            Expression::Headers { pairs } => ("headers", pairs).serialize(serializer),
            Expression::Request { url, init } => ("request", url, init).serialize(serializer),
            Expression::Response { body, init } => ("response", body, init).serialize(serializer),

            Expression::Import {
                resolution,
                id,
                operation,
            } => {
                let ty_str = match resolution {
                    Resolution::Promise => "pipeline",
                    Resolution::Stub => "import",
                };
                match operation {
                    None => (ty_str, id).serialize(serializer),
                    Some(ImportOperation::Prop { path }) => {
                        (ty_str, id, path).serialize(serializer)
                    }
                    Some(ImportOperation::Call { path, args }) => {
                        (ty_str, id, path, args).serialize(serializer)
                    }
                }
            }
            Expression::Remap(remap) => {
                let value = (
                    "remap",
                    remap.import_id,
                    &*remap.property_path,
                    &*remap.captures,
                    &*remap.instructions,
                );
                value.serialize(serializer)
            }
            Expression::Export { resolution, id } => {
                let ty_str = match resolution {
                    Resolution::Promise => "promise",
                    Resolution::Stub => "export",
                };
                (ty_str, id).serialize(serializer)
            }
            Expression::Array(inner) => (inner,).serialize(serializer),
            Expression::Writable { export_id } => ("writable", export_id).serialize(serializer),
            Expression::Readable { import_id } => ("readable", import_id).serialize(serializer),
        }
    }
}

impl<'de> Deserialize<'de> for Expression<'de> {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        struct Visitor;
        impl<'de> serde_core::de::Visitor<'de> for Visitor {
            type Value = Expression<'de>;

            fn expecting(&self, formatter: &mut Formatter) -> std::fmt::Result {
                formatter.write_str("a valid Cap'n Web expression")
            }

            fn visit_bool<E>(self, v: bool) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(Expression::Bool(v))
            }

            fn visit_i64<E>(self, v: i64) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(Expression::Int(v))
            }

            fn visit_u64<E>(self, v: u64) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                if let Ok(v) = i64::try_from(v) {
                    Ok(Expression::Int(v))
                } else {
                    Err(E::invalid_value(
                        serde_core::de::Unexpected::Unsigned(v),
                        &"a 64 bit signed integer",
                    ))
                }
            }

            fn visit_f64<E>(self, v: f64) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(Expression::Float(v))
            }

            fn visit_str<E>(self, v: &str) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                self.visit_string(String::from(v))
            }

            fn visit_borrowed_str<E>(self, v: &'de str) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(Expression::String(Cow::Borrowed(v)))
            }

            fn visit_string<E>(self, v: String) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(Expression::String(Cow::Owned(v)))
            }

            fn visit_unit<E>(self) -> Result<Self::Value, E>
            where
                E: serde_core::de::Error,
            {
                Ok(Expression::Null)
            }

            fn visit_map<A>(self, mut map: A) -> Result<Self::Value, A::Error>
            where
                A: serde_core::de::MapAccess<'de>,
            {
                let mut obj = BTreeMap::new();
                while let Some((key, value)) = map.next_entry()? {
                    obj.insert(key, value);
                }
                Ok(Expression::Object(obj))
            }

            fn visit_seq<A>(self, mut seq: A) -> Result<Self::Value, A::Error>
            where
                A: SeqAccess<'de>,
            {
                let first_value: StringOrArray = seq
                    .next_element()?
                    .ok_or_else(|| serde_core::de::Error::invalid_length(0, &self))?;
                let kind = match first_value {
                    StringOrArray::String(kind) => kind,
                    StringOrArray::Array(arr) => {
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(2, &self));
                        }
                        return Ok(Expression::Array(arr));
                    }
                };
                match &*kind {
                    "date" => {
                        let expected = "a date expression";
                        let timestamp: f64 = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &self))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(3, &expected));
                        }
                        Ok(Expression::Date(timestamp))
                    }
                    "error" => {
                        let expected = "an error expression";
                        let ty: Str<'de> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        let message: Str<'de> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(2, &expected))?;
                        // Stack may be JSON null (when props is present but stack is absent)
                        let stack_raw: Option<Option<Str<'de>>> = seq.next_element()?;
                        let stack = stack_raw.flatten();
                        let props: Option<BTreeMap<Str<'de>, Expression<'de>>> =
                            seq.next_element()?;
                        Ok(Expression::Error(Box::new(Error {
                            ty,
                            message,
                            stack,
                            props,
                        })))
                    }
                    "undefined" => {
                        let expected = "an undefined expression";
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(2, &expected));
                        }
                        Ok(Expression::Undefined)
                    }
                    "bytes" => {
                        let expected = "a bytes expression";
                        let data: Str<'de> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(3, &expected));
                        }
                        Ok(Expression::Bytes(data))
                    }
                    "bigint" => {
                        let expected = "a bigint expression";
                        let data: Str<'de> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(3, &expected));
                        }
                        Ok(Expression::BigInt(data))
                    }
                    "import" | "pipeline" => {
                        let expected = "an import or pipeline expression";
                        let resolution = if kind == "import" {
                            Resolution::Stub
                        } else {
                            Resolution::Promise
                        };
                        let id: Id = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        let operation = if let Some(path) = seq.next_element::<Path<'de>>()? {
                            if let Some(args) = seq.next_element::<Box<[Expression<'de>]>>()? {
                                if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                                    return Err(serde_core::de::Error::invalid_length(
                                        4, &expected,
                                    ));
                                }
                                Some(ImportOperation::Call { path, args })
                            } else {
                                Some(ImportOperation::Prop { path })
                            }
                        } else {
                            None
                        };
                        Ok(Expression::Import {
                            id,
                            operation,
                            resolution,
                        })
                    }
                    "remap" => {
                        let expected = "a remap expression";
                        let import_id: Id = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        let property_path: Path<'de> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(2, &expected))?;
                        let captures: Box<[Capture]> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(3, &expected))?;
                        let instructions: Box<[Expression<'de>]> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(4, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(
                                5,
                                &"a remap expression",
                            ));
                        }
                        Ok(Expression::Remap(Box::new(Remap {
                            import_id,
                            property_path,
                            captures,
                            instructions,
                        })))
                    }
                    "export" | "promise" => {
                        let expected = "an export or promise expression";
                        let resolution = if kind == "export" {
                            Resolution::Stub
                        } else {
                            Resolution::Promise
                        };
                        let id: Id = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(3, &expected));
                        }
                        Ok(Expression::Export { id, resolution })
                    }
                    "writable" => {
                        let expected = "a writable expression";
                        let export_id: Id = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(3, &expected));
                        }
                        Ok(Expression::Writable { export_id })
                    }
                    "readable" => {
                        let expected = "a readable expression";
                        let import_id: Id = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(3, &expected));
                        }
                        Ok(Expression::Readable { import_id })
                    }
                    "inf" => {
                        let expected = "an inf expression";
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(2, &expected));
                        }
                        Ok(Expression::Float(f64::INFINITY))
                    }
                    "-inf" => {
                        let expected = "a -inf expression";
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(2, &expected));
                        }
                        Ok(Expression::Float(f64::NEG_INFINITY))
                    }
                    "nan" => {
                        let expected = "a nan expression";
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(2, &expected));
                        }
                        Ok(Expression::Float(f64::NAN))
                    }
                    "blob" => {
                        let expected = "a blob expression";
                        let mime_type: Str<'de> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        let readable: Box<Expression<'de>> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(2, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(4, &expected));
                        }
                        Ok(Expression::Blob {
                            mime_type,
                            readable,
                        })
                    }
                    "headers" => {
                        let expected = "a headers expression";
                        let pairs: Box<[(Str<'de>, Str<'de>)]> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(3, &expected));
                        }
                        Ok(Expression::Headers { pairs })
                    }
                    "request" => {
                        let expected = "a request expression";
                        let url: Str<'de> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        let init: RequestInit<'de> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(2, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(4, &expected));
                        }
                        Ok(Expression::Request { url, init })
                    }
                    "response" => {
                        let expected = "a response expression";
                        let body: Box<Expression<'de>> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(1, &expected))?;
                        let init: ResponseInit<'de> = seq
                            .next_element()?
                            .ok_or_else(|| serde_core::de::Error::invalid_length(2, &expected))?;
                        if seq.next_element::<serde_core::de::IgnoredAny>()?.is_some() {
                            return Err(serde_core::de::Error::invalid_length(4, &expected));
                        }
                        Ok(Expression::Response { body, init })
                    }
                    other_kind => Err(serde_core::de::Error::invalid_value(
                        Unexpected::Str(other_kind),
                        &"a valid Cap'n Web expression kind",
                    )),
                }
            }
        }
        deserializer.deserialize_any(Visitor)
    }
}
