use capnweb_types::expression::*;
use capnweb_types::{Expression, Message};
use serde_json;
use std::collections::BTreeMap;

#[cfg(test)]
mod serialization_tests {
    use super::*;

    #[test]
    fn test_basic_expression_serialization() {
        // Test null
        let null_expr = Expression::Null;
        insta::assert_json_snapshot!(null_expr, @"null");

        // Test integer
        let int_expr = Expression::Int(42);
        insta::assert_json_snapshot!(int_expr, @"42");

        // Test float
        let float_expr = Expression::Float(3.14159);
        insta::assert_json_snapshot!(float_expr, @"3.14159");

        // Test string
        let str_expr = Expression::String("hello world".into());
        insta::assert_json_snapshot!(str_expr, @r#""hello world""#);

        // Test boolean true
        let bool_true_expr = Expression::Bool(true);
        insta::assert_json_snapshot!(bool_true_expr, @"true");

        // Test boolean false
        let bool_false_expr = Expression::Bool(false);
        insta::assert_json_snapshot!(bool_false_expr, @"false");
    }

    #[test]
    fn test_array_expression_serialization() {
        // Empty array
        let empty_array = Expression::Array(Box::new([]));
        insta::assert_json_snapshot!(empty_array, @r"
        [
          []
        ]
        ");

        // Simple array
        let array_expr = Expression::Array(Box::new([
            Expression::Int(1),
            Expression::Int(2),
            Expression::Int(3),
        ]));
        insta::assert_json_snapshot!(array_expr, @r"
        [
          [
            1,
            2,
            3
          ]
        ]
        ");

        // Nested array
        let nested_array = Expression::Array(Box::new([
            Expression::Array(Box::new([Expression::Int(1), Expression::Int(2)])),
            Expression::Array(Box::new([Expression::Int(3), Expression::Int(4)])),
        ]));
        insta::assert_json_snapshot!(nested_array, @r"
        [
          [
            [
              [
                1,
                2
              ]
            ],
            [
              [
                3,
                4
              ]
            ]
          ]
        ]
        ");
    }

    #[test]
    fn test_object_expression_serialization() {
        // Empty object
        let empty_obj = Expression::Object(BTreeMap::new());
        insta::assert_json_snapshot!(empty_obj, @"{}");

        // Simple object
        let mut obj = BTreeMap::new();
        obj.insert("foo".into(), Expression::Int(123));
        obj.insert("bar".into(), Expression::String("baz".into()));
        let obj_expr = Expression::Object(obj);
        insta::assert_json_snapshot!(obj_expr, @r#"
        {
          "bar": "baz",
          "foo": 123
        }
        "#);

        // Nested object
        let mut nested_obj = BTreeMap::new();
        nested_obj.insert(
            "outer".into(),
            Expression::Object({
                let mut inner = BTreeMap::new();
                inner.insert("inner".into(), Expression::Bool(true));
                inner
            }),
        );
        let nested_expr = Expression::Object(nested_obj);
        insta::assert_json_snapshot!(nested_expr, @r#"
        {
          "outer": {
            "inner": true
          }
        }
        "#);
    }

    #[test]
    fn test_error_expression_serialization() {
        // Error without stack
        let error_expr = Expression::Error(Box::new(Error::new("TypeError", "test message")));
        insta::assert_json_snapshot!(error_expr, @r#"
        [
          "error",
          "TypeError",
          "test message"
        ]
        "#);

        // Error with stack
        let mut err = Error::new("RangeError", "out of range");
        err.stack = Some("at line 42".into());
        let error_with_stack = Expression::Error(Box::new(err));
        insta::assert_json_snapshot!(error_with_stack, @r#"
        [
          "error",
          "RangeError",
          "out of range",
          "at line 42"
        ]
        "#);

        // Different error types
        let syntax_error =
            Expression::Error(Box::new(Error::new("SyntaxError", "unexpected token")));
        insta::assert_json_snapshot!(syntax_error, @r#"
        [
          "error",
          "SyntaxError",
          "unexpected token"
        ]
        "#);

        // Error with props and a stack: stack occupies element 4, props element 5
        let mut err = Error::new("AggregateError", "multiple failures");
        err.stack = Some("at line 7".into());
        err.props = Some(BTreeMap::from([(
            "cause".into(),
            Expression::String("root".into()),
        )]));
        let error_with_props = Expression::Error(Box::new(err));
        insta::assert_json_snapshot!(error_with_props, @r#"
        [
          "error",
          "AggregateError",
          "multiple failures",
          "at line 7",
          {
            "cause": "root"
          }
        ]
        "#);

        // Error with props but no stack: stack is serialized as null so props stays in element 5
        let mut err = Error::new("AggregateError", "multiple failures");
        err.props = Some(BTreeMap::from([(
            "cause".into(),
            Expression::String("root".into()),
        )]));
        let error_props_no_stack = Expression::Error(Box::new(err));
        insta::assert_json_snapshot!(error_props_no_stack, @r#"
        [
          "error",
          "AggregateError",
          "multiple failures",
          null,
          {
            "cause": "root"
          }
        ]
        "#);
    }

    #[test]
    fn test_blob_expression_serialization() {
        let blob = Expression::Blob {
            mime_type: "text/plain".into(),
            readable: Box::new(Expression::Readable { import_id: 7 }),
        };
        insta::assert_json_snapshot!(blob, @r#"
        [
          "blob",
          "text/plain",
          [
            "readable",
            7
          ]
        ]
        "#);

        // Empty MIME type is valid
        let untyped_blob = Expression::Blob {
            mime_type: "".into(),
            readable: Box::new(Expression::Readable { import_id: 1 }),
        };
        insta::assert_json_snapshot!(untyped_blob, @r#"
        [
          "blob",
          "",
          [
            "readable",
            1
          ]
        ]
        "#);
    }

    #[test]
    fn test_headers_expression_serialization() {
        let headers = Expression::Headers {
            pairs: Box::new([
                ("content-type".into(), "text/plain".into()),
                ("x-custom".into(), "value".into()),
            ]),
        };
        insta::assert_json_snapshot!(headers, @r#"
        [
          "headers",
          [
            [
              "content-type",
              "text/plain"
            ],
            [
              "x-custom",
              "value"
            ]
          ]
        ]
        "#);

        let empty_headers = Expression::Headers {
            pairs: Box::new([]),
        };
        insta::assert_json_snapshot!(empty_headers, @r#"
        [
          "headers",
          []
        ]
        "#);
    }

    #[test]
    fn test_request_expression_serialization() {
        // Typed fields serialize first, then `other` entries in sorted key order
        let mut init = RequestInit::default();
        init.method = Some("POST".into());
        init.other.insert(
            "referrerPolicy".into(),
            RawValue::String("no-referrer".into()),
        );
        init.other.insert("keepalive".into(), RawValue::Bool(true));
        let request = Expression::Request {
            url: "https://example.com/".into(),
            init,
        };
        insta::assert_json_snapshot!(request, @r#"
        [
          "request",
          "https://example.com/",
          {
            "method": "POST",
            "keepalive": true,
            "referrerPolicy": "no-referrer"
          }
        ]
        "#);

        // Default init serializes to an empty object
        let bare_request = Expression::Request {
            url: "https://example.com/".into(),
            init: RequestInit::default(),
        };
        insta::assert_json_snapshot!(bare_request, @r#"
        [
          "request",
          "https://example.com/",
          {}
        ]
        "#);
    }

    #[test]
    fn test_response_expression_serialization() {
        // Typed fields (status, statusText) serialize first, then `other` entries
        let mut init = ResponseInit::default();
        init.status = Some(200);
        init.status_text = Some("OK".into());
        init.other
            .insert("cf".into(), RawValue::String("custom".into()));
        let response = Expression::Response {
            body: Box::new(Expression::Null),
            init,
        };
        insta::assert_json_snapshot!(response, @r#"
        [
          "response",
          null,
          {
            "status": 200,
            "statusText": "OK",
            "cf": "custom"
          }
        ]
        "#);

        let bare_response = Expression::Response {
            body: Box::new(Expression::String("hi".into())),
            init: ResponseInit::default(),
        };
        insta::assert_json_snapshot!(bare_response, @r#"
        [
          "response",
          "hi",
          {}
        ]
        "#);
    }

    #[test]
    fn test_date_expression_serialization() {
        let date_expr = Expression::Date(1234567890.123);
        insta::assert_json_snapshot!(date_expr, @r#"
        [
          "date",
          1234567890.123
        ]
        "#);

        // Zero timestamp
        let zero_date = Expression::Date(0.0);
        insta::assert_json_snapshot!(zero_date, @r#"
        [
          "date",
          0.0
        ]
        "#);

        // Negative timestamp
        let negative_date = Expression::Date(-1000.5);
        insta::assert_json_snapshot!(negative_date, @r#"
        [
          "date",
          -1000.5
        ]
        "#);
    }

    #[test]
    fn test_bytes_expression_serialization() {
        let bytes_expr = Expression::Bytes("aGVsbG8h".into()); // base64 for "hello!"
        insta::assert_json_snapshot!(bytes_expr, @r#"
        [
          "bytes",
          "aGVsbG8h"
        ]
        "#);

        // Empty bytes
        let empty_bytes = Expression::Bytes("".into());
        insta::assert_json_snapshot!(empty_bytes, @r#"
        [
          "bytes",
          ""
        ]
        "#);
    }

    #[test]
    fn test_bigint_expression_serialization() {
        let bigint_expr = Expression::BigInt("123456789012345678901234567890".into());
        insta::assert_json_snapshot!(bigint_expr, @r#"
        [
          "bigint",
          "123456789012345678901234567890"
        ]
        "#);

        // Small bigint
        let small_bigint = Expression::BigInt("42".into());
        insta::assert_json_snapshot!(small_bigint, @r#"
        [
          "bigint",
          "42"
        ]
        "#);

        // Negative bigint
        let negative_bigint = Expression::BigInt("-999999999999999999999".into());
        insta::assert_json_snapshot!(negative_bigint, @r#"
        [
          "bigint",
          "-999999999999999999999"
        ]
        "#);
    }

    #[test]
    fn test_undefined_expression_serialization() {
        let undefined_expr = Expression::Undefined;
        insta::assert_json_snapshot!(undefined_expr, @r#"
        [
          "undefined"
        ]
        "#);
    }

    #[test]
    fn test_import_expression_serialization() {
        // Basic import without operation (stub)
        let import_stub = Expression::Import {
            id: 42,
            operation: None,
            resolution: Resolution::Stub,
        };
        insta::assert_json_snapshot!(import_stub, @r#"
        [
          "import",
          42
        ]
        "#);

        // Basic pipeline without operation (promise)
        let import_promise = Expression::Import {
            id: -1,
            operation: None,
            resolution: Resolution::Promise,
        };
        insta::assert_json_snapshot!(import_promise, @r#"
        [
          "pipeline",
          -1
        ]
        "#);

        // Zero ID
        let import_zero = Expression::Import {
            id: 0,
            operation: None,
            resolution: Resolution::Stub,
        };
        insta::assert_json_snapshot!(import_zero, @r#"
        [
          "import",
          0
        ]
        "#);
    }

    #[test]
    fn test_import_with_property_operation() {
        // Simple property access
        let import_prop = Expression::Import {
            id: 1,
            operation: Some(ImportOperation::Prop {
                path: Box::new([PathSegment::Name("foo".into())]),
            }),
            resolution: Resolution::Stub,
        };
        insta::assert_json_snapshot!(import_prop, @r#"
        [
          "import",
          1,
          [
            "foo"
          ]
        ]
        "#);

        // Nested property access
        let nested_prop = Expression::Import {
            id: 2,
            operation: Some(ImportOperation::Prop {
                path: Box::new([
                    PathSegment::Name("obj".into()),
                    PathSegment::Name("nested".into()),
                    PathSegment::Name("prop".into()),
                ]),
            }),
            resolution: Resolution::Promise,
        };
        insta::assert_json_snapshot!(nested_prop, @r#"
        [
          "pipeline",
          2,
          [
            "obj",
            "nested",
            "prop"
          ]
        ]
        "#);

        // Array index access
        let array_access = Expression::Import {
            id: 3,
            operation: Some(ImportOperation::Prop {
                path: Box::new([PathSegment::Name("array".into()), PathSegment::Index(5)]),
            }),
            resolution: Resolution::Stub,
        };
        insta::assert_json_snapshot!(array_access, @r#"
        [
          "import",
          3,
          [
            "array",
            5
          ]
        ]
        "#);
    }

    #[test]
    fn test_import_with_call_operation() {
        // Simple method call
        let method_call = Expression::Import {
            id: 10,
            operation: Some(ImportOperation::Call {
                path: Box::new([PathSegment::Name("method".into())]),
                args: Box::new([Expression::Int(42)]),
            }),
            resolution: Resolution::Promise,
        };
        insta::assert_json_snapshot!(method_call, @r#"
        [
          "pipeline",
          10,
          [
            "method"
          ],
          [
            42
          ]
        ]
        "#);

        // Method call with multiple arguments
        let multi_arg_call = Expression::Import {
            id: 11,
            operation: Some(ImportOperation::Call {
                path: Box::new([PathSegment::Name("calculate".into())]),
                args: Box::new([
                    Expression::Int(10),
                    Expression::String("test".into()),
                    Expression::Bool(true),
                ]),
            }),
            resolution: Resolution::Stub,
        };
        insta::assert_json_snapshot!(multi_arg_call, @r#"
        [
          "import",
          11,
          [
            "calculate"
          ],
          [
            10,
            "test",
            true
          ]
        ]
        "#);

        // Nested method call
        let nested_call = Expression::Import {
            id: 12,
            operation: Some(ImportOperation::Call {
                path: Box::new([
                    PathSegment::Name("obj".into()),
                    PathSegment::Index(0),
                    PathSegment::Name("method".into()),
                ]),
                args: Box::new([]),
            }),
            resolution: Resolution::Promise,
        };
        insta::assert_json_snapshot!(nested_call, @r#"
        [
          "pipeline",
          12,
          [
            "obj",
            0,
            "method"
          ],
          []
        ]
        "#);
    }

    #[test]
    fn test_writable_expression_serialization() {
        let writable = Expression::Writable { export_id: 5 };
        insta::assert_json_snapshot!(writable, @r#"
        [
          "writable",
          5
        ]
        "#);

        // Negative export ID
        let writable_neg = Expression::Writable { export_id: -3 };
        insta::assert_json_snapshot!(writable_neg, @r#"
        [
          "writable",
          -3
        ]
        "#);
    }

    #[test]
    fn test_readable_expression_serialization() {
        let readable = Expression::Readable { import_id: 3 };
        insta::assert_json_snapshot!(readable, @r#"
        [
          "readable",
          3
        ]
        "#);

        // Negative import ID
        let readable_neg = Expression::Readable { import_id: -1 };
        insta::assert_json_snapshot!(readable_neg, @r#"
        [
          "readable",
          -1
        ]
        "#);
    }

    #[test]
    fn test_export_expression_serialization() {
        // Export stub
        let export_stub = Expression::Export {
            id: -10,
            resolution: Resolution::Stub,
        };
        insta::assert_json_snapshot!(export_stub, @r#"
        [
          "export",
          -10
        ]
        "#);

        // Export promise
        let export_promise = Expression::Export {
            id: -5,
            resolution: Resolution::Promise,
        };
        insta::assert_json_snapshot!(export_promise, @r#"
        [
          "promise",
          -5
        ]
        "#);
    }

    #[test]
    fn test_remap_expression_serialization() {
        // Simple remap
        let simple_remap = Expression::Remap(Box::new(Remap {
            import_id: 1,
            property_path: Box::new([PathSegment::Name("items".into())]),
            captures: Box::new([Capture {
                ty: CaptureType::Import,
                id: 2,
            }]),
            instructions: Box::new([Expression::Int(42)]),
        }));
        insta::assert_json_snapshot!(simple_remap, @r#"
        [
          "remap",
          1,
          [
            "items"
          ],
          [
            [
              "import",
              2
            ]
          ],
          [
            42
          ]
        ]
        "#);

        // Complex remap with multiple captures and instructions
        let complex_remap = Expression::Remap(Box::new(Remap {
            import_id: 5,
            property_path: Box::new([PathSegment::Name("data".into()), PathSegment::Index(0)]),
            captures: Box::new([
                Capture {
                    ty: CaptureType::Import,
                    id: 10,
                },
                Capture {
                    ty: CaptureType::Export,
                    id: -3,
                },
            ]),
            instructions: Box::new([
                Expression::Import {
                    id: -1,
                    operation: None,
                    resolution: Resolution::Promise,
                },
                Expression::String("processed".into()),
            ]),
        }));
        insta::assert_json_snapshot!(complex_remap, @r#"
        [
          "remap",
          5,
          [
            "data",
            0
          ],
          [
            [
              "import",
              10
            ],
            [
              "export",
              -3
            ]
          ],
          [
            [
              "pipeline",
              -1
            ],
            "processed"
          ]
        ]
        "#);
    }

    #[test]
    fn test_path_segment_serialization() {
        // String path segment
        let name_segment = PathSegment::Name("property".into());
        insta::assert_json_snapshot!(name_segment, @r#""property""#);

        // Index path segment
        let index_segment = PathSegment::Index(42);
        insta::assert_json_snapshot!(index_segment, @"42");

        // Zero index
        let zero_index = PathSegment::Index(0);
        insta::assert_json_snapshot!(zero_index, @"0");
    }

    #[test]
    fn test_capture_serialization() {
        // Import capture
        let import_capture = Capture {
            ty: CaptureType::Import,
            id: 5,
        };
        insta::assert_json_snapshot!(import_capture, @r#"
        [
          "import",
          5
        ]
        "#);

        // Export capture
        let export_capture = Capture {
            ty: CaptureType::Export,
            id: -3,
        };
        insta::assert_json_snapshot!(export_capture, @r#"
        [
          "export",
          -3
        ]
        "#);
    }

    #[test]
    fn test_complex_nested_structures() {
        // Complex nested object similar to the JavaScript reference tests
        let mut obj = BTreeMap::new();
        obj.insert(
            "level1".into(),
            Expression::Object({
                let mut inner = BTreeMap::new();
                inner.insert(
                    "level2".into(),
                    Expression::Object({
                        let mut level2 = BTreeMap::new();
                        level2.insert(
                            "level3".into(),
                            Expression::Object({
                                let mut level3 = BTreeMap::new();
                                level3.insert(
                                    "array".into(),
                                    Expression::Array(Box::new([
                                        Expression::Int(1),
                                        Expression::Int(2),
                                        Expression::Object({
                                            let mut nested = BTreeMap::new();
                                            nested.insert(
                                                "nested".into(),
                                                Expression::String("deep".into()),
                                            );
                                            nested
                                        }),
                                    ])),
                                );
                                level3.insert("date".into(), Expression::Date(5678.0));
                                level3.insert("nullVal".into(), Expression::Null);
                                level3.insert("undefinedVal".into(), Expression::Undefined);
                                level3
                            }),
                        );
                        level2
                    }),
                );
                inner
            }),
        );
        obj.insert(
            "top_array".into(),
            Expression::Array(Box::new([
                Expression::Array(Box::new([Expression::Int(1), Expression::Int(2)])),
                Expression::Array(Box::new([Expression::Int(3), Expression::Int(4)])),
            ])),
        );

        let complex_expr = Expression::Object(obj);
        insta::assert_json_snapshot!(complex_expr);
    }
}

#[cfg(test)]
mod message_tests {
    use super::*;

    #[test]
    fn test_push_message_serialization() {
        let push_int = Message::Push(Expression::Int(42));
        insta::assert_json_snapshot!(push_int, @r#"
        [
          "push",
          42
        ]
        "#);

        let push_string = Message::Push(Expression::String("hello".into()));
        insta::assert_json_snapshot!(push_string, @r#"
        [
          "push",
          "hello"
        ]
        "#);

        let push_complex = Message::Push(Expression::Object({
            let mut obj = BTreeMap::new();
            obj.insert("key".into(), Expression::Bool(true));
            obj
        }));
        insta::assert_json_snapshot!(push_complex, @r#"
        [
          "push",
          {
            "key": true
          }
        ]
        "#);
    }

    #[test]
    fn test_pull_message_serialization() {
        let pull_positive = Message::Pull(123);
        insta::assert_json_snapshot!(pull_positive, @r#"
        [
          "pull",
          123
        ]
        "#);

        let pull_negative = Message::Pull(-456);
        insta::assert_json_snapshot!(pull_negative, @r#"
        [
          "pull",
          -456
        ]
        "#);

        let pull_zero = Message::Pull(0);
        insta::assert_json_snapshot!(pull_zero, @r#"
        [
          "pull",
          0
        ]
        "#);
    }

    #[test]
    fn test_resolve_message_serialization() {
        let resolve_simple = Message::Resolve {
            export_id: -5,
            value: Expression::String("resolved".into()),
        };
        insta::assert_json_snapshot!(resolve_simple, @r#"
        [
          "resolve",
          -5,
          "resolved"
        ]
        "#);

        let resolve_complex = Message::Resolve {
            export_id: -10,
            value: Expression::Array(Box::new([
                Expression::Int(1),
                Expression::Int(2),
                Expression::Int(3),
            ])),
        };
        insta::assert_json_snapshot!(resolve_complex, @r#"
        [
          "resolve",
          -10,
          [
            [
              1,
              2,
              3
            ]
          ]
        ]
        "#);
    }

    #[test]
    fn test_reject_message_serialization() {
        let reject_error = Message::Reject {
            export_id: -10,
            value: Expression::Error(Box::new(Error::new("Error", "rejected"))),
        };
        insta::assert_json_snapshot!(reject_error, @r#"
        [
          "reject",
          -10,
          [
            "error",
            "Error",
            "rejected"
          ]
        ]
        "#);

        let mut err = Error::new("TimeoutError", "operation timed out");
        err.stack = Some("at timeout handler".into());
        let reject_with_stack = Message::Reject {
            export_id: -20,
            value: Expression::Error(Box::new(err)),
        };
        insta::assert_json_snapshot!(reject_with_stack, @r#"
        [
          "reject",
          -20,
          [
            "error",
            "TimeoutError",
            "operation timed out",
            "at timeout handler"
          ]
        ]
        "#);
    }

    #[test]
    fn test_release_message_serialization() {
        let release_msg = Message::Release {
            import_id: 100,
            refcount: 5,
        };
        insta::assert_json_snapshot!(release_msg, @r#"
        [
          "release",
          100,
          5
        ]
        "#);

        let release_zero_refcount = Message::Release {
            import_id: 50,
            refcount: 0,
        };
        insta::assert_json_snapshot!(release_zero_refcount, @r#"
        [
          "release",
          50,
          0
        ]
        "#);

        let release_high_refcount = Message::Release {
            import_id: 1,
            refcount: 999,
        };
        insta::assert_json_snapshot!(release_high_refcount, @r#"
        [
          "release",
          1,
          999
        ]
        "#);
    }

    #[test]
    fn test_stream_message_serialization() {
        let stream_int = Message::Stream(Expression::Int(42));
        insta::assert_json_snapshot!(stream_int, @r#"
        [
          "stream",
          42
        ]
        "#);

        // Stream with a complex expression (import call)
        let stream_call = Message::Stream(Expression::Import {
            id: 1,
            operation: Some(ImportOperation::Call {
                path: Box::new([PathSegment::Name("write".into())]),
                args: Box::new([Expression::String("chunk".into())]),
            }),
            resolution: Resolution::Promise,
        });
        insta::assert_json_snapshot!(stream_call, @r#"
        [
          "stream",
          [
            "pipeline",
            1,
            [
              "write"
            ],
            [
              "chunk"
            ]
          ]
        ]
        "#);
    }

    #[test]
    fn test_pipe_message_serialization() {
        let pipe = Message::Pipe;
        insta::assert_json_snapshot!(pipe, @r#"
        [
          "pipe"
        ]
        "#);
    }

    #[test]
    fn test_abort_message_serialization() {
        let abort_simple = Message::Abort(Expression::String("Connection lost".into()));
        insta::assert_json_snapshot!(abort_simple, @r#"
        [
          "abort",
          "Connection lost"
        ]
        "#);

        let mut err = Error::new("FatalError", "Connection terminated");
        err.stack = Some("stack trace".into());
        let abort_error = Message::Abort(Expression::Error(Box::new(err)));
        insta::assert_json_snapshot!(abort_error, @r#"
        [
          "abort",
          [
            "error",
            "FatalError",
            "Connection terminated",
            "stack trace"
          ]
        ]
        "#);
    }
}

#[cfg(test)]
mod roundtrip_tests {
    use super::*;

    #[test]
    fn test_expression_roundtrip_serialization() {
        let test_cases = vec![
            Expression::Null,
            Expression::Int(42),
            Expression::Int(-100),
            Expression::Float(3.14159),
            Expression::Float(-2.718),
            Expression::String("test string".into()),
            Expression::String("".into()),
            Expression::Bool(true),
            Expression::Bool(false),
            Expression::Undefined,
            Expression::Date(1640995200000.0),    // Jan 1, 2022
            Expression::Bytes("dGVzdA==".into()), // base64 "test"
            Expression::BigInt("12345678901234567890".into()),
            Expression::Error(Box::new(Error::new("TypeError", "test error"))),
            Expression::Array(Box::new([
                Expression::Int(1),
                Expression::String("two".into()),
                Expression::Bool(true),
            ])),
            Expression::Object({
                BTreeMap::from([
                    ("a".into(), Expression::Int(1)),
                    ("b".into(), Expression::String("text".into())),
                ])
            }),
            Expression::Import {
                id: 42,
                operation: None,
                resolution: Resolution::Stub,
            },
            Expression::Export {
                id: -10,
                resolution: Resolution::Promise,
            },
            Expression::Writable { export_id: 5 },
            Expression::Readable { import_id: 3 },
        ];

        for (i, original) in test_cases.into_iter().enumerate() {
            let json = serde_json::to_string(&original).unwrap();
            let deserialized: Expression = serde_json::from_str(&json).unwrap();

            // Re-serialize to ensure consistency
            let json2 = serde_json::to_string(&deserialized).unwrap();
            assert_eq!(json, json2, "Roundtrip failed for test case {}", i);

            insta::assert_json_snapshot!(format!("roundtrip_case_{}", i), original);
        }
    }

    #[test]
    fn test_message_roundtrip_serialization() {
        let test_messages = vec![
            Message::Push(Expression::Int(42)),
            Message::Pull(123),
            Message::Resolve {
                export_id: -5,
                value: Expression::String("success".into()),
            },
            Message::Reject {
                export_id: -10,
                value: Expression::Error(Box::new(Error::new("Error", "failed"))),
            },
            Message::Release {
                import_id: 100,
                refcount: 3,
            },
            Message::Abort(Expression::String("shutdown".into())),
            Message::Stream(Expression::Int(1)),
            Message::Pipe,
        ];

        for (i, original) in test_messages.into_iter().enumerate() {
            let json = serde_json::to_string(&original).unwrap();
            let deserialized: Message = serde_json::from_str(&json).unwrap();

            // Re-serialize to ensure consistency
            let json2 = serde_json::to_string(&deserialized).unwrap();
            assert_eq!(json, json2, "Message roundtrip failed for test case {}", i);

            insta::assert_json_snapshot!(format!("message_roundtrip_case_{}", i), original);
        }
    }
}

#[cfg(test)]
mod edge_case_tests {
    use super::*;

    #[test]
    fn test_edge_case_values() {
        // Maximum and minimum integer values
        let max_int = Expression::Int(i64::MAX);
        insta::assert_json_snapshot!(max_int);

        let min_int = Expression::Int(i64::MIN);
        insta::assert_json_snapshot!(min_int);

        // Special float values
        let positive_infinity = Expression::Float(f64::INFINITY);
        insta::assert_json_snapshot!(positive_infinity);

        let negative_infinity = Expression::Float(f64::NEG_INFINITY);
        insta::assert_json_snapshot!(negative_infinity);

        let nan_value = Expression::Float(f64::NAN);
        insta::assert_json_snapshot!(nan_value);

        // Empty containers
        let empty_array = Expression::Array(Box::new([]));
        insta::assert_json_snapshot!(empty_array, @r"
        [
          []
        ]
        ");

        let empty_object = Expression::Object(BTreeMap::new());
        insta::assert_json_snapshot!(empty_object, @"{}");

        // Empty strings in various contexts
        let empty_string = Expression::String("".into());
        insta::assert_json_snapshot!(empty_string, @r#""""#);

        let empty_bigint = Expression::BigInt("".into());
        insta::assert_json_snapshot!(empty_bigint, @r#"
        [
          "bigint",
          ""
        ]
        "#);

        let empty_bytes = Expression::Bytes("".into());
        insta::assert_json_snapshot!(empty_bytes, @r#"
        [
          "bytes",
          ""
        ]
        "#);
    }

    #[test]
    fn test_unicode_and_special_characters() {
        // Unicode strings
        let unicode_string = Expression::String("Hello, 世界! 🌍".into());
        insta::assert_json_snapshot!(unicode_string);

        // Strings with escape characters
        let escaped_string = Expression::String("Line 1\nLine 2\tTabbed".into());
        insta::assert_json_snapshot!(escaped_string);

        // Object keys with special characters
        let mut special_obj = BTreeMap::new();
        special_obj.insert("key with spaces".into(), Expression::Int(1));
        special_obj.insert("key-with-dashes".into(), Expression::Int(2));
        special_obj.insert("key_with_underscores".into(), Expression::Int(3));
        special_obj.insert("keyWithCamelCase".into(), Expression::Int(4));
        let special_key_obj = Expression::Object(special_obj);
        insta::assert_json_snapshot!(special_key_obj);
    }

    #[test]
    fn test_deeply_nested_structures() {
        // Create a deeply nested structure to test recursion limits
        let mut current = Expression::Int(42);
        for i in 0..10 {
            let mut obj = BTreeMap::new();
            obj.insert(format!("level_{}", i).into(), current);
            current = Expression::Object(obj);
        }
        insta::assert_json_snapshot!(current);
    }
}

#[cfg(test)]
mod deserialization_tests {
    use super::*;

    // --- Expression rejection tests ---

    #[test]
    fn test_writable_missing_id() {
        let result: Result<Expression, _> = serde_json::from_str(r#"["writable"]"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_writable_extra_element() {
        let result: Result<Expression, _> = serde_json::from_str(r#"["writable", 5, "extra"]"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_readable_missing_id() {
        let result: Result<Expression, _> = serde_json::from_str(r#"["readable"]"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_readable_extra_element() {
        let result: Result<Expression, _> = serde_json::from_str(r#"["readable", 3, "extra"]"#);
        assert!(result.is_err());
    }

    // --- Message rejection tests ---

    #[test]
    fn test_stream_missing_expression() {
        let result: Result<Message, _> = serde_json::from_str(r#"["stream"]"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_stream_extra_element() {
        let result: Result<Message, _> = serde_json::from_str(r#"["stream", 42, "extra"]"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_pipe_extra_element() {
        let result: Result<Message, _> = serde_json::from_str(r#"["pipe", "extra"]"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_error_three_element_form() {
        let expr: Expression =
            serde_json::from_str(r#"["error", "TypeError", "bad input"]"#).unwrap();
        let Expression::Error(e) = expr else {
            panic!("expected Error")
        };
        assert_eq!(&*e.ty, "TypeError");
        assert_eq!(&*e.message, "bad input");
        assert!(e.stack.is_none());
        assert!(e.props.is_none());
    }

    #[test]
    fn test_error_four_element_form() {
        let expr: Expression =
            serde_json::from_str(r#"["error", "RangeError", "out of range", "at foo:1"]"#).unwrap();
        let Expression::Error(e) = expr else {
            panic!("expected Error")
        };
        assert_eq!(&*e.ty, "RangeError");
        assert_eq!(&*e.stack.unwrap(), "at foo:1");
        assert!(e.props.is_none());
    }

    #[test]
    fn test_error_five_element_form_with_stack() {
        let expr: Expression =
            serde_json::from_str(r#"["error", "Error", "msg", "at foo:1", {"cause": "bad"}]"#)
                .unwrap();
        let Expression::Error(e) = expr else {
            panic!("expected Error")
        };
        assert_eq!(&*e.stack.unwrap(), "at foo:1");
        let props = e.props.expect("props present");
        let Some(Expression::String(cause)) = props.get("cause") else {
            panic!("expected string cause");
        };
        assert_eq!(&**cause, "bad");
    }

    #[test]
    fn test_error_five_element_form_null_stack() {
        let expr: Expression =
            serde_json::from_str(r#"["error", "Error", "msg", null, {"cause": "bad"}]"#).unwrap();
        let Expression::Error(e) = expr else {
            panic!("expected Error")
        };
        assert!(e.stack.is_none());
        let props = e.props.expect("props present");
        let Some(Expression::String(cause)) = props.get("cause") else {
            panic!("expected string cause");
        };
        assert_eq!(&**cause, "bad");
    }

    #[test]
    fn test_float_special_value_deserialization() {
        let inf: Expression = serde_json::from_str(r#"["inf"]"#).unwrap();
        let Expression::Float(inf) = inf else {
            panic!("expected Float")
        };
        assert_eq!(inf, f64::INFINITY);

        let neg_inf: Expression = serde_json::from_str(r#"["-inf"]"#).unwrap();
        let Expression::Float(neg_inf) = neg_inf else {
            panic!("expected Float")
        };
        assert_eq!(neg_inf, f64::NEG_INFINITY);

        let nan: Expression = serde_json::from_str(r#"["nan"]"#).unwrap();
        let Expression::Float(nan) = nan else {
            panic!("expected Float")
        };
        assert!(nan.is_nan());
    }

    #[test]
    fn test_float_special_value_extra_element() {
        assert!(serde_json::from_str::<Expression>(r#"["inf", 1]"#).is_err());
        assert!(serde_json::from_str::<Expression>(r#"["-inf", 1]"#).is_err());
        assert!(serde_json::from_str::<Expression>(r#"["nan", 1]"#).is_err());
    }

    #[test]
    fn test_blob_deserialization() {
        let expr: Expression =
            serde_json::from_str(r#"["blob", "text/plain", ["readable", 7]]"#).unwrap();
        let Expression::Blob {
            mime_type,
            readable,
        } = expr
        else {
            panic!("expected Blob")
        };
        assert_eq!(&*mime_type, "text/plain");
        let Expression::Readable { import_id } = *readable else {
            panic!("expected Readable")
        };
        assert_eq!(import_id, 7);
    }

    #[test]
    fn test_blob_missing_readable() {
        assert!(serde_json::from_str::<Expression>(r#"["blob", "text/plain"]"#).is_err());
    }

    #[test]
    fn test_blob_extra_element() {
        let result: Result<Expression, _> =
            serde_json::from_str(r#"["blob", "text/plain", ["readable", 7], "extra"]"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_headers_deserialization() {
        let expr: Expression =
            serde_json::from_str(r#"["headers", [["content-type", "text/plain"]]]"#).unwrap();
        let Expression::Headers { pairs } = expr else {
            panic!("expected Headers")
        };
        assert_eq!(pairs.len(), 1);
        let (name, value) = &pairs[0];
        assert_eq!(&**name, "content-type");
        assert_eq!(&**value, "text/plain");
    }

    #[test]
    fn test_headers_extra_element() {
        let result: Result<Expression, _> = serde_json::from_str(r#"["headers", [], "extra"]"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_request_deserialization() {
        let expr: Expression = serde_json::from_str(
            r#"["request", "https://example.com/", {"method": "POST", "referrerPolicy": "no-referrer"}]"#,
        )
        .unwrap();
        let Expression::Request { url, init } = expr else {
            panic!("expected Request")
        };
        assert_eq!(&*url, "https://example.com/");
        assert_eq!(init.method.as_deref(), Some("POST"));
        assert!(init.body.is_none());
        // Non-typed init properties are preserved in `other`, keyed by wire name
        let Some(RawValue::String(referrer_policy)) = init.other.get("referrerPolicy") else {
            panic!("expected referrerPolicy in other");
        };
        assert_eq!(&**referrer_policy, "no-referrer");
    }

    #[test]
    fn test_request_preserves_unknown_init_field() {
        let expr: Expression = serde_json::from_str(
            r#"["request", "https://example.com/", {"method": "GET", "futureField": "soon"}]"#,
        )
        .unwrap();
        let Expression::Request { init, .. } = expr else {
            panic!("expected Request")
        };
        assert_eq!(init.method.as_deref(), Some("GET"));
        let Some(RawValue::String(future)) = init.other.get("futureField") else {
            panic!("expected futureField in other");
        };
        assert_eq!(&**future, "soon");
    }

    #[test]
    fn test_request_other_accepts_positive_integer() {
        let expr: Expression =
            serde_json::from_str(r#"["request", "https://example.com/", {"redirectCount": 3}]"#)
                .unwrap();
        let Expression::Request { init, .. } = expr else {
            panic!("expected Request")
        };
        let Some(RawValue::Int(count)) = init.other.get("redirectCount") else {
            panic!("expected redirectCount in other");
        };
        assert_eq!(*count, 3);
    }

    #[test]
    fn test_request_extra_element() {
        let result: Result<Expression, _> =
            serde_json::from_str(r#"["request", "https://example.com/", {}, "extra"]"#);
        assert!(result.is_err());
    }

    #[test]
    fn test_response_deserialization() {
        let expr: Expression = serde_json::from_str(
            r#"["response", null, {"status": 200, "statusText": "OK", "extra": "kept"}]"#,
        )
        .unwrap();
        let Expression::Response { body, init } = expr else {
            panic!("expected Response")
        };
        let Expression::Null = *body else {
            panic!("expected Null body")
        };
        assert_eq!(init.status, Some(200));
        assert_eq!(init.status_text.as_deref(), Some("OK"));
        // Non-typed init properties are preserved in `other`, keyed by wire name
        let Some(RawValue::String(extra)) = init.other.get("extra") else {
            panic!("expected extra in other");
        };
        assert_eq!(&**extra, "kept");
    }

    #[test]
    fn test_response_extra_element() {
        let result: Result<Expression, _> =
            serde_json::from_str(r#"["response", null, {}, "extra"]"#);
        assert!(result.is_err());
    }
}
