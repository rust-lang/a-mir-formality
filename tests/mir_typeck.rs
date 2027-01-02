use a_mir_formality::{crates, BorrowCheckFailure, FormalityTest};
use formality_core::test;

/// Test assign statement with locals at rhs.
#[test]
fn test_assign_statement_local_only() {
    FormalityTest::new(crates![crate Foo {
        fn foo (v1: u32) -> u32 {
            return v1;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

// Test assign statement with constant at rhs.
#[test]
fn test_assign_constant() {
    FormalityTest::new(crates![crate Foo {
        fn foo () -> u8 {
            let v1: u16 = 5_u16;
            let v2: u32 = 5_u32;
            let v3: u64 = 5_u64;
            let v4: usize = 5_usize;
            let v5: i8 = 5_i8;
            let v6: i16 = 5_i16;
            let v7: i32 = 5_i32;
            let v8: i64 = 5_i64;
            let v9: isize = 5_isize;
            let v10: bool = false;
            return 5_u8;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

// Test valid program with Terminator::Switch.
#[test]
#[ignore = "needs switch/branching constructs in expr grammar"]
fn test_switch_statment() {
    FormalityTest::new(crates![crate Foo {
        fn foo () -> u32 = minirust {
            exists {
                let v1: u32;

                bb0: {
                    statements {
                        local(v1) = constant(0: u32);
                    }
                    switch(load(local(v1))) -> [(0: bb1), (1: bb2)] otherwise: bb3;
                }

                bb1: {
                    statements {
                        local(_return) = constant(1: u32);
                    }
                    return;
                }

                bb2: {
                    statements {
                        local(_return) = constant(2: u32);
                    }
                    return;
                }

                bb3: {
                    statements {
                    }
                    return;
                }
            }
        };
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test returning a parameter (previously tested goto terminator in MIR).
#[test]
fn test_goto_terminator() {
    FormalityTest::new(crates![crate Foo {
        fn foo (v1: u32) -> u32 {
            return v1;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test cyclic control flow (a loop).
/// A silly but valid infinite loop that reads and writes a variable.
#[test]
fn test_cyclic_goto() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> u32 {
            let v0: u32 = 0_u32;
            loop {
                v0 = v0;
            }
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Returns true (Expr::True) type-checking coverage
#[test]
fn test_ret_true() {
    FormalityTest::new(crates![crate Foo {
        fn foo () -> bool {
            return true;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

// if / else (Stmt::If) bool condition, each arm returns a u32.
#[test]
fn if_else() {
    FormalityTest::new(crates![crate Foo {
        fn foo (b: bool) -> u32 {
            if b {
                return 1_u32;
            } else {
                return 2_u32;
            }
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

// if / else (Stmt::If) with different return types.
#[test]
fn if_else_different_return_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo (b: bool) -> u32 {
            if b {
                return 1_u32;
            } else {
                return false;
            }
        }
    }])
        .rustc_err(expect_test::expect![[r#"
            error[E0308]: mismatched types
             --> lib.rs
              |
            1 | pub fn foo(mut b: bool) -> u32 {
              |                            --- expected `u32` because of return type
            ...
            5 |         return false;
              |                ^^^^^ expected `u32`, found `bool`

            For more information about this error, try `rustc --explain E0308`.
            error: could not compile `Foo` (lib) due to 1 previous error
        "#]])
        .err(expect_test::expect![[r#"
            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: bool, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: bool, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Test valid call: bar calls foo.
#[test]
fn test_call_terminator() {
    FormalityTest::new(crates![crate Foo {
        fn foo(v1: u32) -> u32 {
            return v1;
        }

        fn bar(v1: u32) -> u32 {
            let v0: u32 = foo(v1);
            return v0;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test valid place mention statement.
/// This is equivalent to:
/// ```
///    fn foo(v1: u32) -> u32 {
///      _return;
///      return v1;
///    }
///
/// ```
#[test]
fn test_place_mention_statement() {
    FormalityTest::new(crates![crate Foo {
        fn foo (v1: u32) -> u32 {
            return v1;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test valid StorageLive and StorageDead statements.
#[test]
#[ignore = "needs StorageLive/StorageDead in expr grammar"]
fn test_storage_live_dead() {
    FormalityTest::new(crates![crate Foo {
        fn foo (v1: u32) -> u32 = minirust {
            exists {
                let v2: u32;

                bb0: {
                    statements {
                        local(_return) = load(local(v1));
                        StorageLive(v2);
                        StorageDead(v2);
                    }
                    return;
                }
            }
        };
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test valid program that uses struct.
#[test]
fn test_struct() {
    FormalityTest::new(crates![crate Foo {
        struct Dummy {
            value: u32,
            is_true: bool,
        }

        fn foo (v1: u32) -> u32 {
            let v2: Dummy = Dummy { value: 1_u32, is_true: false };
            v2.value = 2_u32;
            return v1;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test let statement with well-formed type
#[test]
fn test_let_with_well_formed_type() {
    FormalityTest::new(crates![crate Foo {
        trait Trait1 {}
        struct S1<T> {
            t: T,
        }
        fn foo() -> () {
            let s1: S1<u8>;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test let statement with ill-formed type
#[test]
fn test_let_with_ill_formed_type() {
    FormalityTest::new(crates![crate Foo {
        trait Trait1 {}
        struct S1 {}
        struct S2<T> where T: Trait1 {
            t: T,
        }
        fn foo() -> () {
            let s2: S2<S1>;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0277]: the trait bound `S1: Trait1` is not satisfied
          --> lib.rs
           |
        13 |     let mut s2: S2<S1>;
           |                 ^^^^^^ unsatisfied trait bound
           |
        help: the trait `Trait1` is not implemented for `S1`
          --> lib.rs
           |
         3 | pub struct S1 {}
           | ^^^^^^^^^^^^^
        help: this trait has no implementations, consider adding one
          --> lib.rs
           |
         1 | pub trait Trait1 {}
           | ^^^^^^^^^^^^^^^^
        note: required by a bound in `S2`
          --> lib.rs
           |
         5 | pub struct S2<T00: ?Sized>
           |            -- required by a bound in this struct
         6 | where
         7 |     T00: Trait1,
           |          ^^^^^^ required by this bound in `S2`

        For more information about this error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
                the rule "trait implied bound" at (prove_predicate.rs) failed because
                  expression evaluated to an empty collection: `decls.trait_invariants()`"#]])
}

// Test calling a function that does not exist.
#[test]
fn test_call_invalid_fn() {
    FormalityTest::new(crates![crate Foo {
        fn bar() -> u32 {
            let v1: u32 = foo(0_u32);
            return v1;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0425]: cannot find function `foo` in this scope
         --> lib.rs
          |
        2 |     let mut v1: u32 = foo(0_u32);
          |                       ^^^ not found in this scope

        For more information about this error, try `rustc --explain E0425`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        the rule "fn-ref" at (nll.rs) failed because
          no fn named `foo`

        the rule "local" at (nll.rs) failed because
          unknown local variable `foo`"#]])
}

#[test]
// Test what will happen if the type of arguments passed in is not subtype of what is expected.
fn test_pass_non_subtype_arg() {
    FormalityTest::new(crates![crate Foo {
                fn foo(v1: u32) -> u32 {
                    return v1;
                }

                fn bar(v1: ()) -> () {
                    let v0: () = foo(v1);
                    return v0;
                }
            }])
        .rustc_err(expect_test::expect![[r#"
            error[E0308]: mismatched types
             --> lib.rs
              |
            6 |     let mut v0: () = foo(v1);
              |                      --- ^^ expected `u32`, found `()`
              |                      |
              |                      arguments to this function are incorrect
              |
            note: function defined here
             --> lib.rs
              |
            1 | pub fn foo(mut v1: u32) -> u32 {
              |        ^^^ -----------

            error[E0308]: mismatched types
             --> lib.rs
              |
            6 |     let mut v0: () = foo(v1);
              |                 --   ^^^^^^^ expected `()`, found `u32`
              |                 |
              |                 expected due to this

            For more information about this error, try `rustc --explain E0308`.
            error: could not compile `Foo` (lib) due to 2 previous errors
        "#]])
        .err(expect_test::expect![[r#"
            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: (), assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: (), assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Test calling a generic function without turbofish (wrong number of type args: 0 vs 1).
#[test]
fn test_call_generic_fn_without_turbofish() {
    FormalityTest::new(crates![crate Foo {
        fn identity<T>(v1: T) -> T {
            return v1;
        }

        fn bar(v1: u32) -> u32 {
            let v0: u32 = identity(v1);
            return v0;
        }
    }])
    .rustc_ok() // rustc can deduce the generic type
    .err(expect_test::expect![[r#"
        the rule "fn-ref" at (nll.rs) failed because
          condition evaluated to false: `binder.len() == args.len()`

        the rule "local" at (nll.rs) failed because
          unknown local variable `identity`"#]])
}

/// Test calling a generic function with correct turbofish.
#[test]
fn test_call_generic_fn_with_turbofish() {
    FormalityTest::new(crates![crate Foo {
        fn identity<T>(v1: T) -> T {
            return v1;
        }

        fn bar(v1: u32) -> u32 {
            let v0: u32 = identity::<u32>(v1);
            return v0;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test calling a generic function with incorrect turbofish type.
#[test]
fn test_call_generic_fn_wrong_type_with_turbofish() {
    FormalityTest::new(crates![crate Foo {
                fn identity<T>(v1: T) -> T {
                    return v1;
                }

                fn bar(v1: u32) -> u32 {
                    let v0: u32 = identity::<bool>(v1);
                    return v0;
                }
            }])
        .rustc_err(expect_test::expect![[r#"
            error[E0308]: mismatched types
             --> lib.rs
              |
            6 |     let mut v0: u32 = identity::<bool>(v1);
              |                       ---------------- ^^ expected `bool`, found `u32`
              |                       |
              |                       arguments to this function are incorrect
              |
            help: the return type of this call is `u32` due to the type of the argument passed
             --> lib.rs
              |
            6 |     let mut v0: u32 = identity::<bool>(v1);
              |                       ^^^^^^^^^^^^^^^^^--^
              |                                        |
              |                                        this argument influences the return type of `identity`
            note: function defined here
             --> lib.rs
              |
            1 | pub fn identity<T00>(mut v1: T00) -> T00 {
              |        ^^^^^^^^      -----------

            error[E0308]: mismatched types
             --> lib.rs
              |
            6 |     let mut v0: u32 = identity::<bool>(v1);
              |                 ---   ^^^^^^^^^^^^^^^^^^^^ expected `u32`, found `bool`
              |                 |
              |                 expected due to this

            For more information about this error, try `rustc --explain E0308`.
            error: could not compile `Foo` (lib) due to 2 previous errors
        "#]])
        .err(expect_test::expect![[r#"
            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: bool, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: bool, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Test calling a generic function using turbofish syntax with an incorrect number of parameters.
#[test]
fn test_call_generic_fn_wrong_parameters_number_with_turbofish() {
    FormalityTest::new(crates![crate Foo {
        fn identity<T>(v1: T) -> T {
            return v1;
        }

        fn bar(v1: u32) -> u32 {
            let v0: u32 = identity::<u32>(v1, v1);
            return v0;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0061]: this function takes 1 argument but 2 arguments were supplied
         --> lib.rs
          |
        6 |     let mut v0: u32 = identity::<u32>(v1, v1);
          |                       ^^^^^^^^^^^^^^^     -- unexpected argument #2 of type `u32`
          |
        note: function defined here
         --> lib.rs
          |
        1 | pub fn identity<T00>(mut v1: T00) -> T00 {
          |        ^^^^^^^^
        help: remove the extra argument
          |
        6 -     let mut v0: u32 = identity::<u32>(v1, v1);
        6 +     let mut v0: u32 = identity::<u32>(v1);
          |

        For more information about this error, try `rustc --explain E0061`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
            the rule "call" at (nll.rs) failed because
              condition evaluated to false: `input_args.len() == args.len()`"#]])
}

/// Test calling a generic function with wrong number of type args via turbofish.
#[test]
fn test_call_generic_fn_wrong_arity() {
    FormalityTest::new(crates![crate Foo {
        fn identity<T>(v1: T) -> T {
            return v1;
        }

        fn bar(v1: u32) -> u32 {
            let v0: u32 = identity::<u32, u32>(v1);
            return v0;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0107]: function takes 1 generic argument but 2 generic arguments were supplied
         --> lib.rs
          |
        6 |     let mut v0: u32 = identity::<u32, u32>(v1);
          |                       ^^^^^^^^      ----- help: remove the unnecessary generic argument
          |                       |
          |                       expected 1 generic argument
          |
        note: function defined here, with 1 generic parameter: `T00`
         --> lib.rs
          |
        1 | pub fn identity<T00>(mut v1: T00) -> T00 {
          |        ^^^^^^^^ ---

        For more information about this error, try `rustc --explain E0107`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        the rule "fn-ref" at (nll.rs) failed because
          condition evaluated to false: `binder.len() == args.len()`"#]])
}

/// Test what will happen if the declared and actual return type are not compatible.
/// This is equivalent to:
/// ```
/// fn foo(v1: ()) -> u32 {
///     let v0: ();
///     v0 = v1;
///     return v0;
/// }
/// ```
#[test]
fn test_incompatible_return_type() {
    FormalityTest::new(crates![crate Foo {
                fn foo (v1: ()) -> u32 {
                    return v1;
                }
            }])
        .rustc_err(expect_test::expect![[r#"
            error[E0308]: mismatched types
             --> lib.rs
              |
            1 | pub fn foo(mut v1: ()) -> u32 {
              |                           --- expected `u32` because of return type
            2 |     return v1;
              |            ^^ expected `u32`, found `()`

            For more information about this error, try `rustc --explain E0308`.
            error: could not compile `Foo` (lib) due to 1 previous error
        "#]])
        .err(expect_test::expect![[r#"
            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: (), assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: (), assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

// Test the behaviour of having unitialised return local variable.
// FIXME(#209, #296): This test should fail but currently passes due to removed return place initialization check
#[test]
#[ignore = "needs uninitialized return detection in expr grammar"]
fn test_uninitialised_return_type() {
    FormalityTest::new(crates![crate Foo {
        fn foo () -> u32 = minirust {
            exists {
                bb0: {
                    statements {
                    }
                    return;
                }
            }
        };
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test switch terminator with invalid type in Terminator::Switch.
#[test]
#[ignore = "needs switch/branching constructs in expr grammar"]
fn test_invalid_value_in_switch_terminator() {
    FormalityTest::new(crates![crate Foo {
        fn foo () -> bool = minirust {
            exists {
                bb0: {
                    statements {
                        local(_return) = constant(false);
                    }
                    switch(load(local(_return))) -> [(0: bb1), (1: bb2)] otherwise: bb3;
                }

                bb1: {
                    statements {
                    }
                    return;
                }

                bb2: {
                    statements {
                    }
                    return;
                }

                bb3: {
                    statements {
                    }
                    return;
                }
            }
        };
    }])
    .rustc_err(expect_test::expect![[r#""#]])
    .err(expect_test::expect![[r#"
            MaybeFnBody expected

            Caused by:
                0: = minirust
                       {
                           exists
                           {
                               bb0:
                               {
                                   statements { local(_return) = constant(false); }
                                   switch(load(local(_return))) -> [(0: bb1), (1: bb2)]
                                   otherwise: bb3;
                               } bb1: { statements {} return; } bb2: { statements {} return; }
                               bb3: { statements {} return; }
                           }
                       };
                   }]
                1: failed to parse [crate Foo
                   {
                       fn foo() -> bool = minirust
                       {
                           exists
                           {
                               bb0:
                               {
                                   statements { local(_return) = constant(false); }
                                   switch(load(local(_return))) -> [(0: bb1), (1: bb2)]
                                   otherwise: bb3;
                               } bb1: { statements {} return; } bb2: { statements {} return; }
                               bb3: { statements {} return; }
                           }
                       };
                   }]"#]])
}

/// Test the behaviour of having return place in StorageDead.
#[test]
#[ignore = "needs StorageDead in expr grammar"]
fn test_ret_place_storage_dead() {
    FormalityTest::new(crates![crate Foo {
        fn foo (v1: u32) -> u32 = minirust {
            exists {
                bb0: {
                    statements {
                        StorageDead(v1);
                    }
                    return;
                }
            }
        };
    }])
    .rustc_err(expect_test::expect![[r#""#]])
    .err(expect_test::expect![[r#"
            MaybeFnBody expected

            Caused by:
                0: = minirust
                       { exists { bb0: { statements { StorageDead(v1); } return; } } };
                   }]
                1: failed to parse [crate Foo
                   {
                       fn foo(v1: u32) -> u32 = minirust
                       { exists { bb0: { statements { StorageDead(v1); } return; } } };
                   }]"#]])
}

/// Test the behaviour of having function argument in StorageDead.
#[test]
#[ignore = "needs StorageDead in expr grammar"]
fn test_fn_arg_storage_dead() {
    FormalityTest::new(crates![crate Foo {
        fn foo (v1: u32) -> u32 = minirust {
            exists {
                bb0: {
                    statements {
                        StorageDead(_return);
                    }
                    return;
                }
            }
        };
    }])
    .rustc_err(expect_test::expect![[r#""#]])
    .err(expect_test::expect![[r#"
            MaybeFnBody expected

            Caused by:
                0: = minirust
                       { exists { bb0: { statements { StorageDead(_return); } return; } } };
                   }]
                1: failed to parse [crate Foo
                   {
                       fn foo(v1: u32) -> u32 = minirust
                       { exists { bb0: { statements { StorageDead(_return); } return; } } };
                   }]"#]])
}

/// Test the behaviour of using invalid field name for the struct field.
#[test]
fn test_invalid_struct_field() {
    FormalityTest::new(crates![crate Foo {
        struct Dummy {
            value: u32,
        }

        fn foo (v1: u32) -> u32 {
            let v2: Dummy = Dummy { value: 1_u32 };
            v2.nonexistent = 2_u32;
            return v1;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0609]: no field `nonexistent` on type `Dummy`
         --> lib.rs
          |
        7 |     v2.nonexistent = 2_u32;
          |        ^^^^^^^^^^^ unknown field
          |
          = note: available field is: `value`

        For more information about this error, try `rustc --explain E0609`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
            the rule "struct field" at (nll.rs) failed because
              condition evaluated to false: `field.name == *field_name`"#]])
}

/// Test the behaviour of using non-adt local for field projection.
#[test]
fn test_field_projection_root_non_adt() {
    FormalityTest::new(crates![crate Foo {
                struct Dummy {
                    value: u32,
                }

                fn foo (v1: u32) -> u32 {
                    let v2: Dummy = Dummy { value: 1_u32 };
                    v1.value = 2_u32;
                    return v1;
                }
            }])
        .rustc_err(expect_test::expect![[r#"
            error[E0610]: `u32` is a primitive type and therefore doesn't have fields
             --> lib.rs
              |
            7 |     v1.value = 2_u32;
              |        ^^^^^

            For more information about this error, try `rustc --explain E0610`.
            error: could not compile `Foo` (lib) due to 1 previous error
        "#]])
        .err(expect_test::expect![[r#"
                the rule "struct field" at (nll.rs) failed because
                  pattern `(RigidTy { name: RigidName::AdtId(adt_id), parameters }, state)` did not match value `(u32, flow_state([scope(none, None, {}, None, [(v1, u32)], [v1 : u32]), scope(none, None, {}, None, [(v2, Dummy)], [v2 : Dummy])], point_flow_state({}, {}, {}), {}, {}, {}))`"#]])
}

/// Test the behaviour of initialising the struct with wrong type.
#[test]
fn test_struct_wrong_type_in_initialisation() {
    FormalityTest::new(crates![crate Foo {
                struct Dummy {
                    value: u32,
                }

                fn foo (v1: u32) -> u32 {
                    let v2: Dummy = Dummy { value: false };
                    return v1;
                }
            }])
        .rustc_err(expect_test::expect![[r#"
            error[E0308]: mismatched types
             --> lib.rs
              |
            6 |     let mut v2: Dummy = Dummy { value: false };
              |                                        ^^^^^ expected `u32`, found `bool`

            For more information about this error, try `rustc --explain E0308`.
            error: could not compile `Foo` (lib) due to 1 previous error
        "#]])
        .err(expect_test::expect![[r#"
            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: bool, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

            crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Test the behaviour of having non-adt as the type for struct construction.
/// In the new expr syntax, using a scalar type name as a struct constructor
/// would be a parse error since AdtId and ScalarId are distinct.
/// We keep the intent of the test by using a made-up ADT name that doesn't exist.
#[test]
fn test_non_adt_ty_for_struct() {
    FormalityTest::new(crates![crate Foo {
        fn foo (v1: u32) -> u32 {
            let v2: u32 = Nonexistent { value: false };
            return v1;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0422]: cannot find struct, variant or union type `Nonexistent` in this scope
         --> lib.rs
          |
        2 |     let mut v2: u32 = Nonexistent { value: false };
          |                       ^^^^^^^^^^^ not found in this scope

        For more information about this error, try `rustc --explain E0422`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
            the rule "struct" at (nll.rs) failed because
              no ADT named `Nonexistent`"#]])
}

/// Test that duplicate fields in struct construction are rejected.
#[test]
fn duplicate_fields_are_rejected() {
    FormalityTest::new(crates![crate Foo {
        struct S { x: u32 }
        fn main() -> () {
            let s: S = S { x: 1_u32, x: 2_u32 };
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0062]: field `x` specified more than once
         --> lib.rs
          |
        6 |     let mut s: S = S { x: 1_u32, x: 2_u32 };
          |                        --------  ^ used more than once
          |                        |
          |                        first use of `x`

        For more information about this error, try `rustc --explain E0062`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
            the rule "struct" at (nll.rs) failed because
              condition evaluated to false: `field_exprs.len() == provided_names.len()`"#]])
}

/// Test that the `false` literal type-checks as `bool`.
///
/// ```rust,ignore
/// fn foo() -> bool {
///     let v1: bool = false;
///     return v1;
/// }
/// ```
#[test]
fn test_false_literal() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> bool {
            let v1: bool = false;
            return v1;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Basic pass test for lifetime.
///
/// The test is equivalent to:
/// ```rust,ignore
/// fn pick<'a>(v1: &'a u32) -> &'a u32 {
///     let v2 = v1;
///     v2
/// }
/// ```
#[test]
fn test_ref_identity() {
    FormalityTest::new(crates![crate Foo {
        fn foo<'a>(v1: &'a u32) -> &'a u32 {
            exists<'r0> {
                let v2: &'r0 u32 = v1;
                return v2;
            }
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test ref and deref
#[test]
fn test_ref_deref() {
    FormalityTest::new(crates![crate Foo {
        fn foo () -> u32 {
            exists<'a> {
                let v0: u32 = 0_u32;
                let v1: &'a u32 = &'a v0;
                let v2: u32 = *v1;
                return v2;
            }
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Test generic deref should be permitted when the pointee type is known Copy.
#[test]
fn test_ref_deref_generic_copy_bound() {
    FormalityTest::new(crates![crate Foo {
        fn foo<'a, T>(v1: &'a T) -> T
        where
            T: Copy,
            T: 'a,
        {
            exists<'r0> {
                let v2: T = *v1;
                return v2;
            }
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

// ---- Scoping tests ----

/// `break` targeting a valid loop label should pass.
///
/// ```rust
/// fn foo() -> u32 {
///     'a: loop {
///         break 'a;
///     }
///     return 0;
/// }
/// ```
#[test]
fn test_break_valid_loop_label() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> u32 {
            'a: loop {
                break 'a;
            }
            return 0_u32;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// `break` targeting a non-existent label should fail.
///
/// ```rust
/// fn foo() -> u32 {
///     loop {
///         break 'nonexistent; // error: no such label
///     }
/// }
/// ```
#[test]
fn test_break_nonexistent_label() {
    FormalityTest::new(crates![crate Foo {
                fn foo() -> u32 {
                    loop {
                        break 'nonexistent;
                    }
                    return 0_u32;
                }
            }])
        .rustc_err(expect_test::expect![[r#"
            error[E0426]: use of undeclared label `'nonexistent`
             --> lib.rs
              |
            3 |         break 'nonexistent;
              |               ^^^^^^^^^^^^ undeclared label `'nonexistent`

            For more information about this error, try `rustc --explain E0426`.
            error: could not compile `Foo` (lib) due to 1 previous error
        "#]])
        .err(expect_test::expect![[r#"
                crates/formality-rust/src/check/borrow_check/nll.rs:176:1: no applicable rules for borrow_check_statement { state: flow_state([scope(none, None, {}, None, [], []), scope(none, None, {}, None, [], []), scope(none, None, {}, Some({}), [], []), scope(none, None, {}, None, [], [])], point_flow_state({}, {}, {}), {}, {}, {}), statement: break 'nonexistent ;, places_live_on_exit: {}, assumptions: {}, env: TypeckEnv { env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(u32) } }

                crates/formality-rust/src/check/borrow_check/nll.rs:176:1: no applicable rules for borrow_check_statement { state: flow_state([scope(none, None, {}, None, [], []), scope(none, None, {}, None, [], []), scope(none, None, {}, Some({}), [], []), scope(none, None, {}, None, [], [])], point_flow_state({}, {}, {}), {}, {}, {}), statement: break 'nonexistent ;, places_live_on_exit: {}, assumptions: {}, env: TypeckEnv { env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(u32) } }"#]])
}

/// `continue` targeting a valid loop label should pass.
///
/// ```rust
/// fn foo() {
///     'a: loop {
///         continue 'a;
///     }
/// }
/// ```
#[test]
fn test_continue_valid_loop_label() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> u32 {
            'a: loop {
                continue 'a;
            }
            return 0_u32;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// `continue` targeting a block (not a loop) should fail.
///
/// ```rust,compile_fail
/// fn foo() -> u32 {
///     'a: {
///         continue 'a; // error: can only continue loops
///     }
///     0
/// }
/// ```
#[test]
fn test_continue_block_label() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> u32 {
            'a: {
                continue 'a;
            }
            return 0_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0696]: `continue` pointing to a labeled block
         --> lib.rs
          |
        2 | /     'a: {
        3 | |         continue 'a;
          | |         ^^^^^^^^^^^ labeled blocks cannot be `continue`'d
        4 | |     }
          | |_____- labeled block the `continue` points to

        For more information about this error, try `rustc --explain E0696`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
            the rule "continue" at (nll.rs) failed because
              pattern `Some(places_live_on_continue)` did not match value `None`"#]])
}

/// Test parenthesized place expression: `(*v).field`.
///
/// The parens around `*v1` are required so the deref applies before
/// the field projection (without them, `*v1.value` would try to
/// project first and then deref).
///
/// ```rust,ignore
/// fn foo(v1: &Pair) -> u32 {
///     let v2: u32 = (*v1).value;
///     v2
/// }
/// ```
#[test]
fn test_parens_place_expr() {
    FormalityTest::new(crates![crate Foo {
        struct Pair {
            value: u32,
        }

        fn foo<'a>(v1: &'a Pair) -> u32 {
            exists<'r0> {
                let v2: u32 = (*v1).value;
                return v2;
            }
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// `break` targeting a block label (not a loop) should pass.
/// In Rust, you can `break` out of a labeled block.
///
/// ```rust
/// fn foo() -> u32 {
///     'a: {
///         break 'a;
///     }
///     0
/// }
/// ```
#[test]
fn test_break_block_label() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> u32 {
            'a: {
                break 'a;
            }
            return 0_u32;
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// Adding integers of different types should fail.
#[test]
fn test_add_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: i32 = 1_i32 + 2_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        2 |     let mut x: i32 = 1_i32 + 2_u32;
          |                              ^^^^^ expected `i32`, found `u32`

        error[E0277]: cannot add `u32` to `i32`
           --> lib.rs
            |
          2 |     let mut x: i32 = 1_i32 + 2_u32;
            |                            ^ no implementation for `i32 + u32`
            |
            = help: the trait `Add<u32>` is not implemented for `i32`
        help: the following other types implement trait `Add<Rhs>`
           --> arith.rs
            |
         99 |         impl const Add for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^ `i32` implements `Add`
        ...
        114 | add_impl! { usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 f16 f32 f64 f128 }
            | ---------------------------------------------------------------------------------- in this macro invocation
            |
           ::: internal_macros.rs
            |
         22 |         impl const $imp<$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `Add<i32>`
        ...
         33 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `Add<&i32>`
        ...
         44 |         impl const $imp<&$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `Add`
            = note: this error originates in the macro `add_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

#[test]
fn test_sub_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: i32 = 10_i32 - 3_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        2 |     let mut x: i32 = 10_i32 - 3_u32;
          |                               ^^^^^ expected `i32`, found `u32`

        error[E0277]: cannot subtract `u32` from `i32`
           --> lib.rs
            |
          2 |     let mut x: i32 = 10_i32 - 3_u32;
            |                             ^ no implementation for `i32 - u32`
            |
            = help: the trait `Sub<u32>` is not implemented for `i32`
        help: the following other types implement trait `Sub<Rhs>`
           --> arith.rs
            |
        212 |         impl const Sub for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^ `i32` implements `Sub`
        ...
        227 | sub_impl! { usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 f16 f32 f64 f128 }
            | ---------------------------------------------------------------------------------- in this macro invocation
            |
           ::: internal_macros.rs
            |
         22 |         impl const $imp<$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `Sub<i32>`
        ...
         33 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `Sub<&i32>`
        ...
         44 |         impl const $imp<&$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `Sub`
            = note: this error originates in the macro `sub_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Multiplying integers of different types should fail.
#[test]
fn test_mul_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: i32 = 3_i32 * 4_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        2 |     let mut x: i32 = 3_i32 * 4_u32;
          |                              ^^^^^ expected `i32`, found `u32`

        error[E0277]: cannot multiply `i32` by `u32`
           --> lib.rs
            |
          2 |     let mut x: i32 = 3_i32 * 4_u32;
            |                            ^ no implementation for `i32 * u32`
            |
            = help: the trait `Mul<u32>` is not implemented for `i32`
        help: the following other types implement trait `Mul<Rhs>`
           --> arith.rs
            |
        346 |         impl const Mul for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^ `i32` implements `Mul`
        ...
        361 | mul_impl! { usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 f16 f32 f64 f128 }
            | ---------------------------------------------------------------------------------- in this macro invocation
            |
           ::: internal_macros.rs
            |
         22 |         impl const $imp<$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `Mul<i32>`
        ...
         33 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `Mul<&i32>`
        ...
         44 |         impl const $imp<&$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `Mul`
            = note: this error originates in the macro `mul_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Multiplication requires integers, even when both operands have the same type.
#[test]
fn test_mul_boolean_operands() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: bool = true * false;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0369]: cannot multiply `bool` by `bool`
         --> lib.rs
          |
        2 |     let mut x: bool = true * false;
          |                       ---- ^ ----- bool
          |                       |
          |                       bool

        For more information about this error, try `rustc --explain E0369`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        the rule "binop" at (nll.rs) failed because
          condition evaluated to false: `scalar.is_int()`
            scalar = bool"#]])
}

/// Taking the remainder of integers of different types should fail.
#[test]
fn test_rem_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: i32 = 7_i32 % 3_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        2 |     let mut x: i32 = 7_i32 % 3_u32;
          |                              ^^^^^ expected `i32`, found `u32`

        error[E0277]: cannot calculate the remainder of `i32` divided by `u32`
           --> lib.rs
            |
          2 |     let mut x: i32 = 7_i32 % 3_u32;
            |                            ^ no implementation for `i32 % u32`
            |
            = help: the trait `Rem<u32>` is not implemented for `i32`
        help: the following other types implement trait `Rem<Rhs>`
           --> arith.rs
            |
        599 |           impl const Rem for $t {
            |           ^^^^^^^^^^^^^^^^^^^^^ `i32` implements `Rem`
        ...
        613 | / rem_impl_integer! {
        614 | |     (usize u8 u16 u32 u64 u128) => "This operation will panic if `other == 0`.",
        615 | |     (isize i8 i16 i32 i64 i128) => "This operation will panic if `other == 0` or if `self / other` results in overflow."
        616 | | }
            | |_- in this macro invocation
            |
           ::: internal_macros.rs
            |
         22 |           impl const $imp<$u> for &$t {
            |           ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `Rem<i32>`
        ...
         33 |           impl const $imp<&$u> for $t {
            |           ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `Rem<&i32>`
        ...
         44 |           impl const $imp<&$u> for &$t {
            |           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `Rem`
            = note: this error originates in the macro `rem_impl_integer` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Remainder requires integers, even when both operands have the same type.
#[test]
fn test_rem_boolean_operands() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: bool = true % false;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0369]: cannot calculate the remainder of `bool` divided by `bool`
         --> lib.rs
          |
        2 |     let mut x: bool = true % false;
          |                       ---- ^ ----- bool
          |                       |
          |                       bool

        For more information about this error, try `rustc --explain E0369`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        the rule "binop" at (nll.rs) failed because
          condition evaluated to false: `scalar.is_int()`
            scalar = bool"#]])
}

/// XOR-ing integers of different types should fail.
#[test]
fn test_bitxor_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: i32 = 3_i32 ^ 4_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        2 |     let mut x: i32 = 3_i32 ^ 4_u32;
          |                              ^^^^^ expected `i32`, found `u32`

        error[E0277]: no implementation for `i32 ^ u32`
           --> lib.rs
            |
          2 |     let mut x: i32 = 3_i32 ^ 4_u32;
            |                            ^ no implementation for `i32 ^ u32`
            |
            = help: the trait `BitXor<u32>` is not implemented for `i32`
        help: the following other types implement trait `BitXor<Rhs>`
           --> bit.rs
            |
        382 |         impl const BitXor for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `BitXor`
        ...
        395 | bitxor_impl! { bool usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 }
            | ------------------------------------------------------------------------- in this macro invocation
            |
           ::: internal_macros.rs
            |
         22 |         impl const $imp<$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `BitXor<i32>`
        ...
         33 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `BitXor<&i32>`
        ...
         44 |         impl const $imp<&$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `BitXor`
            = note: this error originates in the macro `bitxor_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Compound XOR requires matching integer types too.
#[test]
fn test_bitxor_assignment_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn main() -> () {
            let x: u32 = 12_u32;
            x ^= 3_i32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        3 |     x ^= 3_i32;
          |          ^^^^^ expected `u32`, found `i32`

        error[E0277]: no implementation for `u32 ^= i32`
           --> lib.rs
            |
          3 |     x ^= 3_i32;
            |       ^^ no implementation for `u32 ^= i32`
            |
            = help: the trait `BitXorAssign<i32>` is not implemented for `u32`
        help: `u32` implements trait `BitXorAssign<Rhs>`
           --> bit.rs
            |
        896 |         impl const BitXorAssign for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `BitXorAssign`
        ...
        907 | bitxor_assign_impl! { bool usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 }
            | -------------------------------------------------------------------------------- in this macro invocation
            |
           ::: internal_macros.rs
            |
         61 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `BitXorAssign<&u32>`
            = note: this error originates in the macro `bitxor_assign_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]]);
}

/// Formality only models `^` on integers so far, but Rust also implements it for `bool`.
#[test]
fn test_bitxor_boolean_operands() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: bool = true ^ false;
        }
    }])
    .rustc_ok() // rustc implements `BitXor` for `bool`
    .err(expect_test::expect![[r#"
        the rule "binop" at (nll.rs) failed because
          condition evaluated to false: `scalar.is_int()`
            scalar = bool"#]])
}

/// OR-ing integers of different types should fail.
#[test]
fn test_bitor_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: i32 = 3_i32 | 4_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        2 |     let mut x: i32 = 3_i32 | 4_u32;
          |                              ^^^^^ expected `i32`, found `u32`

        error[E0277]: no implementation for `i32 | u32`
           --> lib.rs
            |
          2 |     let mut x: i32 = 3_i32 | 4_u32;
            |                            ^ no implementation for `i32 | u32`
            |
            = help: the trait `BitOr<u32>` is not implemented for `i32`
        help: the following other types implement trait `BitOr<Rhs>`
           --> bit.rs
            |
        278 |         impl const BitOr for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `BitOr`
        ...
        291 | bitor_impl! { bool usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 }
            | ------------------------------------------------------------------------ in this macro invocation
            |
           ::: internal_macros.rs
            |
         22 |         impl const $imp<$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `BitOr<i32>`
        ...
         33 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `BitOr<&i32>`
        ...
         44 |         impl const $imp<&$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `BitOr`
            = note: this error originates in the macro `bitor_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Compound OR requires matching integer types too.
#[test]
fn test_bitor_assignment_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn main() -> () {
            let x: u32 = 12_u32;
            x |= 3_i32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        3 |     x |= 3_i32;
          |          ^^^^^ expected `u32`, found `i32`

        error[E0277]: no implementation for `u32 |= i32`
           --> lib.rs
            |
          3 |     x |= 3_i32;
            |       ^^ no implementation for `u32 |= i32`
            |
            = help: the trait `BitOrAssign<i32>` is not implemented for `u32`
        help: `u32` implements trait `BitOrAssign<Rhs>`
           --> bit.rs
            |
        821 |         impl const BitOrAssign for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `BitOrAssign`
        ...
        832 | bitor_assign_impl! { bool usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 }
            | ------------------------------------------------------------------------------- in this macro invocation
            |
           ::: internal_macros.rs
            |
         61 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `BitOrAssign<&u32>`
            = note: this error originates in the macro `bitor_assign_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]]);
}

/// Formality only models `|` on integers so far, but Rust also implements it for `bool`.
#[test]
fn test_bitor_boolean_operands() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: bool = true | false;
        }
    }])
    .rustc_ok() // rustc implements `BitOr` for `bool`
    .err(expect_test::expect![[r#"
        the rule "binop" at (nll.rs) failed because
          condition evaluated to false: `scalar.is_int()`
            scalar = bool"#]])
}

/// AND-ing integers of different types should fail.
#[test]
fn test_bitand_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: i32 = 3_i32 & 4_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        2 |     let mut x: i32 = 3_i32 & 4_u32;
          |                              ^^^^^ expected `i32`, found `u32`

        error[E0277]: no implementation for `i32 & u32`
           --> lib.rs
            |
          2 |     let mut x: i32 = 3_i32 & 4_u32;
            |                            ^ no implementation for `i32 & u32`
            |
            = help: the trait `BitAnd<u32>` is not implemented for `i32`
        help: the following other types implement trait `BitAnd<Rhs>`
           --> bit.rs
            |
        174 |         impl const BitAnd for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `BitAnd`
        ...
        187 | bitand_impl! { bool usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 }
            | ------------------------------------------------------------------------- in this macro invocation
            |
           ::: internal_macros.rs
            |
         22 |         impl const $imp<$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `BitAnd<i32>`
        ...
         33 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `i32` implements `BitAnd<&i32>`
        ...
         44 |         impl const $imp<&$u> for &$t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `&i32` implements `BitAnd`
            = note: this error originates in the macro `bitand_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Compound AND requires matching integer types too.
#[test]
fn test_bitand_assignment_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn main() -> () {
            let x: u32 = 12_u32;
            x &= 3_i32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        3 |     x &= 3_i32;
          |          ^^^^^ expected `u32`, found `i32`

        error[E0277]: no implementation for `u32 &= i32`
           --> lib.rs
            |
          3 |     x &= 3_i32;
            |       ^^ no implementation for `u32 &= i32`
            |
            = help: the trait `BitAndAssign<i32>` is not implemented for `u32`
        help: `u32` implements trait `BitAndAssign<Rhs>`
           --> bit.rs
            |
        746 |         impl const BitAndAssign for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^ `BitAndAssign`
        ...
        757 | bitand_assign_impl! { bool usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 }
            | -------------------------------------------------------------------------------- in this macro invocation
            |
           ::: internal_macros.rs
            |
         61 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `BitAndAssign<&u32>`
            = note: this error originates in the macro `bitand_assign_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Formality only models `&` on integers so far, but Rust also implements it for `bool`.
#[test]
fn test_bitand_boolean_operands() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: bool = true & false;
        }
    }])
    .rustc_ok() // rustc implements `BitAnd` for `bool`
    .err(expect_test::expect![[r#"
        the rule "binop" at (nll.rs) failed because
          condition evaluated to false: `scalar.is_int()`
            scalar = bool"#]])
}

/// A generic function named without being called still
/// needs its where-clauses to hold. `S` does not implement `Marker`.
#[test]
fn test_generic_fn_value_with_unsatisfied_where_clause() {
    FormalityTest::new(crates![crate test {
        trait Marker {}
        struct S {}
        fn require_marker<T>() -> () where T: Marker { trusted }
        fn main() -> () { require_marker::<S>; }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0277]: the trait bound `S: Marker` is not satisfied
          --> lib.rs
           |
        13 |     require_marker::<S>;
           |                      ^ unsatisfied trait bound
           |
        help: the trait `Marker` is not implemented for `S`
          --> lib.rs
           |
         3 | pub struct S {}
           | ^^^^^^^^^^^^
        help: this trait has no implementations, consider adding one
          --> lib.rs
           |
         1 | pub trait Marker {}
           | ^^^^^^^^^^^^^^^^
        note: required by a bound in `require_marker`
          --> lib.rs
           |
         5 | pub fn require_marker<T00>() -> ()
           |        -------------- required by a bound in this function
         6 | where
         7 |     T00: Marker,
           |          ^^^^^^ required by this bound in `require_marker`

        For more information about this error, try `rustc --explain E0277`.
        error: could not compile `test` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        the rule "trait implied bound" at (prove_predicate.rs) failed because
          expression evaluated to an empty collection: `decls.trait_invariants()`"#]]);
}

/// Calling the same function is still rejected. The where-clauses are now
/// checked both for the function name and by the call.
#[test]
fn test_generic_fn_call_with_unsatisfied_where_clause() {
    FormalityTest::new(crates![crate test {
        trait Marker {}
        struct S {}
        fn require_marker<T>() -> () where T: Marker { trusted }
        fn main() -> () { require_marker::<S>(); }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0277]: the trait bound `S: Marker` is not satisfied
          --> lib.rs
           |
        13 |     require_marker::<S>();
           |                      ^ unsatisfied trait bound
           |
        help: the trait `Marker` is not implemented for `S`
          --> lib.rs
           |
         3 | pub struct S {}
           | ^^^^^^^^^^^^
        help: this trait has no implementations, consider adding one
          --> lib.rs
           |
         1 | pub trait Marker {}
           | ^^^^^^^^^^^^^^^^
        note: required by a bound in `require_marker`
          --> lib.rs
           |
         5 | pub fn require_marker<T00>() -> ()
           |        -------------- required by a bound in this function
         6 | where
         7 |     T00: Marker,
           |          ^^^^^^ required by this bound in `require_marker`

        For more information about this error, try `rustc --explain E0277`.
        error: could not compile `test` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        the rule "trait implied bound" at (prove_predicate.rs) failed because
          expression evaluated to an empty collection: `decls.trait_invariants()`"#]]);
}

/// Naming the function with a type that implements `Marker` is accepted.
#[test]
fn test_generic_fn_value_with_satisfied_where_clause() {
    FormalityTest::new(crates![crate test {
        trait Marker {}
        impl Marker for u32 {}
        fn require_marker<T>() -> () where T: Marker {}
        fn main() -> () { require_marker::<u32>; }
    }])
    .rustc_ok()
    .ok();
}

#[test]
fn test_fn_value_with_forwarded_trait_bound() {
    FormalityTest::new(crates![crate Foo {
        trait Marker {}
        impl Marker for u32 {}
        fn require<T>() -> () where T: Marker {}
        fn outer<T>() -> () where T: Marker { require::<T>; }
        fn main() -> () { outer::<u32>(); }
    }])
    .rustc_ok()
    .ok();
}

#[test]
fn test_bare_fn_value_with_satisfied_where_clause() {
    FormalityTest::new(crates![crate Foo {
        trait Marker {}
        impl Marker for u32 {}
        fn require() -> () where u32: Marker {}
        fn main() -> () { require; }
    }])
    .rustc_ok()
    .ok();
}

#[test]
fn test_fn_value_with_forwarded_lifetime_bound() {
    FormalityTest::new(crates![crate Foo {
        fn require<'a, 'b>() -> () where 'a: 'b {}
        fn outer<'a, 'b>() -> () where 'a: 'b { require::<'a, 'b>; }
        fn main() -> () { outer::<'static, 'static>(); }
    }])
    .rustc_ok()
    .ok();
}

#[test]
fn test_fn_value_with_unsatisfied_lifetime_bound() {
    FormalityTest::new(crates![crate Foo {
        fn require<'a, 'b>() -> () where 'a: 'b {}
        fn outer<'a, 'b>() -> () { require::<'a, 'b>; }
        fn main() -> () {}
    }])
    .rustc_err(expect_test::expect![[r#"
        error: lifetime may not live long enough
         --> lib.rs
          |
        7 | pub fn outer<'a00, 'a01>() -> () {
          |              ----  ---- lifetime `'a01` defined here
          |              |
          |              lifetime `'a00` defined here
        8 |     require::<'a00, 'a01>;
          |     ^^^^^^^^^^^^^^^^^^^^^ requires that `'a00` must outlive `'a01`
          |
          = help: consider adding the following bound: `'a00: 'a01`

        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect!["crates/formality-rust/src/prove/prove_outlives.rs:8:1: no applicable rules for prove_outlives { a: !lt_0, b: !lt_1, assumptions: {}, env: Env { variables: [!lt_0, !lt_1], bias: Soundness, pending: [], allow_pending_outlives: false } }"]);
}

/// Compound assignment of an integer of a different type should fail.
#[test]
fn test_compound_add_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: u32 = 1_u32;
            x += 2_u8;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        3 |     x += 2_u8;
          |          ^^^^ expected `u32`, found `u8`

        error[E0277]: cannot add-assign `u8` to `u32`
           --> lib.rs
            |
          3 |     x += 2_u8;
            |       ^^ no implementation for `u32 += u8`
            |
            = help: the trait `AddAssign<u8>` is not implemented for `u32`
        help: `u32` implements trait `AddAssign<Rhs>`
           --> arith.rs
            |
        788 |         impl const AddAssign for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `AddAssign`
        ...
        801 | add_assign_impl! { usize u8 u16 u32 u64 u128 isize i8 i16 i32 i64 i128 f16 f32 f64 f128 }
            | ----------------------------------------------------------------------------------------- in this macro invocation
            |
           ::: internal_macros.rs
            |
         61 |         impl const $imp<&$u> for $t {
            |         ^^^^^^^^^^^^^^^^^^^^^^^^^^^ `AddAssign<&u32>`
            = note: this error originates in the macro `add_assign_impl` (in Nightly builds, run with -Z macro-backtrace for more info)

        Some errors have detailed explanations: E0277, E0308.
        For more information about an error, try `rustc --explain E0277`.
        error: could not compile `Foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u8, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// `+=` on `bool` should fail.
#[test]
fn test_compound_add_bool() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: bool = true;
            x += false;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0368]: binary assignment operation `+=` cannot be applied to type `bool`
         --> lib.rs
          |
        3 |     x += false;
          |     -^^^^^^^^^
          |     |
          |     cannot use `+=` on type `bool`

        For more information about this error, try `rustc --explain E0368`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        the rule "assign-op" at (nll.rs) failed because
          condition evaluated to false: `scalar.is_int()`
            scalar = bool"#]])
}

// A proof of a `for<'a>` bound may defer a region constraint on the
// placeholder `'a`. Leaving the binder, the constraint must hold for every
// `'a` (see `BinderScope::pop`).

/// `'a: 'static` does not hold for every `'a`.
#[test]
fn for_all_placeholder_outlives_static() {
    FormalityTest::new(crates![crate foo {
        fn needs_all() -> () where for<'a> 'a: 'static { }
        fn main() -> () {
            needs_all();
        }
    }])
    .err(expect_test::expect![[r#"
        failed at (proven_set.rs) because
          `!lt_1 : ' static` cannot be restated without `!lt_1`

        the rule "local" at (nll.rs) failed because
          unknown local variable `needs_all`"#]])
}

/// The impl needs `'r: 'a`, which holds for every `'a` iff `'r: 'static`:
/// the loan of `v0` never ends.
#[test]
fn for_all_local_outlives_placeholder() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl<'a, 'b> Tr<'a> for &'b u32 where 'b: 'a {}
        fn needs_all<T>(t: T) -> () where for<'a> T: Tr<'a> { }
        fn main() -> () {
            let v0: u32 = 0_u32;
            exists<'r> {
                let v1: &'r u32 = &'r v0;
                needs_all::<&'r u32>(v1);
                v0 = 1_u32;
            }
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0597]: `v0` does not live long enough
          --> lib.rs
           |
        12 |     let mut v0: u32 = 0_u32;
           |         ------ binding `v0` declared here
        13 |     {
        14 |         let mut v1: &'_ u32 = &v0;
           |                               ^^^ borrowed value does not live long enough
        15 |         needs_all::<&'_ u32>(v1);
           |         ------------------------ argument requires that `v0` is borrowed for `'static`
        ...
        18 | }
           | - `v0` dropped here while still borrowed
           |
        note: due to a current limitation of the type system, this implies a `'static` lifetime
          --> lib.rs
           |
         7 |     for<'a10> T00: Tr<'a10>,
           |     ^^^^^^^^^^^^^^^^^^^^^^^

        error[E0506]: cannot assign to `v0` because it is borrowed
          --> lib.rs
           |
        14 |         let mut v1: &'_ u32 = &v0;
           |                               --- `v0` is borrowed here
        15 |         needs_all::<&'_ u32>(v1);
           |         ------------------------ argument requires that `v0` is borrowed for `'static`
        16 |         v0 = 1_u32;
           |         ^^^^^^^^^^ `v0` is assigned to here but it was already borrowed
           |
        note: due to a current limitation of the type system, this implies a `'static` lifetime
          --> lib.rs
           |
         7 |     for<'a10> T00: Tr<'a10>,
           |     ^^^^^^^^^^^^^^^^^^^^^^^

        Some errors have detailed explanations: E0506, E0597.
        For more information about an error, try `rustc --explain E0506`.
        error: could not compile `foo` (lib) due to 2 previous errors
    "#]])
    .err(expect_test::expect![[r#"
        the rule "borrow of disjoint places" at (nll.rs) failed because
          condition evaluated to false: `place_disjoint_from_place(&loan.place, &access.place)`
            &loan.place = v0 : u32
            &access.place = v0 : u32

        the rule "loan_not_required_by_universal_regions" at (nll.rs) failed because
          condition evaluated to false: `outlived_by_loan.iter().all(|p| match p
          {
              Parameter::Ty(_) => false, Parameter::Lt(lt) => match lt.as_ref()
              {
                  Lt::Static => false, Lt::Variable(Variable::UniversalVar(_)) => false,
                  Lt::Variable(Variable::ExistentialVar(_)) => true,
                  Lt::Variable(Variable::BoundVar(_)) =>
                  panic!("cannot outlive a bound var"), Lt::Erased => true,
              }, Parameter::Const(_) => panic!("cannot outlive a constant"),
          })`

        the rule "write-indirect" at (nll.rs) failed because
          pattern `TypedPlaceExpressionData::Deref(place_loaned_ref)` did not match value `v0`

        the rule "borrow of disjoint places" at (nll.rs) failed because
          condition evaluated to false: `place_disjoint_from_place(&loan.place, &access.place)`
            &loan.place = v0 : u32
            &access.place = v0 : u32

        the rule "loan_not_required_by_universal_regions" at (nll.rs) failed because
          condition evaluated to false: `outlived_by_loan.iter().all(|p| match p
          {
              Parameter::Ty(_) => false, Parameter::Lt(lt) => match lt.as_ref()
              {
                  Lt::Static => false, Lt::Variable(Variable::UniversalVar(_)) => false,
                  Lt::Variable(Variable::ExistentialVar(_)) => true,
                  Lt::Variable(Variable::BoundVar(_)) =>
                  panic!("cannot outlive a bound var"), Lt::Erased => true,
              }, Parameter::Const(_) => panic!("cannot outlive a constant"),
          })`

        the rule "write-indirect" at (nll.rs) failed because
          pattern `TypedPlaceExpressionData::Deref(place_loaned_ref)` did not match value `v0`"#]])
}

/// ...whereas with no constraint on the placeholder, it ends after the call.
#[test]
fn for_all_no_constraint_on_placeholder() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl<'a, 'b> Tr<'a> for &'b u32 {}
        fn needs_all<T>(t: T) -> () where for<'a> T: Tr<'a> { }
        fn main() -> () {
            let v0: u32 = 0_u32;
            exists<'r> {
                let v1: &'r u32 = &'r v0;
                needs_all::<&'r u32>(v1);
                v0 = 1_u32;
            }
        }
    }])
    .rustc_ok()
    .ok()
}

/// `'x: 'a` for every `'a` iff `'x: 'static`, which the caller assumes.
#[test]
fn for_all_universal_outlives_placeholder_given_static() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl<'a, 'b> Tr<'a> for &'b u32 where 'b: 'a {}
        fn needs_all<T>(t: T) -> () where for<'a> T: Tr<'a> { }
        fn caller<'x>(v: &'x u32) -> () where 'x: 'static {
            needs_all::<&'x u32>(v);
        }
    }])
    .skip_execute()
    .rustc_ok()
    .ok()
}

/// ...and without that assumption does not hold.
#[test]
fn for_all_universal_outlives_placeholder() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl<'a, 'b> Tr<'a> for &'b u32 where 'b: 'a {}
        fn needs_all<T>(t: T) -> () where for<'a> T: Tr<'a> { }
        fn caller<'x>(v: &'x u32) -> () {
            needs_all::<&'x u32>(v);
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error: lifetime may not live long enough
          --> lib.rs
           |
        11 | pub fn caller<'a00>(mut v: &'a00 u32) -> () {
           |               ---- lifetime `'a00` defined here
        12 |     needs_all::<&'a00 u32>(v);
           |     ^^^^^^^^^^^^^^^^^^^^^^ requires that `'a00` must outlive `'static`
           |
        note: due to a current limitation of the type system, this implies a `'static` lifetime
          --> lib.rs
           |
         7 |     for<'a10> T00: Tr<'a10>,
           |     ^^^^^^^^^^^^^^^^^^^^^^^

        error: could not compile `foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect!["crates/formality-rust/src/check/borrow_check/outlives.rs:56:1: no applicable rules for can_outlive { param_a: !lt_1, param_b: ' static, assumptions: {}, env: TypeckEnv { env: Env { variables: [!lt_1], bias: Soundness, pending: [], allow_pending_outlives: false }, output_ty: Some(()) }, outlives: {pending_outlives(!lt_1, ' static)} }"])
}

/// The impl needs `'a: 'r`, which fails for an `'a` shorter than `'r`.
#[test]
fn for_all_placeholder_outlives_local() {
    FormalityTest::new(crates![crate foo {
        trait Tr<'a> {}
        impl<'a, 'b> Tr<'a> for &'b u32 where 'a: 'b {}
        fn needs_all<T>(t: T) -> () where for<'a> T: Tr<'a> { }
        fn main() -> () {
            let v0: u32 = 0_u32;
            exists<'r> {
                let v1: &'r u32 = &'r v0;
                needs_all::<&'r u32>(v1);
            }
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error: implementation of `Tr` is not general enough
          --> lib.rs
           |
        15 |         needs_all::<&'_ u32>(v1);
           |         ^^^^^^^^^^^^^^^^^^^^^^^^ implementation of `Tr` is not general enough
           |
           = note: `&u32` must implement `Tr<'0>`, for any lifetime `'0`...
           = note: ...but `&u32` actually implements `Tr<'1>`, for some specific lifetime `'1`

        error: could not compile `foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        failed at (proven_set.rs) because
          `!lt_1 : ?lt_0` cannot be restated without `!lt_1`"#]])
}

#[test]
fn test_div_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: i32 = 12_i32 / 3_u32;
        }
    }])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

#[test]
fn test_div_boolean_operands() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: bool = true / false;
        }
    }])
    .err(expect_test::expect![[r#"
        the rule "binop" at (nll.rs) failed because
          condition evaluated to false: `scalar.is_int()`
            scalar = bool"#]])
}

#[test]
fn test_comparison_lt_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () { let x: bool = 1_i32 < 2_u32; }
    }])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]]);
}

#[test]
fn test_comparison_gt_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () { let x: bool = 2_i32 > 1_i64; }
    }])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i64, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]]);
}

#[test]
fn test_comparison_result_is_not_an_integer() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () { let x: i32 = 1_i32 < 2_i32; }
    }])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: bool, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]]);
}

#[test]
fn test_comparison_boolean_and_integer() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () { let x: bool = false < 1_i32; }
    }])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: bool, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]]);
}

#[test]
fn test_comparison_integer_and_boolean() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () { let x: bool = 1_i32 > true; }
    }])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: bool, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]]);
}

#[test]
fn test_comparisons_through_references() {
    FormalityTest::new(crates![crate Foo {
        fn main() -> () {
            let x: i32 = 4_i32;
            exists<'a> {
                let r: &'a i32 = &'a x;
                let less: bool = *r < 5_i32;
                let greater: bool = *r > 3_i32;
                println!(less);
                println!(greater);
            }
        }
    }])
    .rustc_ok()
    .expect_output("true\ntrue\n")
    .borrowck_ok();
}

#[test]
fn test_comparison_last_use_of_mut_ref_on_left() {
    FormalityTest::new(crates![crate Foo {
        fn main() -> () {
            let x: u32 = 4_u32;
            exists<'a> {
                let r: &'a mut u32 = &'a mut x;
                println!(*r < x);
            }
        }
    }])
    .rustc_ok()
    .expect_output("false\n")
    .borrowck_ok();
}

#[test]
fn test_comparison_last_use_of_mut_ref_on_right() {
    FormalityTest::new(crates![crate Foo {
        fn main() -> () {
            let x: u32 = 4_u32;
            exists<'a> {
                let r: &'a mut u32 = &'a mut x;
                println!(x < *r);
            }
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0503]: cannot use `x` because it was mutably borrowed
         --> lib.rs
          |
        4 |         let mut r: &'_ mut u32 = &mut x;
          |                                  ------ `x` is borrowed here
        5 |         x < *r;
          |         ^   -- borrow later used here
          |         |
          |         use of borrowed `x`

        For more information about this error, try `rustc --explain E0503`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .borrowck_err(
        BorrowCheckFailure::All,
        expect_test::expect![[r#"
        the rule "borrow of disjoint places" at (nll.rs) failed because
          condition evaluated to false: `place_disjoint_from_place(&loan.place, &access.place)`
            &loan.place = x : u32
            &access.place = x : u32

        the rule "loan_cannot_outlive" at (nll.rs) failed because
          condition evaluated to false: `!outlived_by_loan.contains(&lifetime.upcast())`
            outlived_by_loan = {?lt_1}
            &lifetime.upcast() = ?lt_1

        the rule "borrow of disjoint places" at (nll.rs) failed because
          condition evaluated to false: `place_disjoint_from_place(&loan.place, &access.place)`
            &loan.place = x : u32
            &access.place = x : u32

        the rule "loan_cannot_outlive" at (nll.rs) failed because
          condition evaluated to false: `!outlived_by_loan.contains(&lifetime.upcast())`
            outlived_by_loan = {?lt_1}
            &lifetime.upcast() = ?lt_1"#]],
    );
}

/// Comparing integers of different types should fail.
#[test]
fn test_eq_mismatched_int_types() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: bool = 1_i32 == 2_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        2 |     let mut x: bool = 1_i32 == 2_u32;
          |                       -----    ^^^^^ expected `i32`, found `u32`
          |                       |
          |                       expected because this is `i32`
          |
        help: change the type of the numeric literal from `u32` to `i32`
          |
        2 -     let mut x: bool = 1_i32 == 2_u32;
        2 +     let mut x: bool = 1_i32 == 2_i32;
          |

        For more information about this error, try `rustc --explain E0308`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: i32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// `==` evaluates to `bool`, not to the type of its operands.
#[test]
fn test_eq_result_is_bool() {
    FormalityTest::new(crates![crate Foo {
        fn foo() -> () {
            let x: u32 = 1_u32 == 1_u32;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0308]: mismatched types
         --> lib.rs
          |
        2 |     let mut x: u32 = 1_u32 == 1_u32;
          |                ---   ^^^^^^^^^^^^^^ expected `u32`, found `bool`
          |                |
          |                expected due to this

        For more information about this error, try `rustc --explain E0308`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: bool, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }

        crates/formality-rust/src/prove/prove_normalize.rs:22:1: no applicable rules for prove_normalize { p: u32, assumptions: {}, env: Env { variables: [], bias: Soundness, pending: [], allow_pending_outlives: true } }"#]])
}

/// Only scalars can be compared. In Rust, `S` would need a `PartialEq` impl.
#[test]
fn test_eq_struct_operands() {
    FormalityTest::new(crates![crate Foo {
        struct S {}
        fn foo() -> () {
            let a: S = S {};
            let b: S = S {};
            let x: bool = a == b;
        }
    }])
    .rustc_err(expect_test::expect![[r#"
        error[E0369]: binary operation `==` cannot be applied to type `S`
         --> lib.rs
          |
        6 |     let mut x: bool = a == b;
          |                       - ^^ - S
          |                       |
          |                       S
          |
        note: an implementation of `PartialEq` might be missing for `S`
         --> lib.rs
          |
        1 | pub struct S {}
          | ^^^^^^^^^^^^ must implement `PartialEq`
        help: consider annotating `S` with `#[derive(PartialEq)]`
          |
        1 + #[derive(PartialEq)]
        2 | pub struct S {}
          |

        For more information about this error, try `rustc --explain E0369`.
        error: could not compile `Foo` (lib) due to 1 previous error
    "#]])
    .err(expect_test::expect![[r#"
        the rule "comparison" at (nll.rs) failed because
          pattern `(RigidTy { name: RigidName::ScalarId(_), parameters: _ }, state)` did not match value `(S, flow_state([scope(none, None, {}, None, [], []), scope(none, None, {}, None, [(a, S), (b, S)], [a : S, b : S])], point_flow_state({}, {}, {a}), {}, {}, {}))`"#]])
}
