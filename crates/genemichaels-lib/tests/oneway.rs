use {
    genemichaels_lib::{
        DeclarationNormalizationCategory,
        DeclarationNormalizationMode,
        ExternalFormatterConfig,
        FormatConfig,
        ImportNormalizationMode,
        format_str,
    },
    std::collections::BTreeMap,
};

fn ow(before: &str, want_after: &str) {
    owc(before, want_after, &FormatConfig {
        max_width: 120,
        ..Default::default()
    });
}

#[test]
fn ow_block_comment_chain_before_code1() {
    ow(r#"fn f() {/* a
*/ /*b*/  }
"#, r#"fn f() {
    // a b
}
"#);
}

#[test]
fn ow_block_comment_line_end_after_semi1() {
    ow(r#"fn foo() {
    ;/* a */
}
"#, r#"fn foo() {
    // a
    ;
}
"#);
}

#[test]
fn ow_block_comment_line_end_multiline1() {
    ow(r#"fn foo() {/* a
*/}
"#, r#"fn foo() {
    // a
}
"#);
}

#[test]
fn ow_block_comment_line_end_then_line_comment1() {
    ow(r#"fn foo() {
    x; /* a */ // b
    y;
}
"#, r#"fn foo() {
    // a b
    x;
    y;
}
"#);
}

#[test]
fn ow_combine_after_sort1() {
    owc_stable(r#"pub use a::*;
mod b { }
pub use c::*;
"#, r#"mod b { }

pub use {
    a::*,
    c::*,
};
"#, &FormatConfig {
        import_normalization: ImportNormalizationMode::Combine,
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_combine_empty_use_keeps_comment1() {
    owc_stable(r#"// a
use {};
use x::{};
"#, r#"// a
use {};
use x::{};
"#, &FormatConfig {
        import_normalization: ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_combine_pub_use_comment1() {
    owc_stable(r#"pub use a as b;
/// x
pub use c as d;
"#, r#"pub use a as b;

/// x
pub use c as d;
"#, &FormatConfig {
        import_normalization: ImportNormalizationMode::Combine,
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_combine_self_rename1() {
    owc_stable(r#"use std::error::{self as foo};
use std::io::Error;
"#, r#"use std::{
    error::{
        self as foo,
    },
    io::Error,
};
"#, &FormatConfig {
        import_normalization: ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_comment_empty_line_no_trailing_space1() {
    ow("//\n// See x.\n//\n// y\nfn main() {}\n", "// See x.\n//\n// y\nfn main() { }\n");
}

#[test]
fn ow_declaration_normalization_auto() {
    owc(r#"fn my_func() { }

struct MyStruct { }

use std::fmt;

mod mymod;

trait MyTrait { }

const X: i32 = 1;
"#, r#"mod mymod;

use std::fmt;

const X: i32 = 1;

trait MyTrait { }

fn my_func() { }

struct MyStruct {}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_comments_move_with_items() {
    owc(r#"// My function
fn my_func() { }

// My import
use std::fmt;

// My module
mod mymod;
"#, r#"// My module
mod mymod;

// My import
use std::fmt;

// My function
fn my_func() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_comments_no_lost() {
    let res = format_str(r#"// My function
fn my_func() { }

// My import
use std::fmt;

// My module
mod mymod;
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    }).unwrap();
    assert!(res.lost_comments.is_empty(), "Lost comments: {:?}", res.lost_comments);
}

#[test]
fn ow_declaration_normalization_auto_concrete_variants_alphabetical() {
    // In auto mode, all `Concrete` leaves
    // (struct/enum/union/type_alias/fn/foreign_mod) share one rank and sort
    // alphabetically together — same as the old single-bucket behavior.
    owc(r#"struct SThing {}

fn u_func() { }

enum EThing { A }

type TThing = i32;

fn a_func() { }

union UThing { x: i32 }
"#, r#"fn a_func() { }

enum EThing {
    A,
}

struct SThing {}

type TThing = i32;

fn u_func() { }

union UThing {
    x: i32,
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_impl_follows_type() {
    owc(r#"impl MyStruct {
    fn method(&self) { }
}

struct MyStruct { }
"#, r#"struct MyStruct {}

impl MyStruct {
    fn method(&self) { }
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_impl_follows_type_generic() {
    owc(r#"impl<T: Clone + Send> Foo<T> {
    fn generic_clone_send(&self) { }
}

impl Foo<i32> {
    fn concrete_i32(&self) { }
}

impl<T> std::fmt::Display for &Foo<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}

impl<T> std::fmt::Display for Rc<Foo<T>> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}

impl Foo<String> {
    fn concrete_string(&self) { }
}

impl<T: Clone> Foo<T> {
    fn generic_clone(&self) { }
}

impl<T> Foo<T> {
    fn generic(&self) { }
}

struct Foo<T> {
    value: T,
}

impl<T> std::fmt::Display for Foo<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}
"#, r#"struct Foo<T> {
    value: T,
}

impl Foo<i32> {
    fn concrete_i32(&self) { }
}

impl Foo<String> {
    fn concrete_string(&self) { }
}

impl<T> Foo<T> {
    fn generic(&self) { }
}

impl<T: Clone> Foo<T> {
    fn generic_clone(&self) { }
}

impl<T: Clone + Send> Foo<T> {
    fn generic_clone_send(&self) { }
}

impl<T> std::fmt::Display for Foo<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}

impl<T> std::fmt::Display for &Foo<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}

impl<T> std::fmt::Display for Rc<Foo<T>> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_impl_for_external_type_and_trait() {
    owc(r#"impl SomeExternalTrait for SomeExternalStruct {
    fn do_thing(&self) { }
}

impl SomeExternalStruct {
    fn helper(&self) { }
}

fn other_func() { }
"#, r#"fn other_func() { }

impl SomeExternalStruct {
    fn helper(&self) { }
}

impl SomeExternalTrait for SomeExternalStruct {
    fn do_thing(&self) { }
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_impl_ref_rc() {
    owc(r#"impl std::fmt::Display for Rc<MyStruct> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}

impl std::fmt::Display for &MyStruct {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}

impl MyStruct {
    fn method(&self) { }
}

struct MyStruct { }

impl std::fmt::Display for MyStruct {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}
"#, r#"struct MyStruct {}

impl MyStruct {
    fn method(&self) { }
}

impl std::fmt::Display for MyStruct {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}

impl std::fmt::Display for &MyStruct {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}

impl std::fmt::Display for Rc<MyStruct> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Ok(())
    }
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_macro_use_first() {
    owc(r#"fn my_func() { }

#[macro_use]
extern crate log;

use std::fmt;

#[macro_use]
extern crate serde;

struct MyStruct { }
"#, r#"#[macro_use]
extern crate log;
#[macro_use]
extern crate serde;

use std::fmt;

fn my_func() { }

struct MyStruct {}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_multiple_structs_with_impls() {
    owc(r#"impl Bravo {
    fn b(&self) { }
}

impl Alpha {
    fn a(&self) { }
}

struct Charlie { }

impl Charlie {
    fn c(&self) { }
}

struct Alpha { }

struct Bravo { }
"#, r#"struct Alpha {}

impl Alpha {
    fn a(&self) { }
}

struct Bravo {}

impl Bravo {
    fn b(&self) { }
}

struct Charlie {}

impl Charlie {
    fn c(&self) { }
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_multiple_traits_with_impls() {
    owc(r#"impl Zebra for u8 { }

impl Alpha for u8 { }

trait Zebra { }

impl Mango for u8 { }

trait Mango { }

trait Alpha { }
"#, r#"trait Alpha { }

impl Alpha for u8 { }

trait Mango { }

impl Mango for u8 { }

trait Zebra { }

impl Zebra for u8 { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_auto_trait_impl_follows_struct() {
    owc(r#"struct Aardvark { }

trait MyTrait { }

struct Zebra { }

impl MyTrait for Camel { }

struct Camel { }

impl MyTrait for Aardvark { }

impl MyTrait for Zebra { }
"#, r#"trait MyTrait { }

struct Aardvark {}

impl MyTrait for Aardvark { }

struct Camel {}

impl MyTrait for Camel { }

struct Zebra {}

impl MyTrait for Zebra { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_category_concrete_group_bundles() {
    // The `concrete` group should still bundle its members so they sort together
    // (structs and fns interleaved alphabetically), for back-compat.
    owc(r#"struct BStruct {}

fn a_func() { }

struct AStruct {}

fn b_func() { }
"#, r#"fn a_func() { }

struct AStruct {}

fn b_func() { }

struct BStruct {}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByCategory(
            vec![DeclarationNormalizationCategory::Concrete],
        ),
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_category_custom_order() {
    owc(r#"fn my_func() { }

use std::fmt;

const X: i32 = 1;
"#, r#"const X: i32 = 1;

use std::fmt;

fn my_func() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByCategory(
            vec![
                DeclarationNormalizationCategory::Const,
                DeclarationNormalizationCategory::Use,
                DeclarationNormalizationCategory::Concrete,
            ],
        ),
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_category_duplicate_leaf_errors() {
    let res = format_str("fn a() {}\n", &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByCategory(
            vec![DeclarationNormalizationCategory::Fn, DeclarationNormalizationCategory::Fn],
        ),
        ..Default::default()
    });
    assert!(res.is_err(), "expected duplicate-leaf config to error, got: {:?}", res.map(|r| r.rendered));
}

#[test]
fn ow_declaration_normalization_by_category_granular_fn_before_struct() {
    // With granular categories, `Fn` before `Struct` puts functions ahead of structs
    // (unlike the `concrete` group which bundles them alphabetically).
    owc(r#"struct MyStruct {}

fn my_func() { }
"#, r#"fn my_func() { }

struct MyStruct {}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByCategory(
            vec![DeclarationNormalizationCategory::Fn, DeclarationNormalizationCategory::Struct],
        ),
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_category_leaf_before_group() {
    // `[Fn, Concrete]` should put fns first, then the _other_ concrete members after
    // — Fn contributed by the Concrete group is skipped as a duplicate of the earlier
    // explicit Fn.
    owc(r#"struct MyStruct {}

fn my_func() { }
"#, r#"fn my_func() { }

struct MyStruct {}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByCategory(
            vec![DeclarationNormalizationCategory::Fn, DeclarationNormalizationCategory::Concrete],
        ),
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_name() {
    owc(r#"fn b() { }

fn a() { }

use std::fmt;
"#, r#"use std::fmt;

fn a() { }

fn b() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_name_case_insensitive() {
    owc(r#"fn Zebra() { }

fn apple() { }
"#, r#"fn apple() { }

fn Zebra() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_name_comments_move_with_items() {
    owc(r#"// Comment for b
fn b() { }

// Comment for a
fn a() { }
"#, r#"// Comment for a
fn a() { }

// Comment for b
fn b() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_name_comments_no_lost() {
    let res = format_str(r#"// Comment for b
fn b() { }

// Comment for a
fn a() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    }).unwrap();
    assert!(res.lost_comments.is_empty(), "Lost comments: {:?}", res.lost_comments);
}

#[test]
fn ow_declaration_normalization_by_name_doc_comments_move_with_items() {
    owc(r#"/// Documentation for b
fn b() { }

/// Documentation for a
fn a() { }
"#, r#"/// Documentation for a
fn a() { }

/// Documentation for b
fn b() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_name_macro_use_first() {
    owc(r#"fn z_func() { }

#[macro_use]
extern crate serde;

use std::fmt;

#[macro_use]
extern crate log;

fn a_func() { }
"#, r#"#[macro_use]
extern crate serde;
#[macro_use]
extern crate log;

use std::fmt;

fn a_func() { }

fn z_func() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_by_name_multiline_comments() {
    owc(r#"// First line for z
// Second line for z
fn z() { }

// Comment for a
fn a() { }
"#, r#"// Comment for a
fn a() { }

// First line for z Second line for z
fn z() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_enum_by_name() {
    owc(r#"enum Foo {
    Zebra,
    Apple,
    Mango,
}
"#, r#"enum Foo {
    Apple,
    Mango,
    Zebra,
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_enum_repr_c_variants_unchanged() {
    owc(r#"#[repr(C)]
enum Foo {
    Zed,
    Alpha,
    Mid,
}
"#, r#"#[repr(C)]
enum Foo {
    Zed,
    Alpha,
    Mid,
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_enum_repr_primitive_variants_unchanged() {
    owc(r#"#[repr(u8)]
enum Foo {
    Zed,
    Alpha,
    Mid,
}
"#, r#"#[repr(u8)]
enum Foo {
    Zed,
    Alpha,
    Mid,
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_impl_auto() {
    owc(r#"struct Foo { }

impl Foo {
    fn my_func() { }

    type Bar = i32;

    const Z: i32 = 1;
}
"#, r#"struct Foo {}

impl Foo {
    const Z: i32 = 1;
    type Bar = i32;

    fn my_func() { }
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_impl_by_name() {
    owc(r#"struct Foo { }

impl Foo {
    fn z() { }

    fn a() { }
}
"#, r#"struct Foo {}

impl Foo {
    fn a() { }

    fn z() { }
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_inner_doc_comment_stays_at_top() {
    // //! comments stay at top even when items are reordered
    owc(r#"//! Module documentation

fn z_func() { }

fn a_func() { }
"#, r#"//! Module documentation
fn a_func() { }

fn z_func() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_inner_doc_comment_stays_at_top_auto() {
    // //! comments stay at top with auto category sorting
    owc(r#"//! Module documentation

fn z_func() { }

use std::fmt;
"#, r#"//! Module documentation
use std::fmt;

fn z_func() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_none() {
    owc(r#"fn b() { }

fn a() { }
"#, r#"fn b() { }

fn a() { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::None,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_struct_named_fields_by_name() {
    owc(r#"struct Foo {
    z: i32,
    a: String,
    m: bool,
}
"#, r#"struct Foo {
    a: String,
    m: bool,
    z: i32,
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_struct_repr_align_fields_sorted() {
    owc(r#"#[repr(align(8))]
struct Foo {
    z: i32,
    a: String,
    m: bool,
}
"#, r#"#[repr(align(8))]
struct Foo {
    a: String,
    m: bool,
    z: i32,
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_struct_repr_c_fields_unchanged() {
    owc(r#"#[repr(C)]
struct Foo {
    z: i32,
    a: String,
    m: bool,
}
"#, r#"#[repr(C)]
struct Foo {
    z: i32,
    a: String,
    m: bool,
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_struct_repr_c_packed_fields_unchanged() {
    owc(r#"#[repr(C, packed)]
struct Foo {
    z: i32,
    a: u8,
}
"#, r#"#[repr(C, packed)]
struct Foo {
    z: i32,
    a: u8,
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_struct_repr_packed_fields_unchanged() {
    owc(r#"#[repr(packed)]
struct Foo {
    z: i32,
    a: u8,
}
"#, r#"#[repr(packed)]
struct Foo {
    z: i32,
    a: u8,
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_struct_tuple_unchanged() {
    owc(r#"struct Foo(i32, String);
"#, r#"struct Foo(i32, String);
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_trait_auto() {
    owc(r#"trait Foo {
    fn my_func();

    type Bar;

    const Z: i32;
}
"#, r#"trait Foo {
    const Z: i32;
    type Bar;

    fn my_func();
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_declaration_normalization_trait_by_name() {
    owc(r#"trait Foo {
    fn z();

    fn a();
}
"#, r#"trait Foo {
    fn a();
    fn z();
}
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::ByName,
        ..Default::default()
    });
}

#[test]
fn ow_deprecated_type_where_before_eq() {
    ow(r#"impl Foo for Bar {
    type A<'a> where Self: 'a = ();
}
"#, r#"impl Foo for Bar {
    type A<'a> = ()
    where
        Self: 'a;
}
"#);
}

#[test]
fn ow_deprecated_type_where_before_eq_bounds_with_angle_eq() {
    ow(r#"impl Foo for Bar {
    type A<'a> where Self: Iterator<Item = u32> = Vec<u8>;
}
"#, r#"impl Foo for Bar {
    type A<'a> = Vec<u8>
    where
        Self: Iterator<Item = u32>;
}
"#);
}

#[test]
fn ow_deprecated_type_where_comment_preserved() {
    ow(r#"impl Foo for Bar {
    // keep me
    type A<'a> where Self: 'a = ();
}
"#, r#"impl Foo for Bar {
    // keep me
    type A<'a> = ()
    where
        Self: 'a;
}
"#);
}

#[test]
fn ow_deprecated_type_where_impl_return_not_misdetected() {
    ow(r#"fn f() -> impl Send {
    type A<T> where T: Copy = T;
}
"#, r#"fn f() -> impl Send {
    type A<T>
    where
        T: Copy = T;
}
"#);
}

#[test]
fn ow_deprecated_type_where_local_alias_untouched() {
    ow(r#"fn f() {
    type A<T> where T: Copy = T;
}
"#, r#"fn f() {
    type A<T>
    where
        T: Copy = T;
}
"#);
}

#[test]
fn ow_deprecated_type_where_mixed_free_and_assoc() {
    ow(r#"type Free<const C: usize> where [u8; C]: Sized = [u8; C];
impl Foo for Bar {
    type A<'a> where Self: 'a = ();
}
"#, r#"type Free<const C: usize>
where
    [u8; C]: Sized = [u8; C];

impl Foo for Bar {
    type A<'a> = ()
    where
        Self: 'a;
}
"#);
}

#[test]
fn ow_deprecated_type_where_modern_form_unchanged() {
    ow(r#"impl Foo for Bar {
    type A<'a> = () where Self: 'a;
}
"#, r#"impl Foo for Bar {
    type A<'a> = ()
    where
        Self: 'a;
}
"#);
}

#[test]
fn ow_deprecated_type_where_trait_context() {
    ow(r#"trait Foo {
    type A<'a> where Self: 'a = ();
}
"#, r#"trait Foo {
    type A<'a> = ()
    where
        Self: 'a;
}
"#);
}

#[test]
fn ow_directive_comment_external_formatter() {
    let mut external_formatters = BTreeMap::new();
    external_formatters.insert("sed".to_string(), ExternalFormatterConfig {
        commandline: vec!["sed".to_string(), "-e".to_string(), "s/hello/HELLO/".to_string()],
        adjust_indent: false,
    });
    owc(r##"fn main() {
    let x =
        //# genemichaels-external: sed
        "hello";
}
"##, r##"fn main() {
    let x =
        //# genemichaels-external: sed
        "HELLO";
}
"##, &FormatConfig {
        external_formatters,
        ..Default::default()
    });
}

#[test]
fn ow_dont_format_when_explicit_normal() {
    // Before/after newlines inconsequential
    owc(r#" 
//  remove extra spaces"#, r#"//  remove extra spaces
"#, &FormatConfig {
        max_width: 120,
        explicit_markdown_comments: true,
        ..Default::default()
    });
}

#[test]
fn ow_dyn_long_no_blank_line1() {
    ow(r#"fn id() -> dyn Fn(
    &dyn Fn(
        &dyn Fn(
            &dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn()))))))))
        )
    )
) {}
"#, r#"fn id() -> dyn
    Fn(
        &dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn(&dyn Fn())))))))))),
    ) {
}
"#);
}

#[test]
fn ow_external_formatter_adjust_indent_off() {
    let mut external_formatters = BTreeMap::new();
    external_formatters.insert("cat".to_string(), ExternalFormatterConfig {
        commandline: vec!["cat".to_string()],
        adjust_indent: false,
    });
    owc(r##"fn main() {
    let x =
        //# genemichaels-external: cat
        r#"
        line1
        line2
    "#;
}
"##, r##"fn main() {
    let x =
        //# genemichaels-external: cat
        r#"
        line1
        line2
    "#;
}
"##, &FormatConfig {
        external_formatters,
        ..Default::default()
    });
}

#[test]
fn ow_external_formatter_adjust_indent_on() {
    let mut external_formatters = BTreeMap::new();
    external_formatters.insert("sed".to_string(), ExternalFormatterConfig {
        commandline: vec!["sed".to_string(), "-e".to_string(), "s/^\\s+//".to_string()],
        adjust_indent: true,
    });
    owc(r##"fn main() {
    let x =
        //# genemichaels-external: sed
        r#"
        line1
        line2
    "#;
}
"##, r##"fn main() {
    let x =
        //# genemichaels-external: sed
        r#"
           line1
           line2
           "#;
}
"##, &FormatConfig {
        external_formatters,
        ..Default::default()
    });
}

#[test]
fn ow_external_formatter_left_strip() {
    let mut external_formatters = std::collections::BTreeMap::new();
    external_formatters.insert("cat".to_string(), ExternalFormatterConfig {
        commandline: vec!["cat".to_string()],
        adjust_indent: true,
    });
    owc(r##"fn main() {
    let x =
        //# genemichaels-external: cat
        r#"
          line1
        line2
    "#;
}
"##, r##"fn main() {
    let x =
        //# genemichaels-external: cat
        r#"
             line1
           line2
           "#;
}
"##, &FormatConfig {
        external_formatters,
        ..Default::default()
    });
}

#[test]
fn ow_external_formatter_to_raw() {
    let mut external_formatters = BTreeMap::new();
    external_formatters.insert("cat".to_string(), ExternalFormatterConfig {
        commandline: vec!["cat".to_string()],
        adjust_indent: true,
    });
    owc(r#"fn main() {
    let x =
        //# genemichaels-external: cat
        "line1
line2";
}
"#, r##"fn main() {
    let x =
        //# genemichaels-external: cat
        r#"line1
           line2"#;
}
"##, &FormatConfig {
        external_formatters,
        ..Default::default()
    });
}

#[test]
fn ow_format_explicit_normal() {
    // Before/after newlines inconsequential
    ow(r#" 
//?  remove extra spaces"#, r#"//? remove extra spaces
"#);
}

#[test]
fn ow_format_rust_in_comment() {
    ow(r#"/// ```rust
/// fn  foo(  )  {
/// }
/// ```
fn main() {}
"#, r#"/// ```rust
/// fn foo() { }
/// ```
fn main() { }
"#);
}

#[test]
fn ow_genem_skip_no_attrs() {
    ow(r#"fn main() {
    //# genemichaels-skip
    struct SomeStrangeIndentation {
 abcd: i32,
                              def: String, k: Option<
               (
                  )>}
}
"#, r#"fn main() {
    //# genemichaels-skip
    struct SomeStrangeIndentation {
 abcd: i32,
                              def: String, k: Option<
               (
                  )>}
}
"#);
}

#[test]
fn ow_import_combine_duplicate_attr_comment_dropped1() {
    let res = format_str(r#"// Comment A
#[cfg(feature = "x")]
use a;
// Comment A
#[cfg(feature = "x")]
use b;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    }).unwrap();
    assert!(res.lost_comments.is_empty(), "Comments lost: {:?}", res.lost_comments);
}

#[test]
fn ow_import_normalization_combine() {
    owc(r#"// Comment 1
use std::collections::BTreeMap;
// Comment 1
use std::collections::BTreeSet;
"#, r#"use {
    // Comment 1
    std::collections::BTreeMap,
    // Comment 1
    std::collections::BTreeSet,
};
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_attr_whitespace_loss() {
    owc(r#"// Comment A
#[cfg(feature = "x")]
use a;
// Comment A
#[cfg(feature = "x")]
use b;
"#, r#"// Comment A
#[cfg(feature = "x")]
use {
    a,
    b,
};
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_attr_whitespace_no_combine() {
    owc(r#"// Comment A
#[cfg(feature = "x")]
use a;
// Comment B
#[cfg(feature = "x")]
use b;
"#, r#"// Comment A
#[cfg(feature = "x")]
use a;

// Comment B
#[cfg(feature = "x")]
use b;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_mixed() {
    owc(r#"use std::collections::BTreeMap;
pub mod x { type A = i32; }
use x::A;
"#, r#"use std::collections::BTreeMap;

pub mod x {
    type A = i32;
}

use x::A;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_self_wrap() {
    owc(r#"use spaghettinuum_native::utils::identity_secret::new_card_identity_secret;
use spaghettinuum_native::utils::pgp::{self};
"#, r#"use spaghettinuum_native::utils::{
    identity_secret::new_card_identity_secret,
    pgp::{
        self,
    },
};
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_single_use_group() {
    owc(r#"use {
    crate::{
        a::B,
        c::D,
    },
    flowcontrol::shed,
    dumpster::unsync::Gc,
    v8::tc_scope,
    jswrap::JsWrap,
    core::mem,
    core::marker::Copy,
};
"#, r#"use {
    core::{
        marker::Copy,
        mem,
    },
    crate::{
        a::B,
        c::D,
    },
    dumpster::unsync::Gc,
    flowcontrol::shed,
    jswrap::JsWrap,
    v8::tc_scope,
};
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_sub_diff() {
    owc(r#"use std::
    // Needed for X
    collections::BTreeMap;
use std::collections::BTreeSet;
"#, r#"use std::{
    // Needed for X
    collections::BTreeMap,
    collections::BTreeSet,
};
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_sub_diff2() {
    owc(r#"use std::{
    // Needed for X
    collections::BTreeMap,
    collections::CTreeMap
};
use std::collections::BTreeSet;
"#, r#"use std::{
    // Needed for X
    collections::BTreeMap,
    collections::{
        BTreeSet,
        CTreeMap,
    },
};
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_sub_diff3() {
    owc(r#"use std::{
    // Needed for X
    collections::{
        m::BTreeMap,
        m::CTreeMap,
    },
    collections::CTreeMap
};
use std::collections::BTreeSet;
"#, r#"use std::{
    // Needed for X
    collections::m::{
        BTreeMap,
        CTreeMap,
    },
    collections::{
        BTreeSet,
        CTreeMap,
    },
};
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_sub_diff4() {
    owc(r#"
use a::{
    b::X,
    c,
    b::Y,
};
use d::Y;
use a::b::Z;
"#, r#"use {
    a::{
        b::{
            X,
            Y,
            Z,
        },
        c,
    },
    d::Y,
};
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_combine_vis_diff() {
    owc(r#"pub use a;
use b;
"#, r#"pub use a;
use b;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Combine,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_none() {
    owc(r#"use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Debug;
"#, r#"use std::collections::{
    BTreeMap,
    BTreeSet,
};
use std::fmt::Debug;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::None,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_split() {
    owc(r#"// Comment 1
use std::collections::{BTreeSet, BTreeMap};
"#, r#"// Comment 1
use std::collections::BTreeMap;

// Comment 1
use std::collections::BTreeSet;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Split,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_split_attr_whitespace_loss() {
    owc(r#"// Leading comment
#[cfg(feature = "a")]
use {a, b};
"#, r#"// Leading comment
#[cfg(feature = "a")]
use a;
#[cfg(feature = "a")]
use b;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Split,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_split_comment() {
    owc(r#"use std::{
    // comment
    collections::{
        BTreeMap,
        CTreeMap,
    },
};
"#, r#"use std::
    // comment
    collections::BTreeMap;
use std::
    // comment
    collections::CTreeMap;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Split,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_split_doc_comment() {
    owc(r#"//! This is a module doc comment

use std::collections::{HashMap, BTreeSet};
"#, r#"//! This is a module doc comment
use std::collections::BTreeSet;
use std::collections::HashMap;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Split,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_split_doc_comment_reorder() {
    owc(r#"//! Doc
use b;
use a;
"#, r#"//! Doc
use a;
use b;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Split,
        ..Default::default()
    });
}

#[test]
fn ow_import_normalization_split_mismatched_cmp() {
    owc(r#"// Comment B
use b;
// Comment A
use a;
"#, r#"// Comment A
use a;

// Comment B
use b;
"#, &FormatConfig {
        import_normalization: genemichaels_lib::ImportNormalizationMode::Split,
        ..Default::default()
    });
}

#[test]
fn ow_inner_doc_before_inner_attrs() {
    owc(r#"#![allow(x)]
//! Doc
#![allow(y)]
mod m {
    #![allow(x)]
    //! Doc
    use a;
}
"#, r#"//! Doc
#![allow(x)]
#![allow(y)]

mod m {
    //! Doc
    #![allow(x)]

    use a;
}
"#, &FormatConfig::default());
}

#[test]
fn ow_inner_doc_line_end() {
    owc(r#"fn f() { //! Doc
    let x = 1;
}
"#, r#"fn f() {
    //! Doc
    let x = 1;
}
"#, &FormatConfig::default());
}

#[test]
fn ow_macro_match_keep_arm_commas1() {
    ow(r#"fn main() {
    println!("{:?}", match {} { x => {} y => 1 });
}
"#, r#"fn main() {
    println!("{:?}", match { } {
        x => { }
        y => 1
    });
}
"#);
}

#[test]
fn ow_macro_tuple_keep_no_trailing_comma1() {
    ow(r#"fn main() {
    assert_eq!(((1, 2,
// c
 3)));
}
"#, r#"fn main() {
    assert_eq!(((
        1,
        2,
        // c
        3
    )));
}
"#);
}

#[test]
fn ow_match_arm_comma_comment1() {
    ow(r#"fn main() {
    match i {
        .. => {}
// a
,
        _ => ()
// b
,
    }
}
"#, r#"fn main() {
    match i {
        .. => { },
        // a
        _ => (),
        // b
    }
}
"#);
}

fn ow_no_lost(before: &str, want_after: &str) {
    let res = format_str(before, &FormatConfig::default()).unwrap();
    assert!(res.lost_comments.is_empty(), "Comments lost: {:?}", res.lost_comments);
    pretty_assertions::assert_str_eq!(want_after, res.rendered);
}

#[test]
fn ow_ptr_type_comment1() {
    ow(r#"fn main() {
    let x = y as *
// a
const u8;
}
"#, r#"fn main() {
    let x = y as *
        // a
        const u8;
}
"#);
}

#[test]
fn ow_raw_string_wrap() {
    owc(
        r##"fn main() {
    let x = r#"
        short
        this is a very long line that should cause the entire let statement to wrap because it exceeds the maximum line length
    "#;
}
"##,
        r##"fn main() {
    let x =
        r#"
        short
        this is a very long line that should cause the entire let statement to wrap because it exceeds the maximum line length
    "#;
}
"##,
        &FormatConfig {
            max_width: 80,
            ..Default::default()
        },
    );
}

#[test]
fn ow_relocate_comment_item_keyword1() {
    ow_no_lost(r#"struct /* c */Url;
"#, r#"// c
struct Url;
"#);
}

#[test]
fn ow_relocate_comment_merge1() {
    ow_no_lost(r#"// a
type T/* b */ = f32;
"#, r#"// a b
type T = f32;
"#);
}

#[test]
fn ow_relocate_comment_statement1() {
    ow_no_lost(r#"fn main() {
    let mut /* c */a = 1;
    const FOO: usize /* d */= 0;
}
"#, r#"fn main() {
    // c
    let mut a = 1;
    const FOO: usize
    // d
    = 0;
}
"#);
}

#[test]
fn ow_remove_blanks1() {
    ow(r#"fn main() {

}
"#, r#"fn main() { }
"#);
}

#[test]
fn ow_remove_blanks2() {
    ow(r#"fn main() {
    let mut x = 7;

    x *= 2;
}
"#, r#"fn main() {
    let mut x = 7;
    x *= 2;
}
"#);
}

#[test]
fn ow_rustfmt_skip_end_line_end_comment_keep() {
    owc(r#"fn main() {
    #[rustfmt::skip]
    struct SomeStrangeIndentation {
       } // End line end comment
}
"#, r#"fn main() {
    // End line end comment
    #[rustfmt::skip]
    struct SomeStrangeIndentation {
       }
}
"#, &FormatConfig {
        max_width: 120,
        explicit_markdown_comments: true,
        ..Default::default()
    });
}

#[test]
fn ow_rustfmt_skip_inner_and_after_comment() {
    owc(r#"fn main() {
    #[rustfmt::skip]
    let
    // inner
    (); // after
}
"#, r#"fn main() {
    // after
    #[rustfmt::skip]
    let
    // inner
    ();
}
"#, &FormatConfig {
        max_width: 120,
        explicit_markdown_comments: true,
        ..Default::default()
    });
}

#[test]
fn ow_rustfmt_skip_inner_line_end_comment() {
    owc(r#"fn main() {
    #[rustfmt::skip]
    // before
    fn f()   // inner
    {}
}
"#, r#"fn main() {
    #[rustfmt::skip]
    // before
    fn f()   // inner
    {}
}
"#, &FormatConfig {
        max_width: 120,
        explicit_markdown_comments: true,
        ..Default::default()
    });
}

#[test]
fn ow_rustfmt_skip_start_comment_duplication() {
    owc(r#"fn main() {
    #[rustfmt::skip] // early comment
    struct SomeStrangeIndentation { }
}
"#, r#"fn main() {
    // early comment
    #[rustfmt::skip]
    struct SomeStrangeIndentation { }
}
"#, &FormatConfig {
        max_width: 120,
        explicit_markdown_comments: true,
        ..Default::default()
    });
}

#[test]
fn ow_sort_impls_trailing_comma1() {
    owc_stable(r#"struct W;
impl<
// c
T: Send> Clone for W { }
impl<T: Send> Copy for W { }
"#, r#"struct W;

impl<
    // c
    T: Send,
> Clone for W { }

impl<T: Send> Copy for W { }
"#, &FormatConfig {
        declaration_normalization: DeclarationNormalizationMode::Auto,
        ..Default::default()
    });
}

#[test]
fn ow_split_use_first_line_comment1() {
    owc_stable(r#"use std::intrinsics; // e
fn main() {}
"#, r#"// e
use std::intrinsics;

fn main() { }
"#, &FormatConfig {
        import_normalization: ImportNormalizationMode::Split,
        ..Default::default()
    });
}

#[test]
fn ow_syn3_impl_const_unparseable() {
    let res = format_str("impl const Drop for S { }\n", &FormatConfig::default());
    assert!(res.is_err(), "expected const impl to fail parsing, got: {:?}", res.map(|r| r.rendered));
}

#[test]
fn ow_syn3_static_closure_unparseable() {
    let res = format_str("fn f() {\n    let c = static || 3;\n}\n", &FormatConfig::default());
    assert!(res.is_err(), "expected static closure to fail parsing, got: {:?}", res.map(|r| r.rendered));
}

#[test]
fn ow_vec_macro_trailing_comma() {
    ow(r#"fn main() {
    let x = vec![1, 2, 3,];
}
"#, r#"fn main() {
    let x = vec![1, 2, 3];
}
"#);
}

#[test]
fn ow_vec_macro_trailing_comma_split() {
    owc(r#"fn main() {
    let x = vec![1, 2, 3];
}
"#, r#"fn main() {
    let x =
        vec![
            1,
            2,
            3,
        ];
}
"#, &FormatConfig {
        max_width: 20,
        ..Default::default()
    });
}

#[test]
fn ow_verbatim_comment_trailing_blank_lines1() {
    owc_stable(
        "/*! # A\nplus one[^1] and  x\n\n\n*/\n",
        "//! # A\n//!\n//! plus one[^1] and  x\n",
        &FormatConfig::default(),
    );
}

fn owc(before: &str, want_after: &str, config: &FormatConfig) {
    let res = format_str(before, config).unwrap();
    assert!(
        want_after == res.rendered,
        "Formatted text changed:\n\nWant after:\n{}\n\nAfter:\n{}\n",
        want_after
            .split("\n")
            .enumerate()
            .map(|(line, text)| format!("{:>03} [{}]", line, text))
            .collect::<Vec<String>>()
            .join("\n"),
        res
            .rendered
            .split("\n")
            .enumerate()
            .map(|(line, text)| format!("{:>03} [{}]", line, text))
            .collect::<Vec<String>>()
            .join("\n")
    );
}

fn owc_stable(before: &str, want_after: &str, config: &FormatConfig) {
    owc(before, want_after, config);
    let res = format_str(want_after, config).unwrap();
    assert!(res.lost_comments.is_empty(), "Comments remain: {:?}", res.lost_comments);
    pretty_assertions::assert_str_eq!(want_after, res.rendered);
}

#[test]
fn rt_external_formatter_raw_string() {
    let res = format_str(r##"fn f() -> &'static str {
    let x =
        //# genemichaels-external: fake
        r#"
       aaaaa
    "#;
}
"##, &FormatConfig {
        external_formatters: BTreeMap::from([("fake".to_string(), ExternalFormatterConfig {
            commandline: vec!["sed".to_string(), "s/a/b/g".to_string()],
            adjust_indent: false,
        })]),
        ..Default::default()
    }).unwrap();
    pretty_assertions::assert_str_eq!(r##"fn f() -> &'static str {
    let x =
        //# genemichaels-external: fake
        r#"
       bbbbb
    "#;
}
"##, res.rendered);
}
