use {
    crate::{
        Alignment,
        Formattable,
        FormattableStmt,
        IncMacroDepth,
        MakeSegsState,
        MarginGroup,
        SplitGroupBuilder,
        SplitGroupIdx,
        check_split_brace_threshold,
        new_sg,
        sg_general::{
            append_binary,
            append_bracketed_statement_list,
            append_macro_body,
            append_macro_bracketed,
            append_whitespace,
            new_sg_binary,
            new_sg_block,
            new_sg_macro,
            new_sg_outer_attrs,
        },
        sg_general_lists::{
            InlineListSuffix,
            append_bracketed_list,
            append_bracketed_list_common,
            append_bracketed_list_curly,
            append_inline_list,
            new_sg_bracketed_list,
        },
        sg_type::{
            append_generics,
            append_generics_part_a,
            append_path,
            build_generics_part_b,
            build_path,
        },
    },
    quote::ToTokens,
    syn::{
        Expr,
        Field,
        ForeignItem,
        ImplItem,
        Item,
        ReturnType,
        Signature,
        StaticMutability,
        Stmt,
        TraitItem,
        UseTree,
        Variant,
        Visibility,
        spanned::Spanned,
    },
};

fn append_vis(out: &mut MakeSegsState, base_indent: &Alignment, node: &mut SplitGroupBuilder, vis: &Visibility) {
    match vis {
        syn::Visibility::Public(x) => {
            append_whitespace(out, base_indent, node, x.span.start());
            node.seg(out, "pub ");
        },
        syn::Visibility::Restricted(r) => {
            append_whitespace(out, base_indent, node, r.pub_token.span.start());
            node.seg(out, "pub(");
            if r.in_token.is_some() {
                node.seg(out, "in ");
            }
            node.child({
                let mut node = new_sg(out);
                append_path(
                    out,
                    &mut node,
                    base_indent,
                    r.path.leading_colon.map(|t| Some(t.spans[0].start())),
                    r.path.segments.pairs(),
                );
                node.build(out)
            });
            node.seg(out, ") ");
        },
        syn::Visibility::Inherited => { },
    }
}

fn new_sg_sig(out: &mut MakeSegsState, base_indent: &Alignment, sig: &Signature) -> SplitGroupIdx {
    let mut sg = new_sg(out);
    if let Some(x) = sig.constness {
        append_whitespace(out, base_indent, &mut sg, x.span.start());
        sg.seg(out, "const ");
    }
    if let Some(x) = sig.asyncness {
        append_whitespace(out, base_indent, &mut sg, x.span.start());
        sg.seg(out, "async ");
    }
    match &sig.safety {
        syn::Safety::Safe(x) => {
            append_whitespace(out, base_indent, &mut sg, x.span.start());
            sg.seg(out, "safe ");
        },
        syn::Safety::Unsafe(x) => {
            append_whitespace(out, base_indent, &mut sg, x.span.start());
            sg.seg(out, "unsafe ");
        },
        syn::Safety::Default => { },
    }
    if let Some(abi) = &sig.abi {
        append_whitespace(out, base_indent, &mut sg, abi.extern_token.span.start());
        sg.seg(out, "extern ");
        if let Some(name) = &abi.name {
            append_whitespace(out, base_indent, &mut sg, name.span().start());
            sg.seg(out, name.to_token_stream().to_string());
            sg.seg(out, " ");
        }
    }
    append_whitespace(out, base_indent, &mut sg, sig.fn_token.span.start());
    sg.seg(out, "fn ");
    append_whitespace(out, base_indent, &mut sg, sig.ident.span().start());
    sg.seg(out, &sig.ident);
    append_generics_part_a(out, base_indent, &mut sg, &sig.generics);
    sg.child(
        new_sg_bracketed_list(
            out,
            base_indent,
            sig.paren_token.span.open().start(),
            "(",
            false,
            ",",
            &sig.inputs,
            if let Some(v) = &sig.variadic {
                InlineListSuffix::Extra(|out: &mut MakeSegsState, base_indent: &Alignment| {
                    new_sg_outer_attrs(
                        out,
                        base_indent,
                        &v.attrs,
                        || v.span(),
                        |out: &mut MakeSegsState, base_indent: &Alignment| {
                            let mut sg = new_sg(out);
                            if let Some((pat, colon)) = &v.pat {
                                sg.child(pat.make_segs(out, base_indent));
                                append_whitespace(out, base_indent, &mut sg, colon.span.start());
                                sg.seg(out, ": ");
                            }
                            append_whitespace(out, base_indent, &mut sg, v.dots.spans[0].start());
                            sg.seg(out, "...");
                            return sg.build(out);
                        },
                    )
                })
            } else {
                if out.macro_depth.get() == 0 {
                    InlineListSuffix::Punct
                } else {
                    InlineListSuffix::VerbatimPunct
                }
            },
            sig.paren_token.span.close().start(),
            ")",
        ),
    );
    match &sig.output {
        ReturnType::Default => { },
        ReturnType::Type(arrow, t) => {
            append_whitespace(out, base_indent, &mut sg, arrow.span().start());
            sg.seg(out, " -> ");
            sg.child(t.make_segs(out, base_indent));
        },
    }
    if let Some(wh) = &sig.generics.where_clause {
        sg.child(build_generics_part_b(out, base_indent, wh));
    }
    sg.build(out)
}

impl Formattable for &UseTree {
    fn has_attrs(&self) -> bool {
        false
    }

    fn make_segs(&self, out: &mut MakeSegsState, base_indent: &Alignment) -> SplitGroupIdx {
        let mut sg = new_sg(out);
        match self {
            syn::UseTree::Path(x) => {
                append_whitespace(out, base_indent, &mut sg, x.ident.span().start());
                sg.seg(out, &format!("{}::", x.ident));
                sg.child(x.tree.make_segs(out, &base_indent.indent()));
            },
            syn::UseTree::Name(x) => {
                append_whitespace(out, base_indent, &mut sg, x.ident.span().start());
                sg.seg(out, &x.ident.to_string());
            },
            syn::UseTree::Rename(x) => {
                append_whitespace(out, base_indent, &mut sg, x.ident.span().start());
                append_whitespace(out, base_indent, &mut sg, x.rename.span().start());
                sg.seg(out, format!("{} as {}", x.ident, x.rename));
            },
            syn::UseTree::Glob(g) => {
                append_whitespace(out, base_indent, &mut sg, g.star_token.span().start());
                sg.seg(out, "*");
            },
            syn::UseTree::Group(x) => {
                let item_comments = x.items.iter().any(|item| {
                    return item.to_token_stream().into_iter().any(|t| {
                        return !matches!(t, proc_macro2::TokenTree::Group(_)) &&
                            out.whitespaces.contains_key(&crate::whitespace::HashLineColumn(t.span().start()));
                    });
                });
                if check_split_brace_threshold(out, x.items.len()) || item_comments {
                    sg.initial_split();
                }
                append_bracketed_list(
                    out,
                    base_indent,
                    &mut sg,
                    x.brace_token.span.open().start(),
                    "{",
                    true,
                    ",",
                    &x.items,
                    if out.macro_depth.get() == 0 {
                        InlineListSuffix::<Expr>::Punct
                    } else {
                        InlineListSuffix::VerbatimPunct
                    },
                    x.brace_token.span.close().start(),
                    "}",
                );
            },
        }
        sg.build(out)
    }
}

impl Formattable for Field {
    fn has_attrs(&self) -> bool {
        !self.attrs.is_empty()
    }

    fn make_segs(&self, out: &mut MakeSegsState, base_indent: &Alignment) -> SplitGroupIdx {
        new_sg_outer_attrs(
            out,
            base_indent,
            &self.attrs,
            || self.span(),
            |out: &mut MakeSegsState, base_indent: &Alignment| {
                let mut sg = new_sg(out);
                append_vis(out, base_indent, &mut sg, &self.vis);
                if let Some(n) = &self.ident {
                    append_whitespace(out, base_indent, &mut sg, n.span().start());
                    sg.seg(out, &format!("{}: ", n));
                }
                sg.child(self.ty.make_segs(out, base_indent));
                if let Some((eq, default)) = &self.default {
                    append_whitespace(out, base_indent, &mut sg, eq.span.start());
                    append_binary(out, base_indent, &mut sg, " =", default);
                }
                sg.build(out)
            },
        )
    }
}

impl Formattable for ForeignItem {
    fn has_attrs(&self) -> bool {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            ForeignItem::Fn(x) => !x.attrs.is_empty(),
            ForeignItem::Static(x) => !x.attrs.is_empty(),
            ForeignItem::Type(x) => !x.attrs.is_empty(),
            ForeignItem::Macro(x) => !x.attrs.is_empty(),
            ForeignItem::Verbatim(_) => false,
            _ => unreachable!(),
        }
    }

    fn make_segs(&self, out: &mut MakeSegsState, base_indent: &Alignment) -> SplitGroupIdx {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            ForeignItem::Fn(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    sg.child(new_sg_sig(out, base_indent, &x.sig));
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            ForeignItem::Static(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    match &x.safety {
                        syn::Safety::Safe(t) => {
                            append_whitespace(out, base_indent, &mut sg, t.span.start());
                            sg.seg(out, "safe ");
                        },
                        syn::Safety::Unsafe(t) => {
                            append_whitespace(out, base_indent, &mut sg, t.span.start());
                            sg.seg(out, "unsafe ");
                        },
                        syn::Safety::Default => { },
                    }
                    append_whitespace(out, base_indent, &mut sg, x.static_token.span.start());
                    sg.seg(out, "static ");
                    if let StaticMutability::Mut(x) = x.mutability {
                        append_whitespace(out, base_indent, &mut sg, x.span.start());
                        sg.seg(out, "mut ");
                    }
                    append_whitespace(out, base_indent, &mut sg, x.ident.span().start());
                    sg.seg(out, &x.ident.to_string());
                    append_whitespace(out, base_indent, &mut sg, x.colon_token.span.start());
                    append_binary(out, base_indent, &mut sg, ":", &*x.ty);
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            ForeignItem::Type(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.type_token.span.start());
                    let mut prefix = String::new();
                    prefix.push_str("type ");
                    prefix.push_str(&x.ident.to_string());
                    sg.seg(out, &prefix);
                    append_generics(out, base_indent, &mut sg, &x.generics);
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            ForeignItem::Macro(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    new_sg_macro(out, base_indent, &x.mac, x.semi_token.is_some())
                },
            ),
            ForeignItem::Verbatim(x) => {
                let _in_macro = IncMacroDepth::new(out);
                let mut sg = new_sg(out);
                append_macro_body(out, base_indent, &mut sg, x.clone());
                sg.build(out)
            },
            _ => unreachable!(),
        }
    }
}

impl FormattableStmt for ForeignItem {
    fn want_margin(&self) -> (MarginGroup, bool) {
        (MarginGroup::None, false)
    }
}

impl Formattable for ImplItem {
    fn has_attrs(&self) -> bool {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            ImplItem::Const(x) => !x.attrs.is_empty(),
            ImplItem::Fn(x) => !x.attrs.is_empty(),
            ImplItem::Type(x) => !x.attrs.is_empty(),
            ImplItem::Macro(x) => !x.attrs.is_empty(),
            ImplItem::Verbatim(_) => false,
            _ => unreachable!(),
        }
    }

    fn make_segs(&self, out: &mut MakeSegsState, base_indent: &Alignment) -> SplitGroupIdx {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            ImplItem::Const(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    sg.child({
                        let mut sg = new_sg(out);
                        append_vis(out, base_indent, &mut sg, &x.vis);
                        let mut prefix = String::new();
                        if let Some(d) = x.modifiers.defaultness {
                            append_whitespace(out, base_indent, &mut sg, d.span.start());
                            prefix.push_str("default ");
                        }
                        append_whitespace(out, base_indent, &mut sg, x.const_token.span.start());
                        prefix.push_str("const ");
                        prefix.push_str(&x.ident.to_string());
                        sg.seg(out, &prefix);
                        append_binary(out, base_indent, &mut sg, ":", &x.ty);
                        sg.build(out)
                    });
                    append_binary(out, base_indent, &mut sg, " =", &x.expr);
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            ImplItem::Fn(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    if let Some(def) = &x.modifiers.defaultness {
                        append_whitespace(out, base_indent, &mut sg, def.span.start());
                        sg.seg(out, "default ");
                    }
                    sg.child(new_sg_sig(out, base_indent, &x.sig));
                    sg.child(
                        new_sg_block(
                            out,
                            base_indent,
                            x.block.brace_token.span.open().start(),
                            " {",
                            Some(&x.attrs),
                            &x.block.stmts,
                            x.block.brace_token.span.close().start(),
                        ),
                    );
                    sg.reverse_children();
                    sg.build(out)
                },
            ),
            ImplItem::Type(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    let mut prefix = String::new();
                    if let Some(d) = x.modifiers.defaultness {
                        append_whitespace(out, base_indent, &mut sg, d.span.start());
                        prefix.push_str("default ");
                    }
                    append_whitespace(out, base_indent, &mut sg, x.type_token.span.start());
                    prefix.push_str("type ");
                    prefix.push_str(&x.ident.to_string());
                    sg.seg(out, &prefix);
                    append_generics_part_a(out, base_indent, &mut sg, &x.generics);
                    append_binary(out, base_indent, &mut sg, " =", &x.ty);
                    if let Some(wh) = &x.generics.where_clause {
                        sg.child(build_generics_part_b(out, base_indent, wh));
                    }
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            ImplItem::Macro(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    new_sg_macro(out, base_indent, &x.mac, x.semi_token.is_some())
                },
            ),
            ImplItem::Verbatim(x) => {
                let _in_macro = IncMacroDepth::new(out);
                let mut sg = new_sg(out);
                append_macro_body(out, base_indent, &mut sg, x.clone());
                sg.build(out)
            },
            _ => unreachable!(),
        }
    }
}

impl FormattableStmt for ImplItem {
    fn want_margin(&self) -> (MarginGroup, bool) {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            ImplItem::Const(_) => (MarginGroup::None, false),
            ImplItem::Fn(_) => (MarginGroup::BlockDef, true),
            ImplItem::Type(_) => (MarginGroup::None, false),
            ImplItem::Macro(_) => (MarginGroup::BlockDef, true),
            ImplItem::Verbatim(_) => (MarginGroup::None, false),
            _ => unreachable!(),
        }
    }
}

impl Formattable for Item {
    fn has_attrs(&self) -> bool {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            Item::Const(x) => !x.attrs.is_empty(),
            Item::Enum(x) => !x.attrs.is_empty(),
            Item::ExternCrate(x) => !x.attrs.is_empty(),
            Item::Fn(x) => !x.attrs.is_empty(),
            Item::ForeignMod(x) => !x.attrs.is_empty(),
            Item::Impl(x) => !x.attrs.is_empty(),
            Item::Macro(x) => !x.attrs.is_empty(),
            Item::Mod(x) => !x.attrs.is_empty(),
            Item::Static(x) => !x.attrs.is_empty(),
            Item::Struct(x) => !x.attrs.is_empty(),
            Item::Trait(x) => !x.attrs.is_empty(),
            Item::TraitAlias(x) => !x.attrs.is_empty(),
            Item::Type(x) => !x.attrs.is_empty(),
            Item::Union(x) => !x.attrs.is_empty(),
            Item::Use(x) => !x.attrs.is_empty(),
            Item::Verbatim(_) => false,
            _ => unreachable!(),
        }
    }

    fn make_segs(&self, out: &mut MakeSegsState, base_indent: &Alignment) -> SplitGroupIdx {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            Item::Const(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.const_token.span.start());
                    sg.seg(out, "const ");
                    append_whitespace(out, base_indent, &mut sg, x.ident.span().start());
                    sg.seg(out, &x.ident.to_string());
                    append_whitespace(out, base_indent, &mut sg, x.colon_token.span.start());
                    sg.seg(out, ": ");
                    sg.child(x.ty.make_segs(out, base_indent));
                    append_whitespace(out, base_indent, &mut sg, x.eq_token.span.start());
                    append_binary(out, base_indent, &mut sg, " =", x.expr.as_ref());
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            Item::Enum(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    if check_split_brace_threshold(out, x.variants.len()) {
                        sg.initial_split();
                    }
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.enum_token.span.start());
                    sg.seg(out, "enum ");
                    sg.seg(out, &x.ident.to_string());
                    append_generics(out, base_indent, &mut sg, &x.generics);
                    append_bracketed_list_curly(
                        out,
                        base_indent,
                        &mut sg,
                        x.brace_token.span.open().start(),
                        &x.variants,
                        None::<Expr>,
                        x.brace_token.span.close().start(),
                    );
                    sg.build(out)
                },
            ),
            Item::ExternCrate(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.extern_token.span.start());
                    sg.seg(out, "extern crate ");
                    sg.seg(out, &x.ident);
                    if let Some(r) = &x.rename {
                        sg.seg(out, " as ");
                        sg.seg(out, &r.1);
                    }
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    return sg.build(out);
                },
            ),
            Item::Fn(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    sg.child(new_sg_sig(out, base_indent, &x.sig));
                    sg.child(
                        new_sg_block(
                            out,
                            base_indent,
                            x.block.brace_token.span.open().start(),
                            " {",
                            Some(&x.attrs),
                            &x.block.stmts,
                            x.block.brace_token.span.close().start(),
                        ),
                    );
                    sg.reverse_children();
                    sg.build(out)
                },
            ),
            Item::ForeignMod(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);

                    // extern token missing?
                    if let Some(u) = &x.unsafety {
                        append_whitespace(out, base_indent, &mut sg, u.span.start());
                        sg.seg(out, "unsafe ");
                    }
                    append_whitespace(out, base_indent, &mut sg, x.abi.extern_token.span.start());
                    sg.seg(out, "extern ");
                    if let Some(name) = &x.abi.name {
                        append_whitespace(out, base_indent, &mut sg, name.span().start());
                        sg.seg(out, &name.to_token_stream().to_string());
                    }
                    append_bracketed_statement_list(
                        out,
                        base_indent,
                        &mut sg,
                        x.brace_token.span.open().start(),
                        " {",
                        Some(&x.attrs),
                        &x.items,
                        x.brace_token.span.close().start(),
                    );
                    sg.build(out)
                },
            ),
            Item::Impl(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    let mut prefix = String::new();
                    if let Some(d) = x.modifiers.defaultness {
                        append_whitespace(out, base_indent, &mut sg, d.span.start());
                        prefix.push_str("default ");
                    }
                    if let Some(u) = x.unsafety {
                        append_whitespace(out, base_indent, &mut sg, u.span.start());
                        prefix.push_str("unsafe ");
                    }
                    append_whitespace(out, base_indent, &mut sg, x.impl_token.span.start());
                    prefix.push_str("impl");
                    sg.seg(out, &prefix);
                    append_generics_part_a(out, base_indent, &mut sg, &x.generics);
                    sg.seg(out, " ");
                    if let Some((base, _)) = &x.trait_ {
                        if let Some(bang) = &x.modifiers.polarity {
                            append_whitespace(out, base_indent, &mut sg, bang.span.start());
                            sg.seg(out, "!");
                        }
                        sg.child(build_path(out, base_indent, base));
                        sg.seg(out, " for ");
                    }
                    sg.child(x.self_ty.make_segs(out, base_indent));
                    if let Some(wh) = &x.generics.where_clause {
                        sg.child(build_generics_part_b(out, base_indent, wh));
                    }
                    append_bracketed_statement_list(
                        out,
                        base_indent,
                        &mut sg,
                        x.brace_token.span.open().start(),
                        " {",
                        Some(&x.attrs),
                        &x.items,
                        x.brace_token.span.close().start(),
                    );
                    sg.build(out)
                },
            ),
            Item::Macro(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    sg.child(build_path(out, base_indent, &x.mac.path));
                    sg.seg(out, "!");
                    if let Some(n) = &x.ident {
                        sg.seg(out, &format!(" {}", n));
                    }
                    append_macro_bracketed(out, base_indent, &mut sg, &x.mac, x.semi_token.is_some());
                    sg.build(out)
                },
            ),
            Item::Mod(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    if let Some(u) = &x.unsafety {
                        append_whitespace(out, base_indent, &mut sg, u.span.start());
                        sg.seg(out, "unsafe ");
                    }
                    append_whitespace(out, base_indent, &mut sg, x.mod_token.span.start());
                    sg.seg(out, "mod ");
                    sg.seg(out, &x.ident.to_string());
                    if let Some(content) = &x.content {
                        append_bracketed_statement_list(
                            out,
                            base_indent,
                            &mut sg,
                            content.0.span.open().start(),
                            " {",
                            Some(&x.attrs),
                            &content.1,
                            content.0.span.close().start(),
                        );
                    } else {
                        append_whitespace(out, base_indent, &mut sg, x.semi.unwrap().span.start());
                        sg.seg(out, ";");
                    }
                    sg.build(out)
                },
            ),
            Item::Static(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.static_token.span.start());
                    sg.seg(out, "static ");
                    if let StaticMutability::Mut(x) = x.mutability {
                        append_whitespace(out, base_indent, &mut sg, x.span.start());
                        sg.seg(out, "mut ");
                    }
                    append_whitespace(out, base_indent, &mut sg, x.ident.span().start());
                    sg.seg(out, &x.ident.to_string());
                    append_whitespace(out, base_indent, &mut sg, x.colon_token.span.start());
                    sg.seg(out, ": ");
                    sg.child(x.ty.make_segs(out, base_indent));
                    append_binary(out, base_indent, &mut sg, " =", x.expr.as_ref());
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            Item::Struct(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.struct_token.span.start());
                    sg.seg(out, "struct ");
                    sg.seg(out, &x.ident.to_string());
                    append_generics_part_a(out, base_indent, &mut sg, &x.generics);
                    match &x.fields {
                        syn::Fields::Named(s) => {
                            if let Some(wh) = &x.generics.where_clause {
                                sg.child(build_generics_part_b(out, base_indent, wh));
                            }
                            if check_split_brace_threshold(out, s.named.len()) {
                                sg.initial_split();
                            }
                            append_bracketed_list_curly(
                                out,
                                base_indent,
                                &mut sg,
                                s.brace_token.span.open().start(),
                                &s.named,
                                None::<Expr>,
                                s.brace_token.span.close().start(),
                            );
                        },
                        syn::Fields::Unnamed(t) => {
                            append_bracketed_list_common(
                                out,
                                base_indent,
                                &mut sg,
                                t.paren_token.span.open().start(),
                                "(",
                                &t.unnamed,
                                t.paren_token.span.close().start(),
                                ")",
                            );
                            if let Some(wh) = &x.generics.where_clause {
                                sg.child(build_generics_part_b(out, base_indent, wh));
                            }
                            append_whitespace(out, base_indent, &mut sg, x.semi_token.unwrap().span.start());
                            sg.seg(out, ";");
                        },
                        syn::Fields::Unit => {
                            if let Some(wh) = &x.generics.where_clause {
                                sg.child(build_generics_part_b(out, base_indent, wh));
                            }
                            append_whitespace(out, base_indent, &mut sg, x.semi_token.unwrap().span.start());
                            sg.seg(out, ";");
                        },
                    }
                    sg.build(out)
                },
            ),
            Item::Trait(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    let mut prefix = String::new();
                    if let Some(u) = x.unsafety {
                        append_whitespace(out, base_indent, &mut sg, u.span.start());
                        prefix.push_str("unsafe ");
                    }
                    if let Some(a) = x.modifiers.auto_token {
                        append_whitespace(out, base_indent, &mut sg, a.span.start());
                        prefix.push_str("auto ");
                    }
                    append_whitespace(out, base_indent, &mut sg, x.trait_token.span.start());
                    prefix.push_str("trait ");
                    prefix.push_str(&x.ident.to_string());
                    sg.seg(out, &prefix);
                    append_generics_part_a(out, base_indent, &mut sg, &x.generics);
                    if x.colon_token.is_some() {
                        sg.seg(out, ": ");
                        append_inline_list(
                            out,
                            base_indent,
                            &mut sg,
                            " +",
                            &x.supertraits,
                            InlineListSuffix::<Expr>::None,
                        );
                    }
                    if let Some(wh) = &x.generics.where_clause {
                        build_generics_part_b(out, base_indent, wh);
                    }
                    sg.child(
                        new_sg_block(
                            out,
                            base_indent,
                            x.brace_token.span.open().start(),
                            " {",
                            Some(&x.attrs),
                            &x.items,
                            x.brace_token.span.close().start(),
                        ),
                    );
                    sg.build(out)
                },
            ),
            Item::TraitAlias(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.trait_token.span.start());
                    let mut prefix = String::new();
                    prefix.push_str("trait ");
                    prefix.push_str(&x.ident.to_string());
                    sg.seg(out, &prefix);
                    append_generics_part_a(out, base_indent, &mut sg, &x.generics);
                    append_binary(out, base_indent, &mut sg, " =", |out: &mut MakeSegsState, base_indent: &Alignment| {
                        let mut node = new_sg(out);
                        append_inline_list(
                            out,
                            base_indent,
                            &mut node,
                            " +",
                            &x.bounds,
                            InlineListSuffix::<Expr>::None,
                        );
                        node.build(out)
                    });
                    if let Some(wh) = &x.generics.where_clause {
                        sg.child(build_generics_part_b(out, base_indent, wh));
                    }
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            Item::Type(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.type_token.span.start());
                    let mut prefix = String::new();
                    prefix.push_str("type ");
                    prefix.push_str(&x.ident.to_string());
                    sg.seg(out, &prefix);
                    append_generics_part_a(out, base_indent, &mut sg, &x.generics);
                    if matches!(x.where_clause_placement, syn::WhereClausePlacement::Early) {
                        if let Some(wh) = &x.generics.where_clause {
                            sg.child(build_generics_part_b(out, base_indent, wh));
                        }
                    }
                    append_binary(out, base_indent, &mut sg, " =", x.ty.as_ref());
                    if matches!(x.where_clause_placement, syn::WhereClausePlacement::Late) {
                        if let Some(wh) = &x.generics.where_clause {
                            sg.child(build_generics_part_b(out, base_indent, wh));
                        }
                    }
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            Item::Union(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    if check_split_brace_threshold(out, x.fields.named.len()) {
                        sg.initial_split();
                    }
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.union_token.span.start());
                    sg.seg(out, "union ");
                    sg.seg(out, &x.ident.to_string());
                    append_generics(out, base_indent, &mut sg, &x.generics);
                    append_bracketed_list_curly(
                        out,
                        base_indent,
                        &mut sg,
                        x.fields.brace_token.span.open().start(),
                        &x.fields.named,
                        None::<Expr>,
                        x.fields.brace_token.span.close().start(),
                    );
                    sg.build(out)
                },
            ),
            Item::Use(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_vis(out, base_indent, &mut sg, &x.vis);
                    append_whitespace(out, base_indent, &mut sg, x.use_token.span.start());
                    sg.seg(out, "use ");
                    if x.leading_colon.is_some() {
                        sg.seg(out, "::");
                    }
                    sg.child(x.tree.make_segs(out, base_indent));
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            Item::Verbatim(x) => {
                let _in_macro = IncMacroDepth::new(out);
                let mut sg = new_sg(out);
                append_macro_body(out, base_indent, &mut sg, x.clone());
                sg.build(out)
            },
            _ => unreachable!(),
        }
    }
}

impl FormattableStmt for Item {
    fn want_margin(&self) -> (MarginGroup, bool) {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            Item::Const(_) => (MarginGroup::None, false),
            Item::Enum(_) => (MarginGroup::BlockDef, true),
            Item::ExternCrate(_) => (MarginGroup::None, false),
            Item::Fn(_) => (MarginGroup::BlockDef, true),
            Item::ForeignMod(_) => (MarginGroup::BlockDef, true),
            Item::Impl(_) => (MarginGroup::BlockDef, true),
            Item::Macro(_) => (MarginGroup::BlockDef, true),
            Item::Mod(m) => (MarginGroup::BlockDef, m.content.is_some()),
            Item::Static(_) => (MarginGroup::None, false),
            Item::Struct(s) => (MarginGroup::BlockDef, match &s.fields {
                syn::Fields::Named(_) => true,
                syn::Fields::Unnamed(_) => true,
                syn::Fields::Unit => false,
            }),
            Item::Trait(_) => (MarginGroup::BlockDef, true),
            Item::TraitAlias(_) => (MarginGroup::None, false),
            Item::Type(_) => (MarginGroup::None, false),
            Item::Union(_) => (MarginGroup::BlockDef, true),
            Item::Use(_) => (MarginGroup::Import, false),
            Item::Verbatim(_) => (MarginGroup::None, false),
            _ => unreachable!(),
        }
    }
}

impl Formattable for Stmt {
    fn has_attrs(&self) -> bool {
        match self {
            Stmt::Local(l) => !l.attrs.is_empty(),
            Stmt::Item(i) => i.has_attrs(),
            Stmt::Expr(e, _) => e.has_attrs(),
            Stmt::Macro(e) => !e.attrs.is_empty(),
        }
    }

    fn make_segs(&self, out: &mut MakeSegsState, base_indent: &Alignment) -> SplitGroupIdx {
        match self {
            Stmt::Local(l) => new_sg_outer_attrs(
                out,
                base_indent,
                &l.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    append_whitespace(out, base_indent, &mut sg, l.let_token.span.start());
                    sg.seg(out, &format!("{} ", l.let_token.to_token_stream()));
                    sg.child(l.pat.make_segs(out, base_indent));
                    if let Some(init) = &l.init {
                        append_whitespace(out, base_indent, &mut sg, init.eq_token.span.start());
                        append_binary(
                            out,
                            base_indent,
                            &mut sg,
                            &format!(" {}", &init.eq_token.to_token_stream()),
                            |out: &mut MakeSegsState, base_indent: &Alignment| {
                                let mut sg = new_sg(out);
                                sg.child(init.expr.make_segs(out, base_indent));
                                if let Some((t, else_branch)) = &init.diverge {
                                    append_whitespace(out, base_indent, &mut sg, t.span.start());
                                    sg.seg(out, &format!(" {} ", t.to_token_stream()));
                                    sg.child(else_branch.make_segs(out, base_indent));
                                }
                                sg.build(out)
                            },
                        );
                    }
                    append_whitespace(out, base_indent, &mut sg, l.semi_token.span.start());
                    sg.seg(out, &l.semi_token.to_token_stream());
                    sg.build(out)
                },
            ),
            Stmt::Item(i) => i.make_segs(out, base_indent),
            Stmt::Expr(e, semi) => {
                if let Some(semi) = semi {
                    let mut sg = new_sg(out);
                    sg.child(e.make_segs(out, base_indent));
                    append_whitespace(out, base_indent, &mut sg, semi.span.start());
                    sg.seg(out, semi.to_token_stream().to_string());
                    sg.build(out)
                } else {
                    e.make_segs(out, base_indent)
                }
            },
            Stmt::Macro(e) => new_sg_outer_attrs(
                out,
                base_indent,
                &e.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    if let Some(semi) = &e.semi_token {
                        let mut sg = new_sg(out);
                        sg.child(new_sg_macro(out, base_indent, &e.mac, false));
                        append_whitespace(out, base_indent, &mut sg, semi.span.start());
                        sg.seg(out, ";");
                        sg.build(out)
                    } else {
                        new_sg_macro(out, base_indent, &e.mac, false)
                    }
                },
            ),
        }
    }
}

impl FormattableStmt for Stmt {
    fn want_margin(&self) -> (MarginGroup, bool) {
        match self {
            Stmt::Local(_) => (MarginGroup::None, false),
            Stmt::Item(i) => i.want_margin(),
            Stmt::Expr(_, _) => (MarginGroup::None, false),
            Stmt::Macro(_) => (MarginGroup::None, false),
        }
    }
}

impl Formattable for TraitItem {
    fn has_attrs(&self) -> bool {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            TraitItem::Const(x) => !x.attrs.is_empty(),
            TraitItem::Fn(x) => !x.attrs.is_empty(),
            TraitItem::Type(x) => !x.attrs.is_empty(),
            TraitItem::Macro(x) => !x.attrs.is_empty(),
            TraitItem::Verbatim(_) => false,
            _ => unreachable!(),
        }
    }

    fn make_segs(&self, out: &mut MakeSegsState, base_indent: &Alignment) -> SplitGroupIdx {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            TraitItem::Const(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    sg.child({
                        let build_base = |out: &mut MakeSegsState, base_indent: &Alignment| {
                            let mut sg = new_sg(out);
                            append_whitespace(out, base_indent, &mut sg, x.const_token.span.start());
                            let mut prefix = String::new();
                            prefix.push_str(&format!("{} ", x.const_token.to_token_stream()));
                            prefix.push_str(&x.ident.to_string());
                            sg.seg(out, &prefix);
                            append_binary(out, base_indent, &mut sg, ":", &x.ty);
                            sg.build(out)
                        };
                        if let Some(d) = &x.default {
                            new_sg_binary(out, base_indent, |out: &mut MakeSegsState, base_indent: &Alignment| {
                                build_base(out, base_indent)
                            }, d.0.span.start(), " =", &d.1)
                        } else {
                            build_base(out, base_indent)
                        }
                    });
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            TraitItem::Fn(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let mut sg = new_sg(out);
                    sg.child(new_sg_sig(out, base_indent, &x.sig));
                    if let Some(d) = &x.default {
                        sg.child(
                            new_sg_block(
                                out,
                                base_indent,
                                d.brace_token.span.open().start(),
                                " {",
                                Some(&x.attrs),
                                &d.stmts,
                                d.brace_token.span.close().start(),
                            ),
                        );
                        sg.reverse_children();
                        sg.build(out)
                    } else {
                        append_whitespace(out, base_indent, &mut sg, x.semi_token.unwrap().span.start());
                        sg.seg(out, ";");
                        sg.build(out)
                    }
                },
            ),
            TraitItem::Type(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    let build_base = |out: &mut MakeSegsState, base_indent: &Alignment| {
                        let mut sg = new_sg(out);
                        append_whitespace(out, base_indent, &mut sg, x.type_token.span.start());
                        let mut prefix = String::new();
                        prefix.push_str("type ");
                        prefix.push_str(&x.ident.to_string());
                        sg.seg(out, &prefix);
                        append_generics_part_a(out, base_indent, &mut sg, &x.generics);
                        if let Some(c) = &x.colon_token {
                            append_whitespace(out, base_indent, &mut sg, c.span.start());
                            append_binary(
                                out,
                                base_indent,
                                &mut sg,
                                ":",
                                |out: &mut MakeSegsState, base_indent: &Alignment| {
                                    let mut node = new_sg(out);
                                    append_inline_list(
                                        out,
                                        base_indent,
                                        &mut node,
                                        " +",
                                        &x.bounds,
                                        InlineListSuffix::<Expr>::None,
                                    );
                                    node.build(out)
                                },
                            );
                        }
                        sg.build(out)
                    };
                    let mut sg = new_sg(out);
                    sg.child({
                        match &x.default {
                            Some(d) => new_sg_binary(
                                out,
                                base_indent,
                                |out: &mut MakeSegsState, base_indent: &Alignment| {
                                    build_base(out, base_indent)
                                },
                                d.0.span.start(),
                                " =",
                                &d.1,
                            ),
                            None => build_base(out, base_indent),
                        }
                    });
                    if let Some(wh) = &x.generics.where_clause {
                        sg.child(build_generics_part_b(out, base_indent, wh));
                    }
                    append_whitespace(out, base_indent, &mut sg, x.semi_token.span.start());
                    sg.seg(out, ";");
                    sg.build(out)
                },
            ),
            TraitItem::Macro(x) => new_sg_outer_attrs(
                out,
                base_indent,
                &x.attrs,
                || self.span(),
                |out: &mut MakeSegsState, base_indent: &Alignment| {
                    new_sg_macro(out, base_indent, &x.mac, x.semi_token.is_some())
                },
            ),
            TraitItem::Verbatim(x) => {
                let _in_macro = IncMacroDepth::new(out);
                let mut sg = new_sg(out);
                append_macro_body(out, base_indent, &mut sg, x.clone());
                sg.build(out)
            },
            _ => unreachable!(),
        }
    }
}

impl FormattableStmt for TraitItem {
    fn want_margin(&self) -> (MarginGroup, bool) {
        #[deny(clippy::wildcard_enum_match_arm)]
        match self {
            TraitItem::Const(_) => (MarginGroup::None, false),
            TraitItem::Fn(m) => (MarginGroup::BlockDef, m.default.is_some()),
            TraitItem::Type(_) => (MarginGroup::None, false),
            TraitItem::Macro(_) => (MarginGroup::BlockDef, true),
            TraitItem::Verbatim(_) => (MarginGroup::None, false),
            _ => unreachable!(),
        }
    }
}

impl Formattable for UseTree {
    fn has_attrs(&self) -> bool {
        (&self).has_attrs()
    }

    fn make_segs(&self, out: &mut MakeSegsState, base_indent: &Alignment) -> SplitGroupIdx {
        (&self).make_segs(out, base_indent)
    }
}

impl Formattable for Variant {
    fn has_attrs(&self) -> bool {
        !self.attrs.is_empty()
    }

    fn make_segs(&self, out: &mut MakeSegsState, base_indent: &Alignment) -> SplitGroupIdx {
        new_sg_outer_attrs(
            out,
            base_indent,
            &self.attrs,
            || self.span(),
            |out: &mut MakeSegsState, base_indent: &Alignment| {
                let mut sg = new_sg(out);
                append_whitespace(out, base_indent, &mut sg, self.ident.span().start());
                sg.seg(out, &self.ident);
                match &self.fields {
                    syn::Fields::Named(s) => {
                        if check_split_brace_threshold(out, s.named.len()) {
                            sg.initial_split();
                        }
                        append_bracketed_list_curly(
                            out,
                            base_indent,
                            &mut sg,
                            s.brace_token.span.open().start(),
                            &s.named,
                            None::<Expr>,
                            s.brace_token.span.close().start(),
                        );
                    },
                    syn::Fields::Unnamed(t) => {
                        append_bracketed_list_common(
                            out,
                            base_indent,
                            &mut sg,
                            t.paren_token.span.open().start(),
                            "(",
                            &t.unnamed,
                            t.paren_token.span.close().start(),
                            ")",
                        );
                    },
                    syn::Fields::Unit => { },
                }
                if let Some(e) = &self.discriminant {
                    append_binary(out, base_indent, &mut sg, " =", &e.1);
                }
                sg.build(out)
            },
        )
    }
}
