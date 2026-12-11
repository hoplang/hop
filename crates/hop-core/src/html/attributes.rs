use super::element_kind::HtmlElementKind;

fn is_global_attribute(name: &str) -> bool {
    matches!(
        name,
        "accesskey"
            | "autocapitalize"
            | "autocorrect"
            | "autofocus"
            | "class"
            | "contenteditable"
            | "dir"
            | "draggable"
            | "enterkeyhint"
            | "exportparts"
            | "hidden"
            | "id"
            | "inert"
            | "inputmode"
            | "itemid"
            | "itemprop"
            | "itemref"
            | "itemscope"
            | "itemtype"
            | "lang"
            | "nonce"
            | "part"
            | "popover"
            | "role"
            | "slot"
            | "spellcheck"
            | "style"
            | "tabindex"
            | "title"
            | "translate"
            | "writingsuggestions"
    )
}

fn element_specific_attribute(element: &HtmlElementKind, name: &str) -> bool {
    match element {
        HtmlElementKind::A => matches!(
            name,
            "download"
                | "href"
                | "hreflang"
                | "ping"
                | "referrerpolicy"
                | "rel"
                | "target"
                | "type"
        ),
        HtmlElementKind::Area => matches!(
            name,
            "alt"
                | "coords"
                | "download"
                | "href"
                | "ping"
                | "referrerpolicy"
                | "rel"
                | "shape"
                | "target"
        ),
        HtmlElementKind::Audio => matches!(
            name,
            "autoplay" | "controls" | "crossorigin" | "loop" | "muted" | "preload" | "src"
        ),
        HtmlElementKind::Blockquote => matches!(name, "cite"),
        HtmlElementKind::Button => matches!(
            name,
            "command"
                | "commandfor"
                | "disabled"
                | "form"
                | "formaction"
                | "formenctype"
                | "formmethod"
                | "formnovalidate"
                | "formtarget"
                | "name"
                | "popovertarget"
                | "popovertargetaction"
                | "type"
                | "value"
        ),
        HtmlElementKind::Canvas => matches!(name, "height" | "width"),
        HtmlElementKind::Col => matches!(name, "span"),
        HtmlElementKind::Colgroup => matches!(name, "span"),
        HtmlElementKind::Data => matches!(name, "value"),
        HtmlElementKind::Del => matches!(name, "cite" | "datetime"),
        HtmlElementKind::Details => matches!(name, "name" | "open"),
        HtmlElementKind::Dialog => matches!(name, "closedby" | "open"),
        HtmlElementKind::Fieldset => matches!(name, "disabled" | "form" | "name"),
        HtmlElementKind::Form => matches!(
            name,
            "accept-charset"
                | "action"
                | "autocomplete"
                | "enctype"
                | "method"
                | "name"
                | "novalidate"
                | "rel"
                | "target"
        ),
        HtmlElementKind::Iframe => matches!(
            name,
            "allow"
                | "allowfullscreen"
                | "height"
                | "loading"
                | "name"
                | "referrerpolicy"
                | "sandbox"
                | "src"
                | "width"
        ),
        HtmlElementKind::Img => matches!(
            name,
            "alt"
                | "crossorigin"
                | "decoding"
                | "fetchpriority"
                | "height"
                | "ismap"
                | "loading"
                | "referrerpolicy"
                | "sizes"
                | "src"
                | "srcset"
                | "usemap"
                | "width"
        ),
        HtmlElementKind::Input => matches!(
            name,
            "accept"
                | "alpha"
                | "alt"
                | "autocomplete"
                | "capture"
                | "checked"
                | "colorspace"
                | "dirname"
                | "disabled"
                | "form"
                | "formaction"
                | "formenctype"
                | "formmethod"
                | "formnovalidate"
                | "formtarget"
                | "height"
                | "list"
                | "max"
                | "maxlength"
                | "min"
                | "minlength"
                | "multiple"
                | "name"
                | "pattern"
                | "placeholder"
                | "popovertarget"
                | "popovertargetaction"
                | "readonly"
                | "required"
                | "size"
                | "src"
                | "step"
                | "type"
                | "value"
                | "width"
        ),
        HtmlElementKind::Ins => matches!(name, "cite" | "datetime"),
        HtmlElementKind::Label => matches!(name, "for" | "form"),
        HtmlElementKind::Li => matches!(name, "value"),
        HtmlElementKind::Link => matches!(
            name,
            "as" | "blocking"
                | "color"
                | "crossorigin"
                | "disabled"
                | "fetchpriority"
                | "href"
                | "hreflang"
                | "imagesizes"
                | "imagesrcset"
                | "integrity"
                | "media"
                | "referrerpolicy"
                | "rel"
                | "sizes"
                | "type"
        ),
        HtmlElementKind::Map => matches!(name, "name"),
        HtmlElementKind::Meta => matches!(name, "charset" | "content" | "media" | "name"),
        HtmlElementKind::Meter => {
            matches!(name, "high" | "low" | "max" | "min" | "optimum" | "value")
        }
        HtmlElementKind::Ol => matches!(name, "reversed" | "start" | "type"),
        HtmlElementKind::Optgroup => matches!(name, "disabled" | "label"),
        HtmlElementKind::Option => matches!(name, "disabled" | "label" | "selected" | "value"),
        HtmlElementKind::Output => matches!(name, "for" | "form" | "name"),
        HtmlElementKind::Progress => matches!(name, "max" | "value"),
        HtmlElementKind::Q => matches!(name, "cite"),
        HtmlElementKind::Select => matches!(
            name,
            "autocomplete" | "disabled" | "form" | "multiple" | "name" | "required" | "size"
        ),
        HtmlElementKind::Slot => matches!(name, "name"),
        HtmlElementKind::Source => matches!(
            name,
            "height" | "media" | "sizes" | "src" | "srcset" | "type" | "width"
        ),
        HtmlElementKind::Td => matches!(name, "colspan" | "headers" | "rowspan"),
        HtmlElementKind::Textarea => matches!(
            name,
            "autocomplete"
                | "cols"
                | "dirname"
                | "disabled"
                | "form"
                | "maxlength"
                | "minlength"
                | "name"
                | "placeholder"
                | "readonly"
                | "required"
                | "rows"
                | "wrap"
        ),
        HtmlElementKind::Th => matches!(name, "abbr" | "colspan" | "headers" | "rowspan" | "scope"),
        HtmlElementKind::Time => matches!(name, "datetime"),
        HtmlElementKind::Track => matches!(name, "default" | "kind" | "label" | "src" | "srclang"),
        HtmlElementKind::Video => matches!(
            name,
            "autoplay"
                | "controls"
                | "crossorigin"
                | "height"
                | "loop"
                | "muted"
                | "playsinline"
                | "poster"
                | "preload"
                | "src"
                | "width"
        ),

        HtmlElementKind::Html
        | HtmlElementKind::Head
        | HtmlElementKind::Title
        | HtmlElementKind::Body
        | HtmlElementKind::Address
        | HtmlElementKind::Article
        | HtmlElementKind::Aside
        | HtmlElementKind::Footer
        | HtmlElementKind::Header
        | HtmlElementKind::H1
        | HtmlElementKind::H2
        | HtmlElementKind::H3
        | HtmlElementKind::H4
        | HtmlElementKind::H5
        | HtmlElementKind::H6
        | HtmlElementKind::Hgroup
        | HtmlElementKind::Main
        | HtmlElementKind::Nav
        | HtmlElementKind::Section
        | HtmlElementKind::Search
        | HtmlElementKind::Dd
        | HtmlElementKind::Div
        | HtmlElementKind::Dl
        | HtmlElementKind::Dt
        | HtmlElementKind::Figcaption
        | HtmlElementKind::Figure
        | HtmlElementKind::Hr
        | HtmlElementKind::Menu
        | HtmlElementKind::P
        | HtmlElementKind::Pre
        | HtmlElementKind::Ul
        | HtmlElementKind::Abbr
        | HtmlElementKind::B
        | HtmlElementKind::Bdi
        | HtmlElementKind::Bdo
        | HtmlElementKind::Br
        | HtmlElementKind::Cite
        | HtmlElementKind::Code
        | HtmlElementKind::Dfn
        | HtmlElementKind::Em
        | HtmlElementKind::I
        | HtmlElementKind::Kbd
        | HtmlElementKind::Mark
        | HtmlElementKind::Rp
        | HtmlElementKind::Rt
        | HtmlElementKind::Ruby
        | HtmlElementKind::S
        | HtmlElementKind::Samp
        | HtmlElementKind::Small
        | HtmlElementKind::Span
        | HtmlElementKind::Strong
        | HtmlElementKind::Sub
        | HtmlElementKind::Sup
        | HtmlElementKind::U
        | HtmlElementKind::Var
        | HtmlElementKind::Wbr
        | HtmlElementKind::Picture
        | HtmlElementKind::Caption
        | HtmlElementKind::Table
        | HtmlElementKind::Tbody
        | HtmlElementKind::Tfoot
        | HtmlElementKind::Thead
        | HtmlElementKind::Tr
        | HtmlElementKind::Datalist
        | HtmlElementKind::Legend
        | HtmlElementKind::Summary => false,

        HtmlElementKind::Template => matches!(
            name,
            "shadowrootclonable"
                | "shadowrootcustomelementregistry"
                | "shadowrootdelegatesfocus"
                | "shadowrootmode"
                | "shadowrootserializable"
        ),

        HtmlElementKind::Svg => matches!(
            name,
            "height" | "preserveaspectratio" | "viewbox" | "width" | "x" | "xmlns" | "y"
        ),
        HtmlElementKind::Path => matches!(name, "d" | "pathlength"),
        HtmlElementKind::Circle => matches!(name, "cx" | "cy" | "pathlength" | "r"),
        HtmlElementKind::Ellipse => matches!(name, "cx" | "cy" | "pathlength" | "rx" | "ry"),
        HtmlElementKind::Rect => matches!(
            name,
            "height" | "pathlength" | "rx" | "ry" | "width" | "x" | "y"
        ),
        HtmlElementKind::Line => matches!(name, "pathlength" | "x1" | "x2" | "y1" | "y2"),
        HtmlElementKind::Polygon | HtmlElementKind::Polyline => {
            matches!(name, "pathlength" | "points")
        }
        HtmlElementKind::Use => matches!(name, "height" | "href" | "width" | "x" | "y"),
        HtmlElementKind::Symbol => matches!(
            name,
            "height" | "preserveaspectratio" | "refx" | "refy" | "viewbox" | "width" | "x" | "y"
        ),
        HtmlElementKind::Marker => matches!(
            name,
            "markerheight"
                | "markerunits"
                | "markerwidth"
                | "orient"
                | "preserveaspectratio"
                | "refx"
                | "refy"
                | "viewbox"
        ),
        HtmlElementKind::Mask => matches!(
            name,
            "height" | "maskcontentunits" | "maskunits" | "width" | "x" | "y"
        ),
        HtmlElementKind::Pattern => matches!(
            name,
            "height"
                | "href"
                | "patterncontentunits"
                | "patterntransform"
                | "patternunits"
                | "preserveaspectratio"
                | "viewbox"
                | "width"
                | "x"
                | "y"
        ),
        HtmlElementKind::Text | HtmlElementKind::Tspan => matches!(
            name,
            "dx" | "dy" | "lengthadjust" | "rotate" | "textlength" | "x" | "y"
        ),
        HtmlElementKind::Image => matches!(
            name,
            "crossorigin" | "height" | "href" | "preserveaspectratio" | "width" | "x" | "y"
        ),
        HtmlElementKind::G
        | HtmlElementKind::Defs
        | HtmlElementKind::Desc
        | HtmlElementKind::Metadata => false,
    }
}

fn is_svg_global_attribute(name: &str) -> bool {
    matches!(
        name,
        "alignment-baseline"
            | "autofocus"
            | "baseline-shift"
            | "class"
            | "clip-path"
            | "clip-rule"
            | "color"
            | "color-interpolation"
            | "cursor"
            | "direction"
            | "display"
            | "dominant-baseline"
            | "fill"
            | "fill-opacity"
            | "fill-rule"
            | "filter"
            | "font-family"
            | "font-size"
            | "font-size-adjust"
            | "font-stretch"
            | "font-style"
            | "font-variant"
            | "font-weight"
            | "id"
            | "image-rendering"
            | "lang"
            | "letter-spacing"
            | "marker-end"
            | "marker-mid"
            | "marker-start"
            | "mask"
            | "mask-type"
            | "opacity"
            | "overflow"
            | "paint-order"
            | "pointer-events"
            | "role"
            | "shape-rendering"
            | "stroke"
            | "stroke-dasharray"
            | "stroke-dashoffset"
            | "stroke-linecap"
            | "stroke-linejoin"
            | "stroke-miterlimit"
            | "stroke-opacity"
            | "stroke-width"
            | "style"
            | "tabindex"
            | "text-anchor"
            | "text-decoration"
            | "text-overflow"
            | "text-rendering"
            | "transform"
            | "transform-origin"
            | "unicode-bidi"
            | "vector-effect"
            | "visibility"
            | "white-space"
            | "word-spacing"
            | "writing-mode"
    )
}

impl HtmlElementKind {
    pub fn accepts_attribute(&self, name: &str) -> bool {
        let name = name.to_ascii_lowercase();
        if name == "on:click" {
            return true;
        }
        if name == "on:input" {
            return matches!(self, HtmlElementKind::Input);
        }
        if name.starts_with("on") {
            return false;
        }
        if name.starts_with("data-") || name.starts_with("aria-") {
            return true;
        }
        if self.is_svg() {
            return is_svg_global_attribute(&name) || element_specific_attribute(self, &name);
        }
        is_global_attribute(&name) || element_specific_attribute(self, &name)
    }

    pub fn dom_attribute_name(&self, name: &str) -> String {
        let name = name.to_ascii_lowercase();
        if !self.is_svg() {
            return name;
        }
        match name.as_str() {
            "lengthadjust" => "lengthAdjust",
            "markerheight" => "markerHeight",
            "markerunits" => "markerUnits",
            "markerwidth" => "markerWidth",
            "maskcontentunits" => "maskContentUnits",
            "maskunits" => "maskUnits",
            "pathlength" => "pathLength",
            "patterncontentunits" => "patternContentUnits",
            "patterntransform" => "patternTransform",
            "patternunits" => "patternUnits",
            "preserveaspectratio" => "preserveAspectRatio",
            "refx" => "refX",
            "refy" => "refY",
            "textlength" => "textLength",
            "viewbox" => "viewBox",
            _ => return name,
        }
        .to_string()
    }

    pub fn is_url_attribute(&self, name: &str) -> bool {
        let name = name.to_ascii_lowercase();
        match self {
            _ if self.is_svg() => name == "href",
            HtmlElementKind::A | HtmlElementKind::Area | HtmlElementKind::Link => name == "href",
            HtmlElementKind::Iframe => name == "src",
            HtmlElementKind::Form => name == "action",
            HtmlElementKind::Button | HtmlElementKind::Input => name == "formaction",
            _ => false,
        }
    }

    pub fn is_boolean_attribute(&self, name: &str) -> bool {
        let name = name.to_ascii_lowercase();
        if name == "autofocus" {
            return true;
        }
        if self.is_svg() {
            return false;
        }
        if matches!(name.as_str(), "inert" | "itemscope") {
            return true;
        }
        match self {
            HtmlElementKind::Audio => {
                matches!(name.as_str(), "autoplay" | "controls" | "loop" | "muted")
            }
            HtmlElementKind::Button => matches!(name.as_str(), "disabled" | "formnovalidate"),
            HtmlElementKind::Details | HtmlElementKind::Dialog => name == "open",
            HtmlElementKind::Fieldset | HtmlElementKind::Link | HtmlElementKind::Optgroup => {
                name == "disabled"
            }
            HtmlElementKind::Form => name == "novalidate",
            HtmlElementKind::Iframe => name == "allowfullscreen",
            HtmlElementKind::Img => name == "ismap",
            HtmlElementKind::Input => matches!(
                name.as_str(),
                "alpha"
                    | "checked"
                    | "disabled"
                    | "formnovalidate"
                    | "multiple"
                    | "readonly"
                    | "required"
            ),
            HtmlElementKind::Ol => name == "reversed",
            HtmlElementKind::Option => matches!(name.as_str(), "disabled" | "selected"),
            HtmlElementKind::Select => {
                matches!(name.as_str(), "disabled" | "multiple" | "required")
            }
            HtmlElementKind::Template => matches!(
                name.as_str(),
                "shadowrootclonable"
                    | "shadowrootcustomelementregistry"
                    | "shadowrootdelegatesfocus"
                    | "shadowrootserializable"
            ),
            HtmlElementKind::Textarea => {
                matches!(name.as_str(), "disabled" | "readonly" | "required")
            }
            HtmlElementKind::Track => name == "default",
            HtmlElementKind::Video => matches!(
                name.as_str(),
                "autoplay" | "controls" | "loop" | "muted" | "playsinline"
            ),
            _ => false,
        }
    }
}
