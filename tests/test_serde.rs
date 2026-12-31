#[cfg(feature = "serde")]
use lightningcss::properties::{Property, PropertyId};
#[cfg(feature = "serde")]
use lightningcss::stylesheet::{ParserOptions, StyleSheet};

#[cfg(feature = "serde")]
#[test]
fn test_serde() {
  let code = r#"
    .foo {
      color: red;
    }
  "#;
  let (json, stylesheet) = {
    let stylesheet = StyleSheet::parse(code, ParserOptions::default()).unwrap();
    let json = serde_json::to_string(&stylesheet).unwrap();
    (json, stylesheet)
  };

  let deserialized: StyleSheet = serde_json::from_str(&json).unwrap();
  assert_eq!(&deserialized.rules, &stylesheet.rules);
}

#[cfg(feature = "serde")]
#[test]
fn test_serde_var() {
  let code = r#"
    .foo {
      color: var(--color);
      & .bar {
        background: var(--background, red);
      }
    }

    @layer {
      .baz {
        color: red;
      }
    }
  "#;
  let (json, stylesheet) = {
    let stylesheet = StyleSheet::parse(code, ParserOptions::default()).unwrap();
    let json = serde_json::to_string(&stylesheet).unwrap();
    (json, stylesheet)
  };

  let deserialized: StyleSheet = serde_json::from_str(&json).unwrap();
  assert_eq!(&deserialized.rules, &stylesheet.rules);
}

#[cfg(feature = "serde")]
#[test]
fn test_serde_var_property() {
  let property = Property::parse_string(PropertyId::Color, "var(--color)", ParserOptions::default()).unwrap();
  let json = serde_json::to_string(&property).unwrap();
  let deserialized: Property = serde_json::from_str(&json).unwrap();
  assert_eq!(serde_json::to_string(&deserialized).unwrap(), json);
}

#[cfg(feature = "serde")]
#[test]
fn test_serde_transform_origin() {
  use lightningcss::vendor_prefix::VendorPrefix;

  let (json, property) = {
    let property = Property::parse_string(
      PropertyId::TransformOrigin(VendorPrefix::None),
      "left top 30px",
      ParserOptions::default(),
    )
    .unwrap();
    let json = serde_json::to_string(&property).unwrap();
    (json, property)
  };
  let deserialized: Property = serde_json::from_str(&json).unwrap();
  assert_eq!(deserialized, property);

  // Backwards compatibility: z defaults to 0px when omitted in JSON.
  let legacy_json = r#"{"property":"transform-origin","value":{"x":{"type":"side","side":"left","offset":null},"y":{"type":"side","side":"top","offset":null}},"vendorPrefix":["none"]}"#;
  let legacy: Property = serde_json::from_str(legacy_json).unwrap();
  let expected = Property::parse_string(
    PropertyId::TransformOrigin(VendorPrefix::None),
    "left top",
    ParserOptions::default(),
  )
  .unwrap();
  assert_eq!(legacy, expected);
}
