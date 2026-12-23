#![cfg(all(feature = "bundler", feature = "sourcemap"))]

use lightningcss::{
  bundler::{Bundler, ResolveResult, SourceProvider},
  stylesheet::{ParserOptions, PrinterOptions, StyleSheet},
};
use parcel_sourcemap::SourceMap;
use std::{io, path::Path};

struct SingleFile(&'static str);

impl SourceProvider for SingleFile {
  type Error = io::Error;

  fn read<'a>(&'a self, file: &Path) -> Result<&'a str, Self::Error> {
    if file == Path::new("/entry.css") {
      Ok(self.0)
    } else {
      Err(io::ErrorKind::NotFound.into())
    }
  }

  fn resolve(&self, _: &str, _: &Path) -> Result<ResolveResult, Self::Error> {
    Err(io::ErrorKind::NotFound.into())
  }
}

fn assert_bundled_source(css: &'static str) {
  let fs = SingleFile(css);
  let mut map = SourceMap::new("/");
  let existing_index = map.add_source("/existing.css");
  map.set_source_content(existing_index as usize, ".existing {}").unwrap();

  let mut bundler = Bundler::new(&fs, Some(&mut map), ParserOptions::default());
  let stylesheet = bundler.bundle(Path::new("/entry.css")).unwrap();
  stylesheet
    .to_css(PrinterOptions {
      source_map: Some(&mut map),
      ..PrinterOptions::default()
    })
    .unwrap();

  let source_index = map.find_closest_mapping(0, 0).unwrap().original.unwrap().source;
  assert_ne!(source_index, existing_index);
  assert_eq!(map.get_source(source_index).unwrap(), "entry.css");
  assert_eq!(map.get_source_content(source_index).unwrap(), css);
  assert_eq!(map.get_source_content(existing_index).unwrap(), ".existing {}");
}

#[test]
fn uses_the_output_maps_source_index() {
  assert_bundled_source(".entry { color: red }");
}

#[test]
fn registers_css_when_the_inline_map_is_unreadable() {
  assert_bundled_source(".entry { color: red }\n/*# sourceMappingURL=data:application/json,not-a-map */");
}

#[test]
fn resolves_source_indices_against_the_print_source_map() {
  let css = ".entry { color: red }";
  let fs = SingleFile(css);

  let mut bundle_map = SourceMap::new("/");
  let existing_index = bundle_map.add_source("/existing.css");
  bundle_map.set_source_content(existing_index as usize, ".existing {}").unwrap();

  let mut bundler = Bundler::new(&fs, Some(&mut bundle_map), ParserOptions::default());
  let stylesheet = bundler.bundle(Path::new("/entry.css")).unwrap();

  let mut print_map = SourceMap::new("/");
  let entry_index = print_map.add_source("/entry.css");
  print_map.set_source_content(entry_index as usize, css).unwrap();
  let print_only_index = print_map.add_source("/print-only.css");
  print_map
    .set_source_content(print_only_index as usize, ".print-only {}")
    .unwrap();

  stylesheet
    .to_css(PrinterOptions {
      source_map: Some(&mut print_map),
      ..PrinterOptions::default()
    })
    .unwrap();

  let source_index = print_map.find_closest_mapping(0, 0).unwrap().original.unwrap().source;
  assert_eq!(source_index, entry_index);
  assert_ne!(source_index, print_only_index);
  assert_eq!(print_map.get_source(source_index).unwrap(), "entry.css");
}

#[test]
fn respects_mutated_source_map_urls_after_bundling() {
  let css = ".entry { color: red }";
  let fs = SingleFile(css);

  let mut map = SourceMap::new("/");
  let mut bundler = Bundler::new(&fs, Some(&mut map), ParserOptions::default());
  let mut stylesheet = bundler.bundle(Path::new("/entry.css")).unwrap();

  let mut edited_map = SourceMap::new("/");
  let edited_source = edited_map.add_source("/edited.scss");
  edited_map
    .set_source_content(edited_source as usize, ".edited { color: red }")
    .unwrap();
  edited_map.add_mapping(
    0,
    0,
    Some(parcel_sourcemap::OriginalLocation {
      original_line: 0,
      original_column: 0,
      source: edited_source,
      name: None,
    }),
  );
  stylesheet.source_map_urls[0] = Some(edited_map.to_data_url(None).unwrap());

  stylesheet
    .to_css(PrinterOptions {
      source_map: Some(&mut map),
      ..PrinterOptions::default()
    })
    .unwrap();

  let source_index = map.find_closest_mapping(0, 0).unwrap().original.unwrap().source;
  assert_eq!(map.get_source(source_index).unwrap(), "edited.scss");
}

#[test]
fn preserves_explicit_source_index_for_direct_parse() {
  let stylesheet = StyleSheet::parse(
    ".entry { color: red }",
    ParserOptions {
      filename: "/temporary.css".into(),
      source_index: 0,
      ..ParserOptions::default()
    },
  )
  .unwrap();

  let mut map = SourceMap::new("/");
  let explicit_index = map.add_source("/other.css");
  let filename_index = map.add_source("/temporary.css");
  assert_eq!(explicit_index, 0);
  assert_eq!(filename_index, 1);

  stylesheet
    .to_css(PrinterOptions {
      source_map: Some(&mut map),
      ..PrinterOptions::default()
    })
    .unwrap();

  let source_index = map.find_closest_mapping(0, 0).unwrap().original.unwrap().source;
  assert_eq!(source_index, explicit_index);
}

#[test]
fn registers_source_when_inline_map_is_removed_before_printing() {
  let mut inline_map = SourceMap::new("/");
  let scss_source = inline_map.add_source("/entry.scss");
  inline_map
    .set_source_content(scss_source as usize, ".entry { color: red }")
    .unwrap();
  inline_map.add_mapping(
    0,
    0,
    Some(parcel_sourcemap::OriginalLocation {
      original_line: 0,
      original_column: 0,
      source: scss_source,
      name: None,
    }),
  );
  let data_url = inline_map.to_data_url(None).unwrap().replacen("data:", "DATA:", 1);
  let css: &'static str = Box::leak(format!(".entry {{ color: red }}\n/*# sourceMappingURL={data_url} */").into_boxed_str());
  let fs = SingleFile(css);

  let mut map = SourceMap::new("/");
  let mut bundler = Bundler::new(&fs, Some(&mut map), ParserOptions::default());
  let mut stylesheet = bundler.bundle(Path::new("/entry.css")).unwrap();
  assert!(map.get_sources().is_empty());

  stylesheet.source_map_urls[0] = None;
  stylesheet
    .to_css(PrinterOptions {
      source_map: Some(&mut map),
      ..PrinterOptions::default()
    })
    .unwrap();

  let source_index = map.find_closest_mapping(0, 0).unwrap().original.unwrap().source;
  assert_eq!(map.get_source(source_index).unwrap(), "entry.css");
  assert_eq!(map.get_source_content(source_index).unwrap(), css);
}

#[cfg(feature = "serde")]
#[test]
fn preserves_source_index_remapping_after_serde_roundtrip() {
  let css = ".entry { color: red }";
  let fs = SingleFile(css);

  let mut map = SourceMap::new("/");
  let existing_index = map.add_source("/existing.css");
  map.set_source_content(existing_index as usize, ".existing {}").unwrap();

  let mut bundler = Bundler::new(&fs, Some(&mut map), ParserOptions::default());
  let stylesheet = bundler.bundle(Path::new("/entry.css")).unwrap();

  let serialized = serde_json::to_string(&stylesheet).unwrap();
  let deserialized: StyleSheet = serde_json::from_str(&serialized).unwrap();

  deserialized
    .to_css(PrinterOptions {
      source_map: Some(&mut map),
      ..PrinterOptions::default()
    })
    .unwrap();

  let source_index = map.find_closest_mapping(0, 0).unwrap().original.unwrap().source;
  assert_ne!(source_index, existing_index);
  assert_eq!(map.get_source(source_index).unwrap(), "entry.css");
}

#[test]
fn preserves_explicit_source_index_for_stylesheet_new() {
  let parsed = StyleSheet::parse(
    ".entry { color: red }",
    ParserOptions {
      filename: "/temporary.css".into(),
      source_index: 0,
      ..ParserOptions::default()
    },
  )
  .unwrap();
  let stylesheet = StyleSheet::new(vec!["/temporary.css".into()], parsed.rules, ParserOptions::default());

  let mut map = SourceMap::new("/");
  let explicit_index = map.add_source("/other.css");
  let filename_index = map.add_source("/temporary.css");
  assert_eq!(explicit_index, 0);
  assert_eq!(filename_index, 1);

  stylesheet
    .to_css(PrinterOptions {
      source_map: Some(&mut map),
      ..PrinterOptions::default()
    })
    .unwrap();

  let source_index = map.find_closest_mapping(0, 0).unwrap().original.unwrap().source;
  assert_eq!(source_index, explicit_index);
}

#[cfg(feature = "serde")]
#[test]
fn preserves_explicit_source_index_after_serde_roundtrip() {
  let stylesheet = StyleSheet::parse(
    ".entry { color: red }",
    ParserOptions {
      filename: "/temporary.css".into(),
      source_index: 0,
      ..ParserOptions::default()
    },
  )
  .unwrap();

  let serialized = serde_json::to_string(&stylesheet).unwrap();
  let deserialized: StyleSheet = serde_json::from_str(&serialized).unwrap();

  let mut map = SourceMap::new("/");
  let explicit_index = map.add_source("/other.css");
  let filename_index = map.add_source("/temporary.css");
  assert_eq!(explicit_index, 0);
  assert_eq!(filename_index, 1);

  deserialized
    .to_css(PrinterOptions {
      source_map: Some(&mut map),
      ..PrinterOptions::default()
    })
    .unwrap();

  let source_index = map.find_closest_mapping(0, 0).unwrap().original.unwrap().source;
  assert_eq!(source_index, explicit_index);
}
