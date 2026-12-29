#![allow(non_snake_case)]
use super::{Property, PropertyId};
use crate::context::PropertyHandlerContext;
use crate::declaration::DeclarationList;
use crate::prefixes::Feature;
use crate::traits::{FallbackValues, IsCompatible, PropertyHandler};
use crate::vendor_prefix::VendorPrefix;

macro_rules! define_prefixes {
  (
    $( $name: ident, )+
  ) => {
    #[derive(Default)]
    pub(crate) struct PrefixHandler {
      $(
        $name: Option<usize>,
      )+
    }

    impl<'i> PropertyHandler<'i> for PrefixHandler {
      fn handle_property(&mut self, property: &Property<'i>, dest: &mut DeclarationList<'i>, context: &mut PropertyHandlerContext) -> bool {
        match property {
          $(
            Property::$name(val, prefix) => {
              let new_prefixes = context.targets.prefixes(*prefix, Feature::$name);
              if let Some(i) = self.$name {
                if let Some(Property::$name(cur, prefixes)) = dest.get_mut(i) {
                  // If the value is the same, update the prefix.
                  if val == cur {
                    *prefixes |= *prefix;
                    *prefixes = context.targets.prefixes(*prefixes, Feature::$name);
                    return true;
                  }

                  // Otherwise, only overwrite prefixes covered by the new declaration.
                  let remaining = *prefixes - new_prefixes;
                  if remaining.is_empty() {
                    *cur = val.clone();
                    *prefixes = new_prefixes;
                    return true;
                  }

                  *prefixes = remaining;
                }
              }

              // Store the index of the property, so we can update it later.
              self.$name = Some(dest.len());
              dest.push(Property::$name(val.clone(), new_prefixes))
            }
          )+
          _ => return false
        }

        true
      }

      fn finalize(&mut self, _: &mut DeclarationList, _: &mut PropertyHandlerContext) {
        $(
          self.$name = None;
        )+
      }
    }
  };
}

define_prefixes! {
  TransformOrigin,
  TransformStyle,
  BackfaceVisibility,
  Perspective,
  PerspectiveOrigin,
  BoxSizing,
  TabSize,
  Hyphens,
  TextAlignLast,
  TextDecorationSkipInk,
  TextOverflow,
  UserSelect,
  Appearance,
  ClipPath,
  BoxDecorationBreak,
  TextSizeAdjust,
  PrintColorAdjust,
}

struct FallbackEntry {
  index: Option<usize>,
  fallback_start: usize,
  generated_fallbacks: bool,
  seen_prefixes: VendorPrefix,
}

impl Default for FallbackEntry {
  fn default() -> Self {
    Self {
      index: None,
      fallback_start: 0,
      generated_fallbacks: false,
      seen_prefixes: VendorPrefix::empty(),
    }
  }
}

macro_rules! define_fallbacks {
  (
    $( $name: ident$(($p: ident))?, )+
  ) => {
    pastey::paste! {
      #[derive(Default)]
      pub(crate) struct FallbackHandler {
        $(
          [<$name:snake>]: FallbackEntry
        ),+
      }
    }

    impl<'i> PropertyHandler<'i> for FallbackHandler {
      fn handle_property(&mut self, property: &Property<'i>, dest: &mut DeclarationList<'i>, context: &mut PropertyHandlerContext<'i, '_>) -> bool {
        // `caret` sets `caret-color`, `caret-animation` and `caret-shape`, so they must keep their
        // source order. Seeing one forgets the slot of the other, so a later declaration of it is
        // appended instead of written back ahead of the one in between.
        match property {
          Property::Caret(..) => self.caret_color = FallbackEntry::default(),
          Property::CaretColor(..) | Property::CaretAnimation(..) | Property::CaretShape(..) => {
            self.caret = FallbackEntry::default()
          }
          Property::Unparsed(val) => match val.property_id {
            PropertyId::Caret => self.caret_color = FallbackEntry::default(),
            PropertyId::CaretColor | PropertyId::CaretAnimation | PropertyId::CaretShape => {
              self.caret = FallbackEntry::default()
            }
            _ => {}
          },
          _ => {}
        }

        let (property, entry, fallback_start, generated_fallbacks) = match property {
          $(
            Property::$name(val $(, mut $p)?) => {
              let entry = pastey::paste! { &mut self.[<$name:snake>] };
              let mut val = val.clone();
              let fallback_start = dest.len();
              let mut generated_fallbacks = false;
              $(
                $p = context.targets.prefixes($p, Feature::$name);
                if let Some(i) = entry.index {
                  if let Some(Property::$name(cur, prefixes)) = dest.get_mut(i) {
                    let same_val = *cur == val
                      || (entry.generated_fallbacks && {
                        let mut converted = val.clone();
                        converted.get_fallbacks(context.targets);
                        *cur == converted
                      });
                    if same_val {
                      *prefixes |= $p;
                      let merged = context.targets.prefixes(*prefixes, Feature::$name);
                      let has_emitted_fallbacks = entry.fallback_start < i;
                      *prefixes = if has_emitted_fallbacks && merged.contains(VendorPrefix::None) {
                        VendorPrefix::None
                      } else {
                        merged
                      };
                      if has_emitted_fallbacks {
                        // Keep generated fallbacks in sync with the merged prefixes.
                        for decl in &mut dest[entry.fallback_start..i] {
                          if let Property::$name(_, p) = decl {
                            *p = merged;
                          }
                        }
                      }
                      entry.seen_prefixes |= merged;
                      return true;
                    }
                  }
                }
              )?
              let needs_fallbacks = entry.index.is_none() $(|| !entry.seen_prefixes.contains($p))?;
              let mut has_fallbacks = false;
              if needs_fallbacks {
                let fallbacks = val.get_fallbacks(context.targets);
                generated_fallbacks = true;
                has_fallbacks = !fallbacks.is_empty();
                for fallback in fallbacks {
                  dest.push(Property::$name(fallback $(, $p)?))
                }

                $(
                  entry.seen_prefixes |= $p;
                  if has_fallbacks && $p.contains(VendorPrefix::None) {
                    $p = VendorPrefix::None;
                  }
                )?
                if has_fallbacks {
                  entry.index = None;
                }
              }
              if !has_fallbacks
                && entry.index.is_some()
                && matches!(context.targets.browsers, Some(targets) if !val.is_compatible(targets))
              {
                // Keep the previous declaration as a fallback.
                entry.index = None;
              }
              (Property::$name(val $(, $p)?), entry, fallback_start, generated_fallbacks)
            }
          )+
          Property::Unparsed(val) => {
            let (mut unparsed, entry) = match val.property_id {
              $(
                PropertyId::$name$(($p))? => {
                  macro_rules! get_prefixed {
                    ($vp: ident) => {
                      if $vp.contains(VendorPrefix::None) {
                        val.get_prefixed(context.targets, Feature::$name)
                      } else {
                        val.clone()
                      }
                    };
                    () => {
                      val.clone()
                    };
                  }

                  let val = get_prefixed!($($p)?);
                  (val, pastey::paste! { &mut self.[<$name:snake>] })
                }
              )+
              _ => return false
            };

            context.add_unparsed_fallbacks(&mut unparsed);
            (Property::Unparsed(unparsed), entry, dest.len(), false)
          }
          _ => return false
        };

        entry.seen_prefixes |= property.property_id().prefix();
        if let Some(i) = entry.index {
          let previous = &mut dest[i];
          let remaining = previous.property_id().prefix() - property.property_id().prefix();
          if remaining.is_empty() {
            *previous = property;
            entry.fallback_start = i;
            entry.generated_fallbacks = generated_fallbacks;
            return true;
          }

          // Keep the previous value for prefixes the new declaration does not override.
          match previous {
            $( $( Property::$name(_, $p) => *$p = remaining, )? )+
            Property::Unparsed(val) => val.property_id = val.property_id.with_prefix(remaining),
            _ => unreachable!(),
          }
        }

        entry.index = Some(dest.len());
        entry.fallback_start = fallback_start;
        entry.generated_fallbacks = generated_fallbacks;
        dest.push(property);
        true
      }

      fn finalize(&mut self, _: &mut DeclarationList, _: &mut PropertyHandlerContext) {
        $(
          pastey::paste! { self.[<$name:snake>] = FallbackEntry::default() };
        )+
      }
    }
  };
}

define_fallbacks! {
  Color,
  TextShadow,
  Filter(prefix),
  BackdropFilter(prefix),
  Fill,
  Stroke,
  CaretColor,
  Caret,
}
