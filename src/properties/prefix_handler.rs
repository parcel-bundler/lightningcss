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
              if let Some(i) = self.$name {
                if let Some(decl) = dest.get_mut(i) {
                  if let Property::$name(cur, prefixes) = decl {
                    // If the value is the same, update the prefix.
                    // If the prefix is the same, then update the value.
                    if val == cur || prefixes.contains(*prefix) {
                      *cur = val.clone();
                      *prefixes |= *prefix;
                      *prefixes = context.targets.prefixes(*prefixes, Feature::$name);
                      return true
                    }
                  }
                }
              }

              // Update the prefixes based on the targets.
              let prefixes = context.targets.prefixes(*prefix, Feature::$name);

              // Store the index of the property, so we can update it later.
              self.$name = Some(dest.len());
              dest.push(Property::$name(val.clone(), prefixes))
            }
          )+
          // The value could not be parsed, e.g. because it contains `var()`.
          Property::Unparsed(val) => match val.property_id {
            $(
              PropertyId::$name(prefix) => {
                if let Some(i) = self.$name {
                  if let Some(Property::Unparsed(cur)) = dest.get_mut(i) {
                    // If the value is the same, update the prefix. The index can be from an
                    // earlier rule, and then belong to another property in this one.
                    if matches!(cur.property_id, PropertyId::$name(_)) && val.value == cur.value {
                      let prefixes = cur.property_id.prefix() | prefix;
                      cur.property_id = PropertyId::$name(context.targets.prefixes(prefixes, Feature::$name));
                      return true
                    }
                  }
                }

                let prefixes = context.targets.prefixes(prefix, Feature::$name);
                self.$name = Some(dest.len());
                dest.push(Property::Unparsed(val.with_property_id(PropertyId::$name(prefixes))))
              }
            )+
            _ => return false
          }
          _ => return false
        }

        true
      }

      fn finalize(&mut self, _: &mut DeclarationList, _: &mut PropertyHandlerContext) {}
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

macro_rules! define_fallbacks {
  (
    $( $name: ident$(($p: ident))?, )+
  ) => {
    pastey::paste! {
      #[derive(Default)]
      pub(crate) struct FallbackHandler {
        $(
          [<$name:snake>]: Option<usize>
        ),+
      }
    }

    impl<'i> PropertyHandler<'i> for FallbackHandler {
      fn handle_property(&mut self, property: &Property<'i>, dest: &mut DeclarationList<'i>, context: &mut PropertyHandlerContext<'i, '_>) -> bool {
        // `caret` sets `caret-color`, `caret-animation` and `caret-shape`, so they must keep their
        // source order. Seeing one forgets the slot of the other, so a later declaration of it is
        // appended instead of written back ahead of the one in between.
        match property {
          Property::Caret(..) => self.caret_color = None,
          Property::CaretColor(..) | Property::CaretAnimation(..) | Property::CaretShape(..) => self.caret = None,
          Property::Unparsed(val) => match val.property_id {
            PropertyId::Caret => self.caret_color = None,
            PropertyId::CaretColor | PropertyId::CaretAnimation | PropertyId::CaretShape => self.caret = None,
            _ => {}
          },
          _ => {}
        }

        let (property, index) = match property {
          $(
            Property::$name(val $(, mut $p)?) => {
              let index = pastey::paste! { &mut self.[<$name:snake>] };
              let mut val = val.clone();
              $(
                $p = context.targets.prefixes($p, Feature::$name);
                if let Some(i) = *index {
                  if let Some(Property::$name(cur, prefixes)) = dest.get_mut(i) {
                    if *cur == val {
                      *prefixes |= $p;
                      *prefixes = context.targets.prefixes(*prefixes, Feature::$name);
                      return true;
                    }
                  }
                }
              )?
              if index.is_none() {
                let fallbacks = val.get_fallbacks(context.targets);
                #[allow(unused_variables)]
                let has_fallbacks = !fallbacks.is_empty();
                for fallback in fallbacks {
                  dest.push(Property::$name(fallback $(, $p)?))
                }

                $(
                  if has_fallbacks && $p.contains(VendorPrefix::None) {
                    $p = VendorPrefix::None;
                  }
                )?
              } else if matches!(context.targets.browsers, Some(targets) if !val.is_compatible(targets)) {
                // Keep the previous declaration as a fallback.
                *index = None;
              }
              (Property::$name(val $(, $p)?), index)
            }
          )+
          Property::Unparsed(val) => {
            let (mut unparsed, index) = match val.property_id {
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
            (Property::Unparsed(unparsed), index)
          }
          _ => return false
        };

        if let Some(i) = *index {
          let previous = &mut dest[i];
          let remaining = previous.property_id().prefix() - property.property_id().prefix();
          if remaining.is_empty() {
            *previous = property;
            return true;
          }

          // Keep the previous value for prefixes the new declaration does not override.
          match previous {
            $( $( Property::$name(_, $p) => *$p = remaining, )? )+
            Property::Unparsed(val) => val.property_id = val.property_id.with_prefix(remaining),
            _ => unreachable!(),
          }
        }

        *index = Some(dest.len());
        dest.push(property);
        true
      }

      fn finalize(&mut self, _: &mut DeclarationList, _: &mut PropertyHandlerContext) {
        $(
          pastey::paste! { self.[<$name:snake>] = None };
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
