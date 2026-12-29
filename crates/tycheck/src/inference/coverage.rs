//! What a `match`'s cases leave uncovered, looking inside fields: after
//! `Result::Err(FileError::NotFound { .. })`, what's left of a `Result::Err` is
//! one whose `error` is any other `FileError`.

use super::*;
use crate::typed_hir::TypeTest;

/// Values a `match` hasn't covered yet: those of any of `atoms`.
#[derive(Debug, Clone, Default, PartialEq)]
pub(super) struct Space {
  atoms: Vec<Atom>,
}

/// Values of one type (a single member, never a union) whose listed fields are limited
/// to their spaces; a field not listed can be anything its type allows.
#[derive(Debug, Clone, PartialEq)]
struct Atom {
  ty: Ty,
  fields: Vec<(String, Space)>,
}

/// What a case requires of a value: a test of the value itself, and of its fields.
#[derive(Debug, Clone, Default)]
pub(super) struct PatNode {
  test: Option<PartTest>,
  fields: Vec<(String, PatNode)>,
}

/// A test in a pattern: one of these types, or equal to one of some literal values.
#[derive(Debug, Clone)]
pub(super) enum PartTest {
  Types(Vec<TypeTest>),
  Literals(Vec<Ty>),
}

impl PatNode {
  /// The node for the part at `path` (field names from the value), made if needed.
  fn at(&mut self, path: &[String]) -> &mut PatNode {
    let Some((first, rest)) = path.split_first() else {
      return self;
    };
    let i = match self.fields.iter().position(|(n, _)| n == first) {
      Some(i) => i,
      None => {
        self.fields.push((first.clone(), PatNode::default()));
        self.fields.len() - 1
      }
    };
    self.fields[i].1.at(rest)
  }

  /// Whether the pattern tests any part of the value (not just the value).
  pub(super) fn has_parts(&self) -> bool {
    !self.fields.is_empty()
  }

  /// Requires the part at `path` to pass `test` too.
  pub(super) fn require(&mut self, path: &[String], test: PartTest) {
    let node = self.at(path);
    node.test = Some(match (node.test.take(), test) {
      // Two type tests on one part: it must pass both (any of each's types).
      (Some(PartTest::Types(a)), PartTest::Types(b)) => {
        PartTest::Types(a.into_iter().filter(|t| b.contains(t)).collect())
      }
      (_, test) => test,
    });
  }
}

/// More atoms than this and fields stop being followed (what's left is overstated, so a
/// `match` may need a case it doesn't, but never misses one it does).
const MAX_ATOMS: usize = 256;

impl Space {
  pub(super) fn is_empty(&self) -> bool {
    self.atoms.is_empty()
  }
}

impl TyCheck {
  /// Every value of `ty`.
  pub(super) fn space_of(ty: &Ty) -> Space {
    Space {
      atoms: ty
        .members()
        .into_iter()
        .map(|ty| Atom {
          ty,
          fields: Vec::new(),
        })
        .collect(),
    }
  }

  /// The type of the values in `space` (their fields aside), or `None` for none. Members
  /// keep their values (`Ty::union` would widen `false` to `boolean`).
  pub(super) fn space_ty(space: &Space) -> Option<Ty> {
    let mut tys: Vec<Ty> = Vec::new();
    for atom in &space.atoms {
      if !tys.contains(&atom.ty) {
        tys.push(atom.ty.clone());
      }
    }
    match tys.len() {
      0 => None,
      1 => tys.pop(),
      _ => Some(Ty::Union(tys.into())),
    }
  }

  /// The values of `space` whose type (fields aside) is a member of `ty`: what's left after
  /// a case decided by type alone (fields kept where the member is unchanged).
  pub(super) fn space_within(space: &Space, ty: Option<&Ty>) -> Space {
    let Some(ty) = ty else {
      return Space::default();
    };
    let mut atoms: Vec<Atom> = Vec::new();
    for member in ty.members() {
      let kept: Vec<Atom> = space
        .atoms
        .iter()
        .filter(|a| a.ty == member)
        .cloned()
        .collect();
      if kept.is_empty() {
        atoms.push(Atom {
          ty: member,
          fields: Vec::new(),
        });
      } else {
        atoms.extend(kept);
      }
    }
    Space { atoms }
  }

  /// What's left of `space` once the values `pat` matches are taken out.
  pub(super) fn subtract(
    &self,
    space: &Space,
    pat: &PatNode,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Space {
    let mut atoms = Vec::new();
    for atom in &space.atoms {
      let (passes, fails) = self.split_atom(atom, pat.test.as_ref());
      // When only the value can tell (an unknown type, a literal of a type), all of the
      // atom may fail and stays; what passes is part of it, so leaves nothing more.
      if fails.contains(atom) {
        atoms.push(atom.clone());
        continue;
      }
      atoms.extend(fails);
      for a in passes {
        atoms.extend(self.subtract_fields(a, &pat.fields, module_map));
      }
    }
    Self::capped(Space { atoms })
  }

  /// The values of `space` that `pat` matches.
  pub(super) fn intersect(
    &self,
    space: &Space,
    pat: &PatNode,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Space {
    let mut atoms = Vec::new();
    for atom in &space.atoms {
      let (passes, _) = self.split_atom(atom, pat.test.as_ref());
      'atoms: for mut a in passes {
        for (name, sub) in &pat.fields {
          // A field whose type isn't known: what it matches is overstated.
          let Some(field) = self.field_space(&a, name, module_map) else {
            continue;
          };
          let inter = self.intersect(&field, sub, module_map);
          if inter.is_empty() {
            continue 'atoms;
          }
          Self::set_field(&mut a, name, inter);
        }
        atoms.push(a);
      }
    }
    Self::capped(Space { atoms })
  }

  /// `atom` without the values whose fields all match `fields`: for each field in turn,
  /// the values whose earlier fields match but this one doesn't.
  fn subtract_fields(
    &self,
    atom: Atom,
    fields: &[(String, PatNode)],
    module_map: Option<&ModuleMap<'_>>,
  ) -> Vec<Atom> {
    let mut out = Vec::new();
    let mut prefix = atom.clone();
    for (name, sub) in fields {
      // A field whose type isn't known: none of the atom can be counted as covered.
      let Some(field) = self.field_space(&prefix, name, module_map) else {
        return vec![atom];
      };
      let rest = self.subtract(&field, sub, module_map);
      if !rest.is_empty() {
        let mut left = prefix.clone();
        Self::set_field(&mut left, name, rest);
        out.push(left);
      }
      let inter = self.intersect(&field, sub, module_map);
      if inter.is_empty() {
        return out;
      }
      Self::set_field(&mut prefix, name, inter);
    }
    out
  }

  /// `atom` split by `test`: the atoms that pass it, and those that fail.
  fn split_atom(&self, atom: &Atom, test: Option<&PartTest>) -> (Vec<Atom>, Vec<Atom>) {
    let plain = |ty: Ty| Atom {
      ty,
      fields: Vec::new(),
    };
    // A member that's still the atom's own type keeps its fields.
    let rebuild = |ty: Option<Ty>| -> Vec<Atom> {
      ty.map(|t| t.members())
        .unwrap_or_default()
        .into_iter()
        .map(|m| if m == atom.ty { atom.clone() } else { plain(m) })
        .collect()
    };
    match test {
      None => (vec![atom.clone()], Vec::new()),
      Some(PartTest::Types(tests)) => {
        let answers: Vec<Option<bool>> = tests
          .iter()
          .map(|t| self.test_member(&atom.ty, t))
          .collect();
        if answers.contains(&Some(true)) {
          (vec![atom.clone()], Vec::new())
        } else if answers.iter().all(|a| *a == Some(false)) {
          (Vec::new(), vec![atom.clone()])
        } else {
          // Only the value can tell: it may be any of the undecided tests' types.
          let passes = tests
            .iter()
            .zip(&answers)
            .filter(|(_, a)| a.is_none())
            .map(|(t, _)| plain(t.ty()))
            .collect();
          (passes, vec![atom.clone()])
        }
      }
      Some(PartTest::Literals(literals)) => {
        let (passes, fails) = Self::split_by_literals(&atom.ty, literals);
        (rebuild(passes), rebuild(fails))
      }
    }
  }

  /// The values field `name` of `atom` can have, or `None` if its type isn't known.
  fn field_space(
    &self,
    atom: &Atom,
    name: &str,
    module_map: Option<&ModuleMap<'_>>,
  ) -> Option<Space> {
    if let Some((_, space)) = atom.fields.iter().find(|(n, _)| n == name) {
      return Some(space.clone());
    }
    let ty = match &atom.ty {
      Ty::Instance(struct_name, args, _) => self
        .instance_field(struct_name, args, name, module_map)?
        .deconst(),
      Ty::Object(Some(fields)) => fields.get(name)?.deconst(),
      // A tuple's elements are its fields `0`, `1`, ...
      Ty::Tuple(elements) => elements.get(name.parse::<usize>().ok()?)?.deconst(),
      _ => return None,
    };
    Some(Self::space_of(&ty))
  }

  fn set_field(atom: &mut Atom, name: &str, space: Space) {
    match atom.fields.iter_mut().find(|(n, _)| n == name) {
      Some((_, s)) => *s = space,
      None => atom.fields.push((name.to_string(), space)),
    }
  }

  /// `space`, with its fields forgotten once it grows too big to follow.
  fn capped(space: Space) -> Space {
    if space.atoms.len() <= MAX_ATOMS {
      return space;
    }
    let ty = Self::space_ty(&space);
    Self::space_of(&ty.unwrap_or(Ty::Generic))
  }

  /// `space` written for a message: its types, with the fields it's limited in
  /// (`Result::Err(FileError::Failed)`).
  pub(super) fn space_written(&self, space: &Space) -> String {
    let mut parts: Vec<String> = Vec::new();
    for atom in &space.atoms {
      let part = if let Ty::Tuple(elements) = &atom.ty {
        // `(Option::None, Option::Some)`: each element, limited or as its type.
        let shown: Vec<String> = elements
          .iter()
          .enumerate()
          .map(
            |(i, t)| match atom.fields.iter().find(|(n, _)| *n == i.to_string()) {
              Some((_, s)) => self.space_written(s),
              None => t.written().to_string(),
            },
          )
          .collect();
        match shown.as_slice() {
          [one] => format!("({},)", one),
          _ => format!("({})", shown.join(", ")),
        }
      } else if atom.fields.is_empty() {
        Self::value_written(&atom.ty)
      } else {
        let head = match &atom.ty {
          Ty::Instance(name, _, _) => name.to_string(),
          ty => ty.written().to_string(),
        };
        // A tuple struct's values are in order: `_` is one that isn't limited.
        if let Some(count) = self.positional.get(&head) {
          let shown: Vec<String> = (0..*count)
            .map(|i| {
              let limited = atom.fields.iter().find(|(n, _)| *n == i.to_string());
              limited.map_or("_".to_string(), |(_, s)| self.space_written(s))
            })
            .collect();
          let part = format!("{}({})", head, shown.join(", "));
          if !parts.contains(&part) {
            parts.push(part);
          }
          continue;
        }
        let fields: Vec<String> = atom
          .fields
          .iter()
          .map(|(n, s)| format!("{}: {}", n, self.space_written(s)))
          .collect();
        format!("{} {{ {} }}", head, fields.join(", "))
      };
      if !parts.contains(&part) {
        parts.push(part);
      }
    }
    parts.join(" | ")
  }

  /// `ty` for a message, with its value when it has one (`false`, `"unit"`).
  fn value_written(ty: &Ty) -> String {
    match ty {
      Ty::Boolean(Some(b)) => b.to_string(),
      Ty::Number(_, Some(n)) => n.text(),
      Ty::String(Some(s)) => format!("{:?}", s),
      ty => ty.written().to_string(),
    }
  }

  /// The atoms of `space` known when compiling (not only at runtime), and whether any
  /// part of it is known only at runtime. An atom whose field can only be something of
  /// unknown type is known only at runtime too.
  pub(super) fn known_part(space: &Space) -> (Space, bool) {
    let mut unknown = false;
    let mut known = Vec::new();
    for atom in &space.atoms {
      let mut fully_known = !matches!(atom.ty, Ty::Generic | Ty::Error);
      for (_, field) in &atom.fields {
        let (k, u) = Self::known_part(field);
        unknown |= u;
        fully_known &= !k.is_empty();
      }
      if fully_known {
        known.push(atom.clone());
      } else {
        unknown = true;
      }
    }
    (Space { atoms: known }, unknown)
  }
}
