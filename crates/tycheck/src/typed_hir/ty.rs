use std::fmt::Display;

use data_structures::FxIndexMap;

/// What's known about an array's elements.
#[derive(Debug, Clone, PartialEq)]
pub enum ArrayTy {
  /// Each element, in order: a literal, or an array built from one at compile time
  /// (`[1, 2].push(3)`). The length is known, and so are any values.
  Elements(Vec<Ty>),
  /// Every element has this type (`[number]`), for arrays whose length isn't known: an
  /// annotation, an array built at runtime. `Of(Generic)` is any array.
  Of(Box<Ty>),
}

impl ArrayTy {
  /// The type every element has: the shared type of listed elements. `Generic` when there
  /// are none, when one isn't known (`[n, "a"]` with `n` a parameter isn't an array of
  /// strings), or when they differ (until union types).
  pub fn element(&self) -> Ty {
    match self {
      ArrayTy::Of(t) => (**t).clone(),
      ArrayTy::Elements(es) => {
        if es.is_empty() || es.iter().any(|e| matches!(e, Ty::Generic)) {
          return Ty::Generic;
        }
        let first = es[0].deconst();
        es[1..]
          .iter()
          .try_fold(first, |acc, e| acc.join(e))
          .unwrap_or(Ty::Generic)
      }
    }
  }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Ty {
  Number(Option<f64>),
  String(Option<String>),
  Boolean(Option<bool>),
  Array(ArrayTy),
  Object(Option<FxIndexMap<String, Ty>>),
  Function {
    params: Vec<Ty>,
    ret: Option<Box<Ty>>,
  },
  /// Nominal instance of a struct (displayed as the struct name).
  Instance(String),
  /// No meaningful value (e.g. result of `print(...)`).
  Void,
  Generic,
  Error,
}

impl Ty {
  /// An array whose every element is `elem` (`[number]`).
  pub fn array_of(elem: Ty) -> Ty {
    Ty::Array(ArrayTy::Of(Box::new(elem)))
  }

  /// Any array: its elements aren't known.
  pub fn any_array() -> Ty {
    Ty::array_of(Ty::Generic)
  }

  /// The array with these elements, known one by one.
  pub fn array_elements(elems: Vec<Ty>) -> Ty {
    Ty::Array(ArrayTy::Elements(elems))
  }

  pub fn has_value(&self) -> bool {
    matches!(self, |Ty::Number(Some(_))| Ty::String(Some(_))
      | Ty::Boolean(Some(_))
      | Ty::Array(ArrayTy::Elements(_))
      | Ty::Function {
        params: _,
        ret: Some(_)
      }
      | Ty::Object(Some(_)))
  }

  pub fn type_eq(&self, other: &Ty) -> bool {
    match (self, other) {
      (Ty::Number(_), Ty::Number(_)) => true,
      (Ty::String(_), Ty::String(_)) => true,
      (Ty::Boolean(_), Ty::Boolean(_)) => true,
      // Arrays are the same type when their elements could be (unknown fits anything).
      (Ty::Array(a), Ty::Array(b)) => {
        let (a, b) = (a.element(), b.element());
        matches!(a, Ty::Generic) || matches!(b, Ty::Generic) || a.type_eq(&b)
      }
      (Ty::Object(_), Ty::Object(_)) => true,
      (Ty::Instance(a), Ty::Instance(b)) => a == b,
      (Ty::Void, Ty::Void) => true,
      // Two types not known yet (e.g. the parameters of `f(x) = x + 1` and `f(x) = x - 1`).
      (Ty::Generic, Ty::Generic) => true,
      (
        Ty::Function { params, ret },
        Ty::Function {
          params: other_params,
          ret: other_ret,
        },
      ) => {
        if params.len() != other_params.len() {
          return false;
        }

        for (param, other_param) in params.iter().zip(other_params.iter()) {
          if !param.type_eq(other_param) {
            return false;
          }
        }

        match (ret, other_ret) {
          (Some(ret), Some(other_ret)) => ret.type_eq(other_ret),
          (None, None) => true,
          _ => false,
        }
      }
      _ => false,
    }
  }

  /// The type a value of type `self` or `other` has (the two branches of an `if`/`else`):
  /// what's not known yet (`Generic`) takes the other side's type, also inside function
  /// types, so `f(x) = x - 1` (returning a number) and `f(x) = x * x` (returning
  /// something not known yet) join to a function returning a number. `None` if they
  /// don't fit together. Values are dropped (`deconst`).
  pub fn join(&self, other: &Ty) -> Option<Ty> {
    match (self, other) {
      (Ty::Generic, t) | (t, Ty::Generic) => Some(t.deconst()),
      (
        Ty::Function { params, ret },
        Ty::Function {
          params: other_params,
          ret: other_ret,
        },
      ) => {
        if params.len() != other_params.len() {
          return None;
        }
        let params = params
          .iter()
          .zip(other_params)
          .map(|(a, b)| a.join(b))
          .collect::<Option<Vec<_>>>()?;
        let ret = match (ret, other_ret) {
          (Some(a), Some(b)) => Some(Box::new(a.join(b)?)),
          (None, None) => None,
          _ => return None,
        };
        Some(Ty::Function { params, ret })
      }
      // Arrays join to an array of their elements' joined type; elements that differ
      // (`[1]` and `["a"]`) give an array of unknown elements, until union types.
      (Ty::Array(a), Ty::Array(b)) => Some(Ty::array_of(
        a.element().join(&b.element()).unwrap_or(Ty::Generic),
      )),
      _ if self.type_eq(other) => Some(self.deconst()),
      _ => None,
    }
  }

  pub fn deconst(&self) -> Ty {
    match self {
      Ty::Number(_) => Ty::Number(None),
      Ty::String(_) => Ty::String(None),
      Ty::Boolean(_) => Ty::Boolean(None),
      // Values and the length go; what every element is stays.
      Ty::Array(a) => Ty::array_of(a.element().deconst()),
      Ty::Object(_) => Ty::Object(None),
      Ty::Function { params, ret } => Ty::Function {
        params: params.iter().map(|p| p.deconst()).collect(),
        ret: ret.as_ref().map(|r| Box::new(r.deconst())),
      },
      Ty::Instance(name) => Ty::Instance(name.clone()),
      Ty::Void => Ty::Void,
      Ty::Generic => Ty::Generic,
      Ty::Error => Ty::Error,
    }
  }

  pub fn truthy(&self) -> Truthiness {
    match self {
      Ty::Number(Some(val)) => Truthiness::Known(*val != 0.0),
      Ty::String(Some(val)) => Truthiness::Known(!val.is_empty()),
      Ty::Boolean(Some(val)) => Truthiness::Known(*val),
      Ty::Array(ArrayTy::Elements(val)) => Truthiness::Known(!val.is_empty()),
      Ty::Object(Some(val)) => Truthiness::Known(!val.is_empty()),
      Ty::Function { .. } => Truthiness::Known(true),
      Ty::Instance(_) => Truthiness::Unknown,
      Ty::Void => Truthiness::Unknown,
      Ty::Generic => Truthiness::Unknown,
      Ty::Error => Truthiness::Unknown,
      _ => Truthiness::Unknown,
    }
  }

  /// Whether `actual` can satisfy a use site that expects `required` (structural / use-site rules).
  pub fn assignable_from(actual: &Ty, required: &Ty) -> bool {
    match (required, actual) {
      (Ty::Generic, _) | (_, Ty::Generic) => true,
      (Ty::Error, _) | (_, Ty::Error) => true,
      (Ty::Number(req), Ty::Number(act)) => match (req, act) {
        (Some(a), Some(b)) => a == b,
        _ => true,
      },
      (Ty::String(req), Ty::String(act)) => match (req, act) {
        (Some(a), Some(b)) => a == b,
        _ => true,
      },
      (Ty::Boolean(req), Ty::Boolean(act)) => match (req, act) {
        (Some(a), Some(b)) => a == b,
        _ => true,
      },
      (Ty::Array(req), Ty::Array(act)) => match (req, act) {
        // Listed elements against listed elements: the same length, element by element.
        (ArrayTy::Elements(rv), ArrayTy::Elements(av)) => {
          rv.len() == av.len()
            && rv
              .iter()
              .zip(av.iter())
              .all(|(r, a)| Self::assignable_from(a, r))
        }
        // `[T]` takes an array whose every element fits `T`.
        (ArrayTy::Of(r), ArrayTy::Elements(av)) => av.iter().all(|a| Self::assignable_from(a, r)),
        (ArrayTy::Of(r), ArrayTy::Of(a)) => Self::assignable_from(a, r),
        // Listed elements required, length unknown: only the element type can be checked.
        (ArrayTy::Elements(rv), ArrayTy::Of(a)) => rv.iter().all(|r| Self::assignable_from(a, r)),
      },
      (Ty::Object(req), Ty::Object(act)) => match (req, act) {
        (None, _) | (_, None) => true,
        (Some(rf), Some(af)) => rf.iter().all(|(name, r_ty)| {
          if matches!(r_ty, Ty::Generic) {
            return true;
          }
          match af.get(name) {
            Some(a_ty) => Self::assignable_from(a_ty, r_ty),
            None => false,
          }
        }),
      },
      (
        Ty::Function {
          params: rp,
          ret: rr,
        },
        Ty::Function {
          params: ap,
          ret: ar,
        },
      ) => {
        if rp.len() != ap.len() {
          return false;
        }
        let params_ok = rp
          .iter()
          .zip(ap.iter())
          .all(|(r_ty, a_ty)| Self::assignable_from(r_ty, a_ty));
        let ret_ok = match (rr, ar) {
          (None, None) => true,
          (Some(r), Some(a)) => Self::assignable_from(a.as_ref(), r.as_ref()),
          _ => true,
        };
        params_ok && ret_ok
      }
      (Ty::Instance(r), Ty::Instance(a)) => r == a,
      (Ty::Void, Ty::Void) => true,
      _ => false,
    }
  }

  /// Human-oriented explanation when a call argument does not meet a formal parameter's inferred constraint.
  ///
  /// `object_label` names the argument value in diagnostics (e.g. a variable name, or `"anonymous"`).
  pub fn parameter_argument_constraint_message(
    actual: &Ty,
    required: &Ty,
    object_label: &str,
  ) -> Option<String> {
    if Self::assignable_from(actual, required) {
      return None;
    }

    if let Ty::Object(Some(req_fields)) = required {
      let missing_field_msg = |name: &str, r_ty: &Ty| {
        if matches!(r_ty, Ty::Function { .. }) {
          format!("object {object_label} must provide `{name}()`")
        } else {
          format!("object {object_label} must provide `{name}`")
        }
      };

      match actual {
        Ty::Object(Some(act_fields)) => {
          for (name, r_ty) in req_fields.iter() {
            if matches!(r_ty, Ty::Generic) {
              continue;
            }
            match act_fields.get(name) {
              None => return Some(missing_field_msg(name, r_ty)),
              Some(a_ty) if !Self::assignable_from(a_ty, r_ty) => {
                return Some(format!(
                  "object {object_label}: field `{name}` has incompatible type (expected {r_ty}, found {a_ty})"
                ));
              }
              _ => {}
            }
          }
        }
        // Nominal struct instance: this representation has no open field map, so treat
        // every required (non-generic) field as subject to the same missing-field messages.
        Ty::Instance(_) => {
          for (name, r_ty) in req_fields.iter() {
            if matches!(r_ty, Ty::Generic) {
              continue;
            }
            return Some(missing_field_msg(name, r_ty));
          }
        }
        _ => {
          if !matches!(actual, Ty::Generic) {
            return Some(format!(
              "object {object_label} does not match the parameter constraint (expected an object with required fields, found `{}`)",
              actual
            ));
          }
        }
      }
    }

    Some(format!(
      "object {object_label}: type `{}` is not assignable to parameter constraint `{}`",
      actual, required
    ))
  }
}

pub enum Truthiness {
  Known(bool),
  Unknown,
}

impl Display for Ty {
  fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
    match self {
      Ty::Number(Some(n)) => write!(f, "{}", n),
      Ty::String(Some(s)) => write!(f, "'{}'", s),
      Ty::Boolean(Some(b)) => write!(f, "{}", b),
      Ty::Array(ArrayTy::Elements(a)) => {
        write!(f, "[")?;
        for (i, ty) in a.iter().enumerate() {
          write!(f, "{}", ty)?;
          if i < a.len() - 1 {
            write!(f, ", ")?;
          }
        }
        write!(f, "]")
      }
      Ty::Object(Some(o)) => {
        write!(f, "new {{ ")?;
        for (i, (key, ty)) in o.iter().enumerate() {
          write!(f, "{}: {}", key, ty)?;
          if i < o.len() - 1 {
            write!(f, ", ")?;
          }
        }
        write!(f, " }}")
      }
      Ty::Function { params, ret } => {
        write!(f, "(")?;
        for (i, ty) in params.iter().enumerate() {
          write!(f, "{}", ty)?;
          if i < params.len() - 1 {
            write!(f, ", ")?;
          }
        }
        write!(f, ") => ")?;
        if let Some(ret) = ret {
          write!(f, "{}", ret)
        } else {
          write!(f, "void")
        }
      }
      Ty::Number(None) => write!(f, "number"),
      Ty::String(None) => write!(f, "string"),
      Ty::Boolean(None) => write!(f, "boolean"),
      Ty::Array(ArrayTy::Of(t)) if matches!(**t, Ty::Generic) => write!(f, "array"),
      Ty::Array(ArrayTy::Of(t)) => write!(f, "[{}]", t),
      Ty::Object(None) => write!(f, "object"),
      Ty::Instance(name) => write!(f, "{}", name),
      Ty::Void => write!(f, "void"),
      Ty::Generic => write!(f, "generic"),
      Ty::Error => write!(f, "error"),
    }
  }
}
