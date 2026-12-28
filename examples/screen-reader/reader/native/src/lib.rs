//! AccessKit for Duckstruct's `window` module, by C functions that take and give plain values.
//!
//! The program calls all of these from its own thread. AccessKit calls back on a thread of its
//! own, which only puts what's asked for in a queue here, for `sr_next` to take out.
//!
//! `reader` is from `sr_open` in each, and texts end with a zero byte.

#![allow(clippy::missing_safety_doc)]

use accesskit::{
  Action, ActionData, ActionHandler, ActionRequest, ActivationHandler, DeactivationHandler,
  HasPopup, Node, NodeId, Rect, Role, TextPosition, TextSelection, Toggled, TreeId, TreeInfo,
  TreeUpdate,
};
use accesskit_unix::Adapter;
use std::collections::{HashMap, VecDeque};
use std::ffi::{c_char, CStr, CString};
use std::sync::{Arc, Mutex, MutexGuard};

const ROOT: NodeId = NodeId(0);

/// Whether anything wants to know what's in the window: no, yes and it has nothing yet, or yes.
#[derive(Clone, Copy, PartialEq)]
enum Wanted {
  No = 0,
  All = 1,
  Changes = 2,
}

/// What's asked for, by `window.ds`'s kinds: 0 is a press, 1 the keyboard, 2 a slider's place,
/// 3 text and 4 what's selected.
struct Asked {
  kind: i32,
  id: CString,
  text: CString,
  a: f64,
  b: f64,
}

/// What a node was said to be, which some of what's asked goes by.
#[derive(Clone)]
enum Known {
  Other,
  Slider {
    value: f64,
    step: f64,
  },
  Text {
    length: usize,
    from: usize,
    to: usize,
    /// Each line's run, and which character it starts at.
    lines: Vec<(NodeId, usize)>,
  },
}

struct Shared {
  wanted: Wanted,
  asked: VecDeque<Asked>,
  /// The program's ids, and what each is.
  known: HashMap<NodeId, (String, Known)>,
}

fn lock(shared: &Mutex<Shared>) -> MutexGuard<'_, Shared> {
  shared.lock().unwrap_or_else(|e| e.into_inner())
}

struct Handler(Arc<Mutex<Shared>>);

impl ActivationHandler for Handler {
  fn request_initial_tree(&mut self) -> Option<TreeUpdate> {
    // The program says at its next frame.
    lock(&self.0).wanted = Wanted::All;
    None
  }
}

impl DeactivationHandler for Handler {
  fn deactivate_accessibility(&mut self) {
    lock(&self.0).wanted = Wanted::No;
  }
}

impl ActionHandler for Handler {
  fn do_action(&mut self, request: ActionRequest) {
    let mut shared = lock(&self.0);
    let Some((id, known)) = shared.known.get(&request.target_node).cloned() else {
      return;
    };
    let slide = |to| (2, String::new(), to, 0.0);
    let write = |text: &str, from: usize, to: usize| (3, text.to_string(), from as f64, to as f64);
    let (kind, text, a, b) = match (request.action, request.data, known) {
      (Action::Click | Action::Expand | Action::Collapse, _, _) => (0, String::new(), 0.0, 0.0),
      (Action::Focus, _, _) => (1, String::new(), 0.0, 0.0),
      (Action::SetValue, Some(ActionData::NumericValue(to)), _) => slide(to),
      (Action::Increment, _, Known::Slider { value, step }) => slide(value + step),
      (Action::Decrement, _, Known::Slider { value, step }) => slide(value - step),
      (Action::SetValue, Some(ActionData::Value(text)), Known::Text { length, .. }) => {
        write(&text, 0, length)
      }
      (
        Action::ReplaceSelectedText,
        Some(ActionData::Value(text)),
        Known::Text { from, to, .. },
      ) => write(&text, from, to),
      (
        Action::SetTextSelection,
        Some(ActionData::SetTextSelection(to)),
        Known::Text { lines, .. },
      ) => {
        let place = |at: TextPosition| {
          let line = lines.iter().find(|(n, _)| *n == at.node);
          line.map(|(_, from)| (from + at.character_index) as f64)
        };
        let (Some(anchor), Some(caret)) = (place(to.anchor), place(to.focus)) else {
          return;
        };
        (4, String::new(), anchor, caret)
      }
      _ => return,
    };
    shared.asked.push_back(Asked {
      kind,
      id: c_string(&id),
      text: c_string(&text),
      a,
      b,
    });
  }
}

pub struct Reader {
  shared: Arc<Mutex<Shared>>,
  adapter: Adapter,
  title: String,
  scale: f64,
  /// Each id's number, for as long as the window lasts.
  numbers: HashMap<String, NodeId>,
  /// The nodes given since `sr_begin`, in order, and which are in each.
  nodes: Vec<(NodeId, Node)>,
  inside: HashMap<NodeId, Vec<NodeId>>,
  known: HashMap<NodeId, (String, Known)>,
  /// What AccessKit has.
  told: HashMap<NodeId, Node>,
  now: Option<Asked>,
}

impl Reader {
  fn number(&mut self, id: &str) -> NodeId {
    if let Some(n) = self.numbers.get(id) {
      return *n;
    }
    let n = NodeId(self.numbers.len() as u64 + 1);
    self.numbers.insert(id.to_string(), n);
    n
  }

  /// A text input's text, as a run for each line, and what's selected in it. Returns the runs, and
  /// which character each starts at.
  fn runs(
    &mut self,
    id: &str,
    into: NodeId,
    node: &mut Node,
    text: &str,
    caret: usize,
    anchor: usize,
  ) -> Vec<(NodeId, usize)> {
    let mut lines: Vec<&str> = text.split_inclusive('\n').collect();
    // (After the last break there's a line with nothing in it.)
    if lines.is_empty() || text.ends_with('\n') {
      lines.push("");
    }
    let last = lines.len() - 1;
    let (mut from, mut ends) = (0, [None, None]);
    let mut starts = Vec::new();
    for (i, line) in lines.into_iter().enumerate() {
      let n = self.number(&format!("{id}\n\u{1}line {i}"));
      let lengths: Vec<u8> = line.chars().map(|c| c.len_utf8() as u8).collect();
      let length = lengths.len();
      for (end, at) in ends.iter_mut().zip([anchor, caret]) {
        if end.is_none() && (at < from + length || i == last) {
          *end = Some(TextPosition {
            node: n,
            character_index: (at - from).min(length),
          });
        }
      }
      starts.push((n, from));
      from += length;
      let mut run = Node::new(Role::TextRun);
      run.set_value(line);
      run.set_character_lengths(lengths);
      run.set_word_starts(word_starts(line));
      self.nodes.push((n, run));
      self.inside.entry(into).or_default().push(n);
    }
    if let [Some(anchor), Some(focus)] = ends {
      node.set_text_selection(TextSelection { anchor, focus });
    }
    starts
  }
}

fn word_starts(line: &str) -> Vec<u8> {
  let mut blank = true;
  let mut starts = Vec::new();
  for (i, c) in line.chars().enumerate() {
    if blank && !c.is_whitespace() {
      match u8::try_from(i) {
        Ok(i) => starts.push(i),
        Err(_) => break,
      }
    }
    blank = c.is_whitespace();
  }
  starts
}

fn c_string(text: &str) -> CString {
  CString::new(text.replace('\0', " ")).unwrap_or_default()
}

/// # Safety
/// `text` is NULL or ends with a zero byte.
unsafe fn string(text: *const c_char) -> String {
  if text.is_null() {
    return String::new();
  }
  CStr::from_ptr(text).to_string_lossy().into_owned()
}

#[no_mangle]
pub unsafe extern "C" fn sr_open(title: *const c_char) -> *mut Reader {
  let shared = Arc::new(Mutex::new(Shared {
    wanted: Wanted::No,
    asked: VecDeque::new(),
    known: HashMap::new(),
  }));
  let handler = || Handler(shared.clone());
  let adapter = Adapter::new(handler(), handler(), handler());
  Box::into_raw(Box::new(Reader {
    adapter,
    title: string(title),
    scale: 1.0,
    numbers: HashMap::new(),
    nodes: Vec::new(),
    inside: HashMap::new(),
    known: HashMap::new(),
    told: HashMap::new(),
    now: None,
    shared,
  }))
}

/// `reader` isn't used again.
#[no_mangle]
pub unsafe extern "C" fn sr_close(reader: *mut Reader) {
  drop(Box::from_raw(reader));
}

/// `Wanted`, as a number.
#[no_mangle]
pub unsafe extern "C" fn sr_wanted(reader: *mut Reader) -> i32 {
  let shared = lock(&(*reader).shared);
  shared.wanted as i32
}

/// Whether the window has the keyboard.
#[no_mangle]
pub unsafe extern "C" fn sr_focused(reader: *mut Reader, on: bool) {
  (*reader).adapter.update_window_focus_state(on);
}

#[no_mangle]
pub unsafe extern "C" fn sr_begin(reader: *mut Reader, scale: f64) {
  let r = &mut *reader;
  r.scale = scale;
  r.nodes.clear();
  r.inside.clear();
  r.known.clear();
}

/// One node. `on` is whether it's ticked, chosen, open, or has several lines; `a` to `d` are a
/// slider's value, ends and step, or a text input's caret and anchor.
#[no_mangle]
#[allow(clippy::too_many_arguments)]
pub unsafe extern "C" fn sr_node(
  reader: *mut Reader,
  role: i32,
  id: *const c_char,
  inside: *const c_char,
  name: *const c_char,
  x: f64,
  y: f64,
  width: f64,
  height: f64,
  on: bool,
  text: *const c_char,
  hint: *const c_char,
  a: f64,
  b: f64,
  c: f64,
  d: f64,
) {
  let r = &mut *reader;
  let (id, inside, name, text, hint) = (
    string(id),
    string(inside),
    string(name),
    string(text),
    string(hint),
  );
  let n = r.number(&id);
  if r.known.contains_key(&n) {
    return;
  }
  let into = if inside.is_empty() {
    ROOT
  } else {
    r.number(&inside)
  };
  let into = if r.known.contains_key(&into) {
    into
  } else {
    ROOT
  };
  let mut node = Node::new(match role {
    0 => Role::Label,
    1 => Role::Heading,
    2 => Role::Image,
    3 => Role::Button,
    4 => Role::CheckBox,
    5 => Role::RadioGroup,
    6 => Role::RadioButton,
    7 => Role::ComboBox,
    8 => Role::ListBox,
    9 => Role::ListBoxOption,
    10 => Role::Button,
    11 => Role::Menu,
    12 => Role::MenuItem,
    13 => Role::Slider,
    _ if on => Role::MultilineTextInput,
    _ => Role::TextInput,
  });
  node.set_bounds(Rect {
    x0: x * r.scale,
    y0: y * r.scale,
    x1: (x + width) * r.scale,
    y1: (y + height) * r.scale,
  });
  if role == 0 {
    node.set_value(name);
  } else if !name.is_empty() {
    node.set_label(name);
  }
  if !matches!(role, 0 | 1 | 2 | 5 | 8 | 11) {
    node.add_action(Action::Focus);
    if role != 13 && role != 14 {
      node.add_action(Action::Click);
    }
  }
  let mut known = Known::Other;
  match role {
    4 | 6 => node.set_toggled(if on { Toggled::True } else { Toggled::False }),
    7 | 10 => {
      node.set_expanded(on);
      node.set_has_popup(if role == 7 {
        HasPopup::Listbox
      } else {
        HasPopup::Menu
      });
      if role == 7 {
        node.set_value(text);
      }
    }
    9 => node.set_selected(on),
    13 => {
      let step = if d > 0.0 { d } else { (c - b) / 100.0 };
      node.set_numeric_value(a);
      node.set_min_numeric_value(b);
      node.set_max_numeric_value(c);
      node.set_numeric_value_step(step);
      node.add_action(Action::SetValue);
      node.add_action(Action::Increment);
      node.add_action(Action::Decrement);
      known = Known::Slider { value: a, step };
    }
    14 => {
      let (caret, anchor) = (a.max(0.0) as usize, b.max(0.0) as usize);
      if !hint.is_empty() {
        node.set_placeholder(hint);
      }
      node.add_action(Action::SetValue);
      node.add_action(Action::ReplaceSelectedText);
      node.add_action(Action::SetTextSelection);
      let lines = r.runs(&id, n, &mut node, &text, caret, anchor);
      known = Known::Text {
        length: text.chars().count(),
        from: caret.min(anchor),
        to: caret.max(anchor),
        lines,
      };
    }
    _ => {}
  }
  r.nodes.push((n, node));
  r.inside.entry(into).or_default().push(n);
  r.known.insert(n, (id, known));
}

/// The nodes since `sr_begin` are what's in the window, and `focus` is the one with the keyboard.
#[no_mangle]
pub unsafe extern "C" fn sr_end(reader: *mut Reader, focus: *const c_char) {
  let r = &mut *reader;
  let focus = r.numbers.get(&string(focus)).copied();
  let focus = focus.filter(|n| r.known.contains_key(n)).unwrap_or(ROOT);
  let mut root = Node::new(Role::Window);
  root.set_label(r.title.as_str());
  r.nodes.push((ROOT, root));
  let all = {
    let mut shared = lock(&r.shared);
    shared.known = std::mem::take(&mut r.known);
    if shared.wanted == Wanted::No {
      r.told.clear();
      return;
    }
    shared.wanted == Wanted::All
  };
  let was = std::mem::take(&mut r.told);
  let mut changed = Vec::new();
  for (n, mut node) in r.nodes.drain(..) {
    if let Some(children) = r.inside.remove(&n) {
      node.set_children(children);
    }
    if all || was.get(&n) != Some(&node) {
      changed.push((n, node.clone()));
    }
    r.told.insert(n, node);
  }
  let mut tree = TreeInfo::new(ROOT);
  tree.toolkit_name = Some("Duckstruct".into());
  let mut taken = false;
  r.adapter.update_if_active(|| {
    taken = true;
    TreeUpdate {
      nodes: changed,
      tree: Some(tree),
      tree_id: TreeId::ROOT,
      focus,
    }
  });
  // (It may have been asked for a moment before AccessKit is ready to take it: then it's all of it
  // again in the next frame.)
  let mut shared = lock(&r.shared);
  if all && taken && shared.wanted == Wanted::All {
    shared.wanted = Wanted::Changes;
  }
}

/// Takes the next of what's asked for out of the queue, for the functions below to read: its kind,
/// or -1 when there's none.
#[no_mangle]
pub unsafe extern "C" fn sr_next(reader: *mut Reader) -> i32 {
  let r = &mut *reader;
  let next = lock(&r.shared).asked.pop_front();
  r.now = next;
  r.now.as_ref().map_or(-1, |asked| asked.kind)
}

#[no_mangle]
pub unsafe extern "C" fn sr_asked_id(reader: *mut Reader) -> *const c_char {
  (*reader)
    .now
    .as_ref()
    .map_or(c"".as_ptr(), |asked| asked.id.as_ptr())
}

#[no_mangle]
pub unsafe extern "C" fn sr_asked_text(reader: *mut Reader) -> *const c_char {
  (*reader)
    .now
    .as_ref()
    .map_or(c"".as_ptr(), |asked| asked.text.as_ptr())
}

#[no_mangle]
pub unsafe extern "C" fn sr_asked_number(reader: *mut Reader, i: i32) -> f64 {
  let asked = (*reader).now.as_ref();
  asked.map_or(0.0, |asked| if i == 0 { asked.a } else { asked.b })
}
