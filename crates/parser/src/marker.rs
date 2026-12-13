use crate::event::Event;
use crate::parser::Parser;
use drop_bomb::DropBomb;
use syntax::SyntaxKind;

/// Markers are essentially checkpoints in the parser. They are used to create
/// syntax nodes. They essentially determine where a node starts and ends.
pub(super) struct Marker {
  pos: usize,
  bomb: DropBomb,
}

impl Marker {
  pub(super) fn new(pos: usize) -> Self {
    Self {
      pos,
      bomb: DropBomb::new("Markers need to be completed"),
    }
  }

  pub(super) fn complete(mut self, p: &mut Parser, kind: SyntaxKind) -> CompletedMarker {
    self.bomb.defuse();

    let event_at_pos = &mut p.events[self.pos];
    assert_eq!(*event_at_pos, Event::Placeholder);

    *event_at_pos = Event::StartNode {
      kind,
      forward_parent: None,
    };

    p.events.push(Event::FinishNode);

    CompletedMarker { pos: self.pos }
  }
}

pub(super) struct CompletedMarker {
  pos: usize,
}

impl CompletedMarker {
  /// The kind of node it completed.
  pub(super) fn kind(&self, p: &Parser) -> Option<SyntaxKind> {
    match &p.events[self.pos] {
      Event::StartNode { kind, .. } => Some(*kind),
      _ => None,
    }
  }

  pub(super) fn precede(self, p: &mut Parser) -> Marker {
    let new_m = p.start();

    if let Event::StartNode {
      ref mut forward_parent,
      ..
    } = p.events[self.pos]
    {
      *forward_parent = Some(new_m.pos - self.pos);
    } else {
      unreachable!();
    }

    new_m
  }
}
