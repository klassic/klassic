//! Which references need a root.
//!
//! The collector may move an object whenever the program allocates, waits or
//! calls something that could. A reference that is read again after such a
//! point has to be in a RootCell, where the collector finds and corrects it.
//! One that is not is as good in a plain slot, and most are not: arguments are
//! often read before the first allocation, operands taken back at once.
//!
//! What lies between two instructions is known best when they are written, so
//! the program is compiled twice. The first time every reference gets a cell,
//! and the assembler notes labels, jumps and calls along with what happens to
//! the roots (`FlowLog`). `roots_needing_cells` follows each read back to where
//! the root was written; if the collector could run on some way there, the root
//! needs its cell. The second time the others do without.
//!
//! Every call counts as a point where the collector may run, except those of
//! routines named as quiet, and of functions that make only such calls before
//! they return: what happens on the way to a run-time error matters to no caller.
//!
//! Roots on the machine stack are taken back by a `Pop`, wherever they were
//! pushed: a loop may pop at its start what was pushed before it or at its end.
//! The code of the pop is the same for all of them, so they get cells together
//! or not at all (`Pushed`).

use klassic_span::collections::{HashMap, HashSet};

use crate::machine::Label;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Event {
    /// A function or routine that is entered at its label begins here.
    Begin(Label),
    Bind(Label),
    Jump {
        to: Label,
        always: bool,
    },
    /// Room for a jump that may be written later.
    Gap,
    Call(Label),
    /// The collector may run here.
    Stop,
    /// Execution does not go on behind this.
    End,
    /// The same after a run-time error: the function does not return either. A
    /// function that receives errors has `KeepAll`.
    Fail,
    /// The slot of a root, which has its value already, becomes one.
    Open(u32),
    Write(u32),
    Read(u32),
    /// A root is put on the machine stack with its value.
    Push(u32),
    /// The top root of the machine stack is read and taken off. The number is
    /// that of the push before it in the code.
    Pop(u32),
    /// Something the log does not show reads the root through its cell.
    Keep(u32),
    /// The same for all roots of the function.
    KeepAll,
}

/// What the code written so far does, each event with its place in the code.
#[derive(Default)]
pub(crate) struct FlowLog {
    pub(crate) on: bool,
    events: Vec<(usize, Event)>,
    /// How often a label was bound or code taken back so far, noted also when
    /// the log is not `on`.
    pub(crate) labels: usize,
}

impl FlowLog {
    pub(crate) fn note(&mut self, at: usize, event: Event) {
        self.labels += usize::from(matches!(event, Event::Bind(_)));
        if self.on {
            self.events.push((at, event));
        }
    }

    /// The gap at `at` is a jump to `to`.
    pub(crate) fn fill_gap(&mut self, at: usize, to: Label) {
        let gap = (at, Event::Gap);
        if let Some(event) = self.events.iter_mut().rev().find(|event| **event == gap) {
            event.1 = Event::Jump { to, always: true };
        }
    }

    /// The code from `end` on was taken back: a push at most, or something that
    /// has no events. What was noted at `end` before it stays.
    pub(crate) fn undo_to(&mut self, end: usize) {
        self.labels += 1;
        while self.events.last().is_some_and(|(at, _)| *at > end) {
            self.events.pop();
        }
        if matches!(self.events.last(), Some((at, Event::Push(_))) if *at == end) {
            self.events.pop();
        }
    }

    /// For each of the `count` roots whether it needs a cell.
    pub(crate) fn roots_needing_cells(&self, count: u32, quiet: &HashSet<Label>) -> Vec<bool> {
        let events: Vec<Event> = self.events.iter().map(|(_, event)| *event).collect();
        let mut starts: Vec<usize> = events
            .iter()
            .enumerate()
            .filter(|(_, event)| matches!(event, Event::Begin(_)))
            .map(|(at, _)| at)
            .collect();
        starts.push(events.len());
        let functions: Vec<&[Event]> = starts.windows(2).map(|at| &events[at[0]..at[1]]).collect();
        let stopping = stopping_functions(&functions, quiet);
        let mut needed = vec![false; count as usize];
        let mut pushed = Pushed::new(count);
        for function in functions {
            let function = Function::of(function, |callee| {
                !quiet.contains(&callee) && stopping.get(&callee) != Some(&false)
            });
            function.find_needed(&mut needed, &mut pushed);
        }
        for root in 0..count {
            let first = pushed.first(root);
            needed[first as usize] |= needed[root as usize];
        }
        (0..count)
            .map(|root| needed[pushed.first(root) as usize])
            .collect()
    }
}

/// Groups of roots that take each other's place on the machine stack.
struct Pushed {
    /// For each root another one of its group, or itself.
    same_as: Vec<u32>,
}

impl Pushed {
    fn new(count: u32) -> Self {
        Self {
            same_as: (0..count).collect(),
        }
    }

    /// The root that stands for the group of `root`.
    fn first(&mut self, mut root: u32) -> u32 {
        while self.same_as[root as usize] != root {
            let next = self.same_as[root as usize];
            self.same_as[root as usize] = self.same_as[next as usize];
            root = next;
        }
        root
    }

    fn join(&mut self, one: u32, other: u32) {
        let (one, other) = (self.first(one), self.first(other));
        self.same_as[one.max(other) as usize] = one.min(other);
    }
}

/// For the entry of each function whether the collector may run before the
/// function returns.
fn stopping_functions(functions: &[&[Event]], quiet: &HashSet<Label>) -> HashMap<Label, bool> {
    let entry = |function: &[Event]| match function[0] {
        Event::Begin(label) => label,
        _ => unreachable!("a function starts with its entry"),
    };
    let mut stopping: HashMap<Label, bool> = functions
        .iter()
        .map(|function| (entry(function), false))
        .collect();
    let mut callers: HashMap<Label, Vec<Label>> = HashMap::default();
    let mut found = Vec::new();
    for function in functions {
        let own = entry(function);
        let flow = Function::of(function, |_| true);
        let returns = flow.blocks_that_return();
        for (event, block) in function.iter().zip(&flow.block_of) {
            let stops = match event {
                Event::KeepAll => true,
                _ if !returns[*block as usize] => false,
                Event::Stop => true,
                Event::Call(callee) if quiet.contains(callee) => false,
                Event::Call(callee) if !stopping.contains_key(callee) => true,
                // A jump to another function is a call in tail position.
                Event::Call(callee) | Event::Jump { to: callee, .. } => {
                    if stopping.contains_key(callee) {
                        callers.entry(*callee).or_default().push(own);
                    }
                    false
                }
                _ => false,
            };
            if stops {
                found.push(own);
            }
        }
    }
    while let Some(function) = found.pop() {
        if stopping.insert(function, true) == Some(false) {
            found.extend(callers.remove(&function).unwrap_or_default());
        }
    }
    stopping
}

/// The roots on the machine stack somewhere: the node of the top one.
type Stack = u32;

const EMPTY: Stack = u32::MAX;

#[derive(Clone, Copy)]
struct Node {
    root: u32,
    below: Stack,
    height: u32,
}

/// Stacks that share what is below, since there can be thousands of roots on
/// them, and as many blocks.
#[derive(Default)]
struct Stacks {
    nodes: Vec<Node>,
}

impl Stacks {
    fn top(&self, stack: Stack) -> Option<Node> {
        self.nodes.get(stack as usize).copied()
    }

    fn height(&self, stack: Stack) -> u32 {
        self.top(stack).map_or(0, |top| top.height)
    }

    fn push(&mut self, below: Stack, root: u32) -> Stack {
        let height = self.height(below) + 1;
        self.nodes.push(Node {
            root,
            below,
            height,
        });
        self.nodes.len() as u32 - 1
    }

    /// Join the roots at the same height of both, and answer the stack `known`
    /// without what is above the other one.
    fn join(&self, mut known: Stack, mut other: Stack, pushed: &mut Pushed) -> Stack {
        while self.height(known) > self.height(other) {
            known = self.nodes[known as usize].below;
        }
        while self.height(other) > self.height(known) {
            other = self.nodes[other as usize].below;
        }
        let shared = known;
        while known != other {
            let (one, two) = (self.nodes[known as usize], self.nodes[other as usize]);
            pushed.join(one.root, two.root);
            (known, other) = (one.below, two.below);
        }
        shared
    }
}

struct Function<'a, F> {
    events: &'a [Event],
    /// The block each event is in, and where each block starts.
    block_of: Vec<u32>,
    starts: Vec<usize>,
    /// For each block the events after which it may be entered.
    entered_from: Vec<Vec<usize>>,
    may_stop: F,
}

impl<'a, F: Fn(Label) -> bool> Function<'a, F> {
    fn of(events: &'a [Event], may_stop: F) -> Self {
        let mut block_of = Vec::with_capacity(events.len());
        let mut starts = Vec::new();
        let mut labels = HashMap::default();
        let mut ended = true;
        for (at, event) in events.iter().enumerate() {
            if ended || matches!(event, Event::Bind(_)) {
                starts.push(at);
            }
            let block = starts.len() - 1;
            block_of.push(block as u32);
            if let Event::Bind(label) = event {
                labels.insert(*label, block);
            }
            ended = matches!(event, Event::Jump { .. } | Event::End | Event::Fail);
        }
        let mut entered_from = vec![Vec::new(); starts.len()];
        for (at, event) in events.iter().enumerate() {
            if let Event::Jump { to, .. } = event
                && let Some(block) = labels.get(to)
            {
                entered_from[*block].push(at);
            }
            let goes_on = !matches!(
                event,
                Event::Jump { always: true, .. } | Event::End | Event::Fail
            );
            if goes_on
                && let Some(next) = block_of.get(at + 1)
                && *next != block_of[at]
            {
                entered_from[*next as usize].push(at);
            }
        }
        Self {
            events,
            block_of,
            starts,
            entered_from,
            may_stop,
        }
    }

    /// For each block whether the function may return from there. A jump out of
    /// the function counts as a return.
    fn blocks_that_return(&self) -> Vec<bool> {
        let bound: HashSet<Label> = self
            .events
            .iter()
            .filter_map(|event| match event {
                Event::Bind(label) => Some(*label),
                _ => None,
            })
            .collect();
        let mut returns = vec![false; self.starts.len()];
        let mut found: Vec<u32> = Vec::new();
        for (event, block) in self.events.iter().zip(&self.block_of) {
            match event {
                Event::End => found.push(*block),
                Event::Jump { to, .. } if !bound.contains(to) => found.push(*block),
                _ => {}
            }
        }
        // Whatever follows the last event is not known.
        if !matches!(
            self.events.last(),
            Some(Event::Jump { .. } | Event::End | Event::Fail)
        ) {
            found.extend(self.block_of.last());
        }
        while let Some(block) = found.pop() {
            if !std::mem::replace(&mut returns[block as usize], true) {
                let from = &self.entered_from[block as usize];
                found.extend(from.iter().map(|at| self.block_of[*at]));
            }
        }
        returns
    }

    /// Go through the function with the machine stack: join the roots that may
    /// be popped by the same code, and find those that need cells. Answers
    /// false when some pop finds nothing on the stack.
    fn follow_pushes(&self, needed: &mut [bool], pushed: &mut Pushed) -> bool {
        let mut leads_to = vec![Vec::new(); self.starts.len()];
        for (block, from) in self.entered_from.iter().enumerate() {
            for from in from {
                leads_to[self.block_of[*from] as usize].push(block);
            }
        }
        // The stack where each block starts, once a way there is known. Ways
        // may bring stacks of different heights to a label if one of them has
        // set the stack pointer back; what they share is below.
        //
        // The collector may have run since a root was pushed if it may have run
        // since a later one was. So the height up to which that is the case
        // tells it for all of them.
        let mut stacks: Vec<Option<(Stack, u32)>> = vec![None; self.starts.len()];
        let mut nodes = Stacks::default();
        let mut open = vec![0];
        stacks[0] = Some((EMPTY, 0));
        while let Some(block) = open.pop() {
            let (mut stack, mut stopped) = stacks[block].expect("a block that is reached");
            for event in self.events_of(block) {
                match event {
                    Event::Stop => stopped = nodes.height(stack),
                    Event::Call(callee) if (self.may_stop)(*callee) => {
                        stopped = nodes.height(stack);
                    }
                    Event::Push(root) => stack = nodes.push(stack, *root),
                    Event::Pop(root) => {
                        let Some(top) = nodes.top(stack) else {
                            return false;
                        };
                        pushed.join(top.root, *root);
                        needed[*root as usize] |= stopped >= top.height;
                        stack = top.below;
                        stopped = stopped.min(nodes.height(stack));
                    }
                    _ => {}
                }
            }
            for next in &leads_to[block] {
                let known = stacks[*next];
                let joined = known.map_or((stack, stopped), |(known, before)| {
                    let shared = nodes.join(known, stack, pushed);
                    (shared, before.max(stopped).min(nodes.height(shared)))
                });
                if known != Some(joined) {
                    stacks[*next] = Some(joined);
                    open.push(*next);
                }
            }
        }
        // Nothing is known about where the others come from.
        for block in (0..stacks.len()).filter(|block| stacks[*block].is_none()) {
            for event in self.events_of(block) {
                if let Event::Push(root) | Event::Pop(root) = event {
                    needed[*root as usize] = true;
                }
            }
        }
        true
    }

    fn events_of(&self, block: usize) -> &'a [Event] {
        let end = self.starts.get(block + 1).copied();
        &self.events[self.starts[block]..end.unwrap_or(self.events.len())]
    }

    fn find_needed(&self, needed: &mut [bool], pushed: &mut Pushed) {
        let keep_all = !self.follow_pushes(needed, pushed) || self.events.contains(&Event::KeepAll);
        // The root for which each block was last looked through.
        let mut seen = vec![u32::MAX; self.starts.len()];
        // Reads of one root share what was seen, so they come one after the
        // other.
        let mut reads: Vec<(u32, usize)> = Vec::new();
        for (at, event) in self.events.iter().enumerate() {
            match event {
                Event::Open(root) | Event::Read(root) | Event::Push(root) | Event::Pop(root)
                    if keep_all =>
                {
                    needed[*root as usize] = true;
                }
                Event::Keep(root) => needed[*root as usize] = true,
                Event::Read(root) => reads.push((*root, at)),
                _ => {}
            }
        }
        reads.sort_unstable();
        for (root, read) in reads {
            if !needed[root as usize] && self.is_stopped_before(root, read, &mut seen) {
                needed[root as usize] = true;
            }
        }
    }

    /// Whether the collector may run between a write of `root` and the read at
    /// `read`.
    fn is_stopped_before(&self, root: u32, read: usize, seen: &mut [u32]) -> bool {
        let mut open = vec![read];
        while let Some(end) = open.pop() {
            let block = self.block_of[end] as usize;
            let start = self.starts[block];
            let mut written = false;
            for event in self.events[start..=end].iter().rev() {
                match event {
                    Event::Stop => return true,
                    Event::Call(callee) if (self.may_stop)(*callee) => return true,
                    Event::Open(it) | Event::Write(it) if *it == root => {
                        written = true;
                        break;
                    }
                    _ => {}
                }
            }
            if written {
                continue;
            }
            if block == 0 {
                // Nothing is known about where it comes from.
                return true;
            }
            for from in &self.entered_from[block] {
                let block = self.block_of[*from] as usize;
                if seen[block] != root {
                    seen[block] = root;
                    open.push(*from);
                }
            }
        }
        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const MAIN: Label = Label(0);
    const OTHER: Label = Label(1);
    const ROUTINE: Label = Label(2);
    const QUIET: Label = Label(3);
    const LOOP: Label = Label(4);
    const BEHIND: Label = Label(5);

    fn needed(events: &[Event]) -> bool {
        let mut log = FlowLog {
            on: true,
            ..FlowLog::default()
        };
        for (at, event) in events.iter().enumerate() {
            log.note(at, *event);
        }
        log.roots_needing_cells(1, &HashSet::from_iter([QUIET]))[0]
    }

    #[test]
    fn a_root_read_before_a_call_needs_no_cell() {
        use Event::*;
        assert!(!needed(&[
            Begin(MAIN),
            Open(0),
            Read(0),
            Call(ROUTINE),
            End
        ]));
        assert!(needed(&[Begin(MAIN), Open(0), Call(ROUTINE), Read(0), End]));
        assert!(!needed(&[Begin(MAIN), Open(0), Call(QUIET), Read(0), End]));
        assert!(needed(&[Begin(MAIN), Open(0), Stop, Read(0), End]));
        assert!(needed(&[Begin(MAIN), Open(0), Keep(0), End]));
        assert!(needed(&[Begin(MAIN), Open(0), Read(0), KeepAll, End]));
    }

    #[test]
    fn a_write_in_between_makes_the_value_new() {
        use Event::*;
        assert!(!needed(&[
            Begin(MAIN),
            Open(0),
            Call(ROUTINE),
            Write(0),
            Read(0),
            End
        ]));
    }

    #[test]
    fn a_loop_comes_back_to_a_read() {
        use Event::*;
        let again = Jump {
            to: LOOP,
            always: false,
        };
        assert!(needed(&[
            Begin(MAIN),
            Open(0),
            Bind(LOOP),
            Read(0),
            Call(ROUTINE),
            again,
            End
        ]));
        assert!(!needed(&[
            Begin(MAIN),
            Open(0),
            Bind(LOOP),
            Read(0),
            again,
            Call(ROUTINE),
            End
        ]));
    }

    #[test]
    fn a_call_on_another_way_does_not_count() {
        use Event::*;
        let over = Jump {
            to: BEHIND,
            always: false,
        };
        assert!(!needed(&[
            Begin(MAIN),
            Open(0),
            over,
            Call(ROUTINE),
            End,
            Bind(BEHIND),
            Read(0),
            End
        ]));
        assert!(needed(&[
            Begin(MAIN),
            Open(0),
            over,
            Call(ROUTINE),
            Bind(BEHIND),
            Read(0),
            End
        ]));
    }

    #[test]
    fn a_function_is_as_quiet_as_what_it_calls() {
        use Event::*;
        let calling = |inner: Event| {
            needed(&[
                Begin(MAIN),
                Open(0),
                Call(OTHER),
                Read(0),
                End,
                Begin(OTHER),
                Call(OTHER),
                inner,
                End,
            ])
        };
        assert!(!calling(Call(QUIET)));
        let failing = |last: Event| {
            let over = Jump {
                to: BEHIND,
                always: false,
            };
            needed(&[
                Begin(MAIN),
                Open(0),
                Call(OTHER),
                Read(0),
                End,
                Begin(OTHER),
                over,
                Stop,
                Call(ROUTINE),
                last,
                Bind(BEHIND),
                End,
            ])
        };
        assert!(!failing(Fail));
        assert!(failing(End));
        assert!(failing(KeepAll));
        assert!(calling(Call(ROUTINE)));
        assert!(calling(Stop));
    }

    #[test]
    fn a_filled_gap_is_a_jump() {
        let mut log = FlowLog {
            on: true,
            ..FlowLog::default()
        };
        log.note(0, Event::Begin(MAIN));
        log.note(0, Event::Gap);
        log.note(5, Event::Bind(LOOP));
        log.note(5, Event::Read(0));
        log.note(9, Event::End);
        log.note(10, Event::Bind(BEHIND));
        log.note(10, Event::Open(0));
        let back = Event::Jump {
            to: LOOP,
            always: true,
        };
        log.note(12, back);
        log.fill_gap(0, BEHIND);
        assert_eq!(log.roots_needing_cells(1, &HashSet::default()), [false]);
    }

    #[test]
    fn code_taken_back_leaves_no_events() {
        let mut log = FlowLog {
            on: true,
            ..FlowLog::default()
        };
        log.note(0, Event::Begin(MAIN));
        log.note(4, Event::Bind(LOOP));
        log.note(4, Event::Keep(1));
        log.note(4, Event::Push(0));
        log.note(6, Event::Call(ROUTINE));
        log.undo_to(4);
        assert_eq!(log.events.last(), Some(&(4, Event::Keep(1))));
    }

    #[test]
    fn roots_popped_by_the_same_code_are_treated_alike() {
        use Event::*;
        let mut log = FlowLog {
            on: true,
            ..FlowLog::default()
        };
        // A cursor on the stack: 0 before the loop, 1 while its body runs, 2
        // at the end of the body, where it is read before anything else runs.
        let events = [
            Begin(MAIN),
            Push(0),
            Bind(LOOP),
            Pop(0),
            Push(1),
            Call(ROUTINE),
            Pop(1),
            Push(2),
            Jump {
                to: BEHIND,
                always: false,
            },
            Call(ROUTINE),
            Jump {
                to: LOOP,
                always: true,
            },
            Bind(BEHIND),
            Pop(2),
            Push(3),
            Pop(3),
            End,
        ];
        for (at, event) in events.iter().enumerate() {
            log.note(at, *event);
        }
        assert_eq!(
            log.roots_needing_cells(4, &HashSet::default()),
            [true, true, true, false]
        );
    }
}
