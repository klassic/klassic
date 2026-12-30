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

use klassic_span::collections::HashSet;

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
    /// There are hundreds of thousands, so both are kept small.
    pub(crate) events: Vec<(u32, Event)>,
    /// How often a label was bound or code taken back so far, noted also when
    /// the log is not `on`.
    pub(crate) labels: usize,
}

impl FlowLog {
    pub(crate) fn note(&mut self, at: usize, event: Event) {
        self.labels += usize::from(matches!(event, Event::Bind(_)));
        if self.on {
            self.events.push((at as u32, event));
        }
    }

    /// The gap at `at` is a jump to `to`.
    pub(crate) fn fill_gap(&mut self, at: usize, to: Label) {
        let gap = (at as u32, Event::Gap);
        if let Some(event) = self.events.iter_mut().rev().find(|event| **event == gap) {
            event.1 = Event::Jump { to, always: true };
        }
    }

    /// The code from `end` on was taken back: a push at most, or something that
    /// has no events. What was noted at `end` before it stays.
    pub(crate) fn undo_to(&mut self, end: usize) {
        let end = end as u32;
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
        let labels = events.iter().map(|event| match event {
            Event::Begin(label)
            | Event::Bind(label)
            | Event::Call(label)
            | Event::Jump { to: label, .. } => label.place() + 1,
            _ => 0,
        });
        let labels = labels.max().unwrap_or(0);
        let mut may_stop = vec![true; labels];
        for label in quiet {
            if let Some(may_stop) = may_stop.get_mut(label.place()) {
                *may_stop = false;
            }
        }
        let flow = Flow::of(&events, labels);
        flow.find_quiet_functions(&mut may_stop);
        let mut needed = vec![false; count as usize];
        let mut pushed = Pushed::new(count);
        flow.find_needed(&may_stop, &mut needed, &mut pushed);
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

/// Lists of numbers, one after the other in one piece of memory.
struct Lists {
    /// Where each list starts, and where the last one ends.
    starts: Vec<u32>,
    items: Vec<u32>,
}

impl Lists {
    /// `count` lists of the second numbers of `pairs`, by the first ones and
    /// otherwise in the order they are in.
    fn of(count: usize, pairs: impl Iterator<Item = (u32, u32)> + Clone) -> Self {
        let mut starts = vec![0; count + 1];
        for (list, _) in pairs.clone() {
            starts[list as usize + 1] += 1;
        }
        for list in 0..count {
            starts[list + 1] += starts[list];
        }
        let mut next = starts.clone();
        let mut items = vec![0; starts[count] as usize];
        for (list, item) in pairs {
            let place = &mut next[list as usize];
            items[*place as usize] = item;
            *place += 1;
        }
        Self { starts, items }
    }

    fn get(&self, list: usize) -> &[u32] {
        &self.items[self.starts[list] as usize..self.starts[list + 1] as usize]
    }
}

/// The blocks of all functions, numbered through, and the ways between them.
/// There are millions of events in a large program, so all of it is in a few
/// arrays that are walked from the start to the end.
struct Flow<'a> {
    events: &'a [Event],
    /// Where each block starts, and the end of the last one.
    starts: Vec<u32>,
    /// The first block of each function, and the end of the last one.
    functions: Vec<u32>,
    /// For each block those that may be left for it.
    entered_from: Lists,
    /// The blocks with a jump out of their function.
    left_from: Vec<u32>,
    /// How many labels there may be.
    labels: usize,
}

impl<'a> Flow<'a> {
    fn of(events: &'a [Event], labels: usize) -> Self {
        let first = events
            .iter()
            .position(|event| matches!(event, Event::Begin(_)))
            .unwrap_or(events.len());
        let mut starts = Vec::new();
        let mut functions = Vec::new();
        let mut ended = true;
        for (at, event) in events.iter().enumerate().skip(first) {
            let begins = matches!(event, Event::Begin(_));
            if begins {
                functions.push(starts.len() as u32);
            }
            if ended || begins || matches!(event, Event::Bind(_)) {
                starts.push(at as u32);
            }
            ended = matches!(event, Event::Jump { .. } | Event::End | Event::Fail);
        }
        functions.push(starts.len() as u32);
        starts.push(events.len() as u32);

        let mut ways = Vec::with_capacity(starts.len() * 2);
        let mut left_from = Vec::new();
        // The block of each label. One of an earlier function has a lower
        // number than the blocks of this one.
        let mut bound = vec![0; labels];
        for blocks in functions.windows(2).map(|at| at[0]..at[1]) {
            for block in blocks.clone() {
                // Blocks begin at labels, so there is none further in.
                if let Event::Bind(label) = events[starts[block as usize] as usize] {
                    bound[label.place()] = block + 1;
                }
            }
            for block in blocks.clone() {
                let last = events[starts[block as usize + 1] as usize - 1];
                if let Event::Jump { to, .. } = last {
                    if bound[to.place()] > blocks.start {
                        ways.push((bound[to.place()] - 1, block));
                    } else {
                        left_from.push(block);
                    }
                }
                let goes_on = !matches!(
                    last,
                    Event::Jump { always: true, .. } | Event::End | Event::Fail
                );
                if goes_on && block + 1 < blocks.end {
                    ways.push((block + 1, block));
                }
            }
        }
        let entered_from = Lists::of(starts.len() - 1, ways.iter().copied());
        Self {
            events,
            starts,
            functions,
            entered_from,
            left_from,
            labels,
        }
    }

    fn blocks(&self) -> usize {
        self.starts.len() - 1
    }

    fn events_of(&self, block: usize) -> &'a [Event] {
        &self.events[self.starts[block] as usize..self.starts[block + 1] as usize]
    }

    /// For each block whether the function may return from there. A jump out of
    /// the function counts as a return.
    fn blocks_that_return(&self) -> Vec<bool> {
        let mut returns = vec![false; self.blocks()];
        let mut found = self.left_from.clone();
        found.extend((0..self.blocks() as u32).filter(|block| {
            let events = self.events_of(*block as usize);
            matches!(events.last(), Some(Event::End))
        }));
        // Whatever follows the last event of a function is not known.
        for end in &self.functions[1..] {
            let last = self.events_of(*end as usize - 1).last();
            if !matches!(last, Some(Event::Jump { .. } | Event::End | Event::Fail)) {
                found.push(end - 1);
            }
        }
        while let Some(block) = found.pop() {
            if !std::mem::replace(&mut returns[block as usize], true) {
                found.extend(self.entered_from.get(block as usize));
            }
        }
        returns
    }

    /// Take the entry of each function out of `may_stop` where the collector
    /// cannot run before the function returns. Those of quiet routines are out
    /// already.
    fn find_quiet_functions(&self, may_stop: &mut [bool]) {
        let quiet: Vec<bool> = may_stop.iter().map(|may_stop| !may_stop).collect();
        let entry = |function: usize| match self.events_of(self.functions[function] as usize)[0] {
            Event::Begin(label) => label.0,
            _ => unreachable!("a function starts with its entry"),
        };
        let functions = self.functions.len() - 1;
        let mut is_entry = vec![false; self.labels];
        for function in 0..functions {
            is_entry[entry(function) as usize] = true;
        }
        let returns = self.blocks_that_return();
        let mut calls = Vec::new();
        let mut found = Vec::new();
        for function in 0..functions {
            let own = entry(function);
            let mut stops = false;
            for block in self.functions[function]..self.functions[function + 1] {
                let returns = returns[block as usize];
                for event in self.events_of(block as usize) {
                    match event {
                        Event::KeepAll => stops = true,
                        _ if !returns => {}
                        Event::Stop => stops = true,
                        Event::Call(callee) if quiet[callee.place()] => {}
                        Event::Call(callee) if !is_entry[callee.place()] => stops = true,
                        // A jump to another function is a call in tail position.
                        Event::Call(callee) | Event::Jump { to: callee, .. }
                            if is_entry[callee.place()] =>
                        {
                            calls.push((callee.0, own));
                        }
                        _ => {}
                    }
                }
            }
            if stops {
                found.push(own);
            }
        }
        let callers = Lists::of(self.labels, calls.iter().copied());
        let mut stopping = vec![false; self.labels];
        while let Some(function) = found.pop() {
            if !std::mem::replace(&mut stopping[function as usize], true) {
                found.extend(callers.get(function as usize));
            }
        }
        for label in 0..self.labels {
            may_stop[label] &= stopping[label] || !is_entry[label];
        }
    }

    fn find_needed(&self, may_stop: &[bool], needed: &mut [bool], pushed: &mut Pushed) {
        let left_for = (0..self.blocks()).flat_map(|block| {
            let from = self.entered_from.get(block).iter();
            from.map(move |from| (*from, block as u32))
        });
        let leads_to = Lists::of(self.blocks(), left_for);
        let mut stacks = vec![None; self.blocks()];
        let writes = Writes::of(self, may_stop);
        // The root for which each block was last looked through.
        let mut seen = vec![u32::MAX; self.blocks()];
        let mut last_write = vec![0; needed.len()];
        let mut reads = Vec::new();
        for blocks in self.functions.windows(2) {
            let blocks = blocks[0] as usize..blocks[1] as usize;
            let follows = self.follow_pushes(
                blocks.clone(),
                &leads_to,
                may_stop,
                &mut stacks,
                needed,
                pushed,
            );
            let events =
                &self.events[self.starts[blocks.start] as usize..self.starts[blocks.end] as usize];
            if !follows || events.contains(&Event::KeepAll) {
                for event in events {
                    if let Event::Open(root)
                    | Event::Read(root)
                    | Event::Push(root)
                    | Event::Pop(root)
                    | Event::Keep(root) = event
                    {
                        needed[*root as usize] = true;
                    }
                }
                continue;
            }
            // Reads that nothing in their own block decides about.
            reads.clear();
            for block in blocks.clone() {
                // Places are counted from 1.
                let start = self.starts[block] as usize + 1;
                let mut last_stop = 0;
                for (at, event) in (start..).zip(self.events_of(block)) {
                    match event {
                        Event::Stop => last_stop = at,
                        Event::Call(callee) if may_stop[callee.place()] => last_stop = at,
                        Event::Open(root) | Event::Write(root) => last_write[*root as usize] = at,
                        Event::Keep(root) => needed[*root as usize] = true,
                        Event::Read(root) if needed[*root as usize] => {}
                        Event::Read(root) if last_write[*root as usize] >= start.max(last_stop) => {
                        }
                        Event::Read(root) if last_stop > 0 => needed[*root as usize] = true,
                        Event::Read(root) => reads.push((*root, block as u32)),
                        _ => {}
                    }
                }
            }
            // Those of one root share what was seen, so they come one after
            // the other.
            reads.sort_unstable();
            reads.dedup();
            for (root, block) in &reads {
                if !needed[*root as usize]
                    && self.is_stopped_before(*root, *block, blocks.start, &writes, &mut seen)
                {
                    needed[*root as usize] = true;
                }
            }
        }
    }

    /// Whether the collector may run between a write of `root` and the start
    /// of `block`, in the function that begins with the block `first`.
    fn is_stopped_before(
        &self,
        root: u32,
        block: u32,
        first: usize,
        writes: &Writes,
        seen: &mut [u32],
    ) -> bool {
        let mut open = vec![block];
        while let Some(block) = open.pop() {
            if block as usize == first {
                // Nothing is known about where it comes from.
                return true;
            }
            for from in self.entered_from.get(block as usize) {
                if std::mem::replace(&mut seen[*from as usize], root) == root
                    || writes.last.get(*from as usize).contains(&root)
                {
                    continue;
                }
                if writes.stops[*from as usize] {
                    return true;
                }
                open.push(*from);
            }
        }
        false
    }

    /// Go through a function with the machine stack: join the roots that may
    /// be popped by the same code, and find those that need cells. Answers
    /// false when some pop finds nothing on the stack.
    fn follow_pushes(
        &self,
        blocks: std::ops::Range<usize>,
        leads_to: &Lists,
        may_stop: &[bool],
        // The stack where each block starts, once a way there is known. Ways
        // may bring stacks of different heights to a label if one of them has
        // set the stack pointer back; what they share is below.
        //
        // The collector may have run since a root was pushed if it may have run
        // since a later one was. So the height up to which that is the case
        // tells it for all of them.
        stacks: &mut [Option<(Stack, u32)>],
        needed: &mut [bool],
        pushed: &mut Pushed,
    ) -> bool {
        let mut nodes = Stacks::default();
        let mut open = vec![blocks.start as u32];
        stacks[blocks.start] = Some((EMPTY, 0));
        while let Some(block) = open.pop() {
            let block = block as usize;
            let (mut stack, mut stopped) = stacks[block].expect("a block that is reached");
            for event in self.events_of(block) {
                match event {
                    Event::Stop => stopped = nodes.height(stack),
                    Event::Call(callee) if may_stop[callee.place()] => {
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
            for next in leads_to.get(block) {
                let known = stacks[*next as usize];
                let joined = known.map_or((stack, stopped), |(known, before)| {
                    let shared = nodes.join(known, stack, pushed);
                    (shared, before.max(stopped).min(nodes.height(shared)))
                });
                if known != Some(joined) {
                    stacks[*next as usize] = Some(joined);
                    open.push(*next);
                }
            }
        }
        // Nothing is known about where the others come from.
        for block in blocks.filter(|block| stacks[*block].is_none()) {
            for event in self.events_of(block) {
                if let Event::Push(root) | Event::Pop(root) = event {
                    needed[*root as usize] = true;
                }
            }
        }
        true
    }
}

/// What a way through a whole block means for the roots.
struct Writes {
    /// For each block the roots written behind its last stop.
    last: Lists,
    /// For each block whether it has a stop.
    stops: Vec<bool>,
}

impl Writes {
    fn of(flow: &Flow<'_>, may_stop: &[bool]) -> Self {
        let mut stops = vec![false; flow.blocks()];
        let mut writes: Vec<(u32, u32)> = Vec::new();
        for (block, stops) in stops.iter_mut().enumerate() {
            let first = writes.len();
            for event in flow.events_of(block) {
                match event {
                    Event::Open(root) | Event::Write(root) => writes.push((block as u32, *root)),
                    Event::Call(callee) if !may_stop[callee.place()] => {}
                    Event::Stop | Event::Call(_) => {
                        *stops = true;
                        writes.truncate(first);
                    }
                    _ => {}
                }
            }
        }
        Self {
            last: Lists::of(flow.blocks(), writes.iter().copied()),
            stops,
        }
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
