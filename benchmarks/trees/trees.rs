enum Tree {
    Leaf,
    Node(Box<Tree>, Box<Tree>),
}

fn make(depth: i32) -> Tree {
    if depth == 0 { Tree::Leaf } else { Tree::Node(Box::new(make(depth - 1)), Box::new(make(depth - 1))) }
}

fn count(tree: &Tree) -> i32 {
    match tree {
        Tree::Leaf => 1,
        Tree::Node(l, r) => count(l) + count(r),
    }
}

fn main() {
    let kept = make(18);
    let mut total = 0;
    for _ in 0..60 {
        total += count(&make(16));
    }
    println!("{}", total + count(&kept));
}
