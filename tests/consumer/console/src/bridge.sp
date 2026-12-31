type Exports {
    pub field run: () ~> Int;
}

fn connect(check: () -> Bool) -> Exports {
    Exports { run: () => if check() { 0 } else { 1 } }
}
