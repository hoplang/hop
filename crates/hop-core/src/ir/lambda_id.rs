#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct LambdaId(usize);

impl LambdaId {
    pub fn index(self) -> usize {
        self.0
    }
}

#[derive(Debug, Clone, Copy, Default)]
pub struct LambdaIdCounter(usize);

impl LambdaIdCounter {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn next(&mut self) -> LambdaId {
        let id = LambdaId(self.0);
        self.0 += 1;
        id
    }
}

impl std::fmt::Display for LambdaId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "l{}", self.0)
    }
}
