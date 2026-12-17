#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MarkerKind {
    Open,
    Close,
    Separator,
    IslandOpen,
    IslandClose,
}

impl MarkerKind {
    pub fn data(self) -> &'static str {
        match self {
            MarkerKind::Open => "[",
            MarkerKind::Close => "]",
            MarkerKind::Separator => "",
            MarkerKind::IslandOpen => "(",
            MarkerKind::IslandClose => ")",
        }
    }
}
