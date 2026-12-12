use std::fmt;

use super::type_error::{TypeError, TypeErrorKind};
use crate::document::DocumentRange;

#[derive(Debug, Clone)]
pub struct Surroundings {
    /// The loop and lambda bodies around the code being checked, outermost
    /// first.
    bodies: Vec<Body>,
    mode: Mode,
    interacts: bool,
}

/// A loop or lambda body around the code being checked.
#[derive(Debug, Clone)]
enum Body {
    Loop {
        variables_outside: usize,
    },
    Lambda {
        variables_outside: usize,
        needs_position: Option<Vec<TypeError>>,
        interacts_outside: bool,
    },
}

#[derive(Debug, Clone, Copy)]
pub enum Mode {
    State,
    Placed,
    Outside(Position),
    Undecided,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Position {
    PureFn,
    MutFn,
    TestFn,
    InitialValue,
    Key,
}

/// A body that runs any number of times for each run of the code around
/// it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RepeatedBody {
    Loop,
    Lambda,
}

impl fmt::Display for RepeatedBody {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            RepeatedBody::Loop => write!(f, "loop"),
            RepeatedBody::Lambda => write!(f, "lambda"),
        }
    }
}

impl Body {
    fn repeated(&self) -> RepeatedBody {
        match self {
            Body::Loop { .. } => RepeatedBody::Loop,
            Body::Lambda { .. } => RepeatedBody::Lambda,
        }
    }
}

impl Surroundings {
    pub fn new(mode: Mode) -> Self {
        Surroundings {
            bodies: Vec::new(),
            mode,
            interacts: matches!(mode, Mode::State | Mode::Outside(Position::MutFn)),
        }
    }

    pub fn mutates(&self) -> bool {
        matches!(self.mode, Mode::Outside(Position::MutFn))
    }

    pub fn tests(&self) -> bool {
        matches!(self.mode, Mode::Outside(Position::TestFn))
    }

    pub fn holds_state(&self) -> bool {
        matches!(self.mode, Mode::State)
    }

    pub fn interacts(&self) -> bool {
        self.interacts
    }

    pub fn set_mode(&mut self, mode: Mode) -> Mode {
        std::mem::replace(&mut self.mode, mode)
    }

    pub fn enter_markup(&mut self) -> Mode {
        match self.mode {
            Mode::State => Mode::State,
            outer @ (Mode::Placed | Mode::Outside(_) | Mode::Undecided) => {
                self.mode = Mode::Placed;
                outer
            }
        }
    }

    pub fn require_position(
        &mut self,
        error: impl FnOnce(Position) -> TypeErrorKind,
        range: &DocumentRange,
        errors: &mut Vec<TypeError>,
    ) {
        match self.mode {
            Mode::State | Mode::Placed => {}
            Mode::Outside(position) => {
                errors.push(TypeError::new(error(position), range.clone()));
            }
            Mode::Undecided => {
                let Some(Body::Lambda {
                    needs_position: Some(needs_position),
                    ..
                }) = self
                    .bodies
                    .iter_mut()
                    .rev()
                    .find(|body| matches!(body, Body::Lambda { .. }))
                else {
                    unreachable!("an undecided mode is the body of an undecided lambda");
                };
                needs_position.push(TypeError::new(error(Position::PureFn), range.clone()));
            }
        }
    }

    pub fn require_state(
        &mut self,
        error: impl FnOnce(Position) -> TypeErrorKind,
        range: &DocumentRange,
        errors: &mut Vec<TypeError>,
    ) {
        match self.mode {
            Mode::State => {}
            Mode::Placed | Mode::Undecided => {
                errors.push(TypeError::new(error(Position::PureFn), range.clone()));
            }
            Mode::Outside(position) => {
                errors.push(TypeError::new(error(position), range.clone()));
            }
        }
    }

    /// Check the code from here up to the matching `exit_loop` as a loop
    /// body, which runs any number of times.
    pub fn enter_loop(&mut self, variables_outside: usize) {
        self.bodies.push(Body::Loop { variables_outside });
    }

    pub fn exit_loop(&mut self) {
        let Some(Body::Loop { .. }) = self.bodies.pop() else {
            panic!("exit_loop without a matching enter_loop");
        };
    }

    /// Check the code from here up to the matching `exit_lambda` as the body
    /// of a lambda, which runs any number of times, in `mode`. Returns
    /// the mode around the lambda.
    pub fn enter_lambda(&mut self, mode: Mode, variables_outside: usize) -> Mode {
        self.bodies.push(Body::Lambda {
            variables_outside,
            needs_position: matches!(mode, Mode::Undecided).then(Vec::new),
            interacts_outside: self.interacts,
        });
        self.interacts |= matches!(mode, Mode::State | Mode::Outside(Position::MutFn));
        self.set_mode(mode)
    }

    /// Leave the body of a lambda, back to the mode `outer` around it.
    pub fn exit_lambda(&mut self, outer: Mode, is_html: Option<bool>, errors: &mut Vec<TypeError>) {
        self.mode = outer;
        let Some(Body::Lambda {
            needs_position,
            interacts_outside,
            ..
        }) = self.bodies.pop()
        else {
            panic!("exit_lambda without a matching enter_lambda");
        };
        self.interacts = interacts_outside;
        if let (Some(needs_position), Some(false)) = (needs_position, is_html) {
            errors.extend(needs_position);
        }
    }

    /// The outermost loop or lambda body around the code being checked, in
    /// which a rest spread would pass on the Html of the parameters it adds
    /// in every run.
    pub fn outermost_body(&self) -> Option<RepeatedBody> {
        self.bodies.first().map(Body::repeated)
    }

    pub fn outermost_body_entered_after(&self, variables_before: usize) -> Option<RepeatedBody> {
        self.bodies
            .iter()
            .find(|body| match body {
                Body::Loop { variables_outside }
                | Body::Lambda {
                    variables_outside, ..
                } => *variables_outside > variables_before,
            })
            .map(Body::repeated)
    }
}
