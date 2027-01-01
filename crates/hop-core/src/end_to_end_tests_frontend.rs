use crate::ir::browser::island::{Focus, IslandBrowser, Keydown};
use crate::ir::browser::observation::{Snapshot, Target};
use crate::ir::flat_program::FlatProgram;
use crate::ir::flat_program_generator::{random_entrypoint_args, random_program_with_test_page};
use crate::ir::flat_to_js::{island_module, island_program, release_module, release_runtime};
use crate::ir::frontend_reference::emit_reference;
use crate::ir::ir_page::IrPage;
use crate::ir::runtime::eval_error::EvalError;
use crate::ir::runtime::flat_evaluator::{Limits, evaluate_page};
use crate::ir::runtime::value::Value;
use crate::ir::runtime::value_builder::ValueBuilder;
use crate::ir::{DocumentShell, IslandInjection, insert_html_markers, optimize_flat};
use crate::session::Session;
use crate::symbols::attribute_name::AttributeName;
use expect_test::{Expect, expect};
use indoc::indoc;
use rooted_paths::RootContainedFilePath;
use std::fmt::Write as _;
use std::sync::Mutex;
use std::sync::atomic::{AtomicUsize, Ordering};

enum Event {
    Click(usize),
    Keydown(usize, Keydown),
    FocusIn(usize),
    FocusOut(usize),
    TakeFocus(usize),
    Advance(u64),
    Input(usize, &'static str),
    InputUtf16(usize, &'static [u16]),
}

fn check(
    source: &str,
    args: impl FnOnce(&ValueBuilder<'_>) -> Vec<(&'static str, Value<'static>)>,
    events: &[Event],
    expected: Expect,
) {
    let path = RootContainedFilePath::new("main.hop").unwrap();
    let mut session = Session::new();
    session.update_hop_document(&path, source.to_string());
    let diagnostics = session.diagnostics();
    assert!(diagnostics.is_empty(), "{diagnostics:?}");
    let (program, pages) = session.compile_flat(None, None);
    let program = insert_html_markers(program);
    let args: Vec<(AttributeName, Value<'static>)> = args(&ValueBuilder::new(&program.types))
        .into_iter()
        .map(|(name, value)| (AttributeName::parse(name).unwrap(), value))
        .collect();
    let page = pages
        .iter()
        .find(|page| page.name.as_str() == "Test")
        .expect("the source declares a page Test");
    let out = hydrate(&program, page, &args, events, false);
    let optimized = optimize_flat(program);
    assert_eq!(
        hydrate(&optimized, page, &args, events, true),
        out,
        "the optimized page renders differently"
    );
    expected.assert_eq(&out);
}

static BROWSER: Mutex<Option<IslandBrowser>> = Mutex::new(None);

static NEXT_MODULE: AtomicUsize = AtomicUsize::new(0);

const RUNTIME_SRC: &str = "/hop/runtime.js";

struct Served {
    html: String,
    module: Option<String>,
    assets: Vec<(String, String)>,
}

fn serve(
    server: &FlatProgram,
    client: &FlatProgram,
    page: &IrPage,
    args: &[(AttributeName, Value<'static>)],
    release: bool,
) -> Result<Served, EvalError> {
    let module = island_program(client.clone(), page).map(|(client, islands)| {
        let source = format!("{}$.start(islands);\n", island_module(client, &islands));
        match release {
            true => release_module(&source),
            false => source,
        }
    });
    let module_path = format!("Test-{}.js", NEXT_MODULE.fetch_add(1, Ordering::Relaxed));
    let module_src = format!("/{module_path}");
    let shell = DocumentShell::new(
        None,
        None,
        module.as_ref().map(|_| IslandInjection::Release {
            runtime_src: RUNTIME_SRC,
            module_src: &module_src,
        }),
    );
    let html = evaluate_page(
        server,
        std::slice::from_ref(page),
        &page.name,
        args.iter().cloned().collect(),
        Some(&shell),
        Limits::FUZZ,
    )?;
    let mut assets = vec![(RUNTIME_SRC[1..].to_string(), release_runtime())];
    assets.extend(module.clone().map(|module| (module_path, module)));
    Ok(Served {
        html,
        module,
        assets,
    })
}

fn hydrate(
    program: &FlatProgram,
    page: &IrPage,
    args: &[(AttributeName, Value<'static>)],
    events: &[Event],
    optimized: bool,
) -> String {
    let Served {
        html,
        module,
        assets,
    } = serve(program, program, page, args, false)
        .unwrap_or_else(|error| panic!("the server failed: {error}\n\nFlat:\n{program}"));
    let reference = emit_reference(program, page.body);
    let context = || {
        format!(
            "optimized: {optimized}\n\nFlat:\n{program}\nHTML:\n{html}\n\nModule:\n{}\nReference JS:\n{reference}",
            module.as_deref().unwrap_or("none")
        )
    };
    let agreed = |outcome: Result<Option<Snapshot>, String>, steps: &[String]| match outcome {
        Ok(Some(snapshot)) => snapshot,
        Ok(None) => panic!(
            "hydrated, after {steps:?}: the pages ran out of a budget\n\n{}",
            context()
        ),
        Err(error) => panic!("hydrated, after {steps:?}: {error}\n\n{}", context()),
    };
    let mut browser = BROWSER.lock().unwrap_or_else(|poisoned| {
        BROWSER.clear_poison();
        let mut browser = poisoned.into_inner();
        *browser = None;
        browser
    });
    let browser = browser.get_or_insert_with(IslandBrowser::start);
    let mut steps = Vec::new();
    let mut snapshot: Snapshot = agreed(browser.load(&html, &assets, &reference, args), &steps);
    let mut out = format!("-- render --\n{}", snapshot.description);
    for event in events {
        let tag = |label: usize| {
            snapshot
                .targets
                .iter()
                .find(|target| target.label == label)
                .unwrap_or_else(|| panic!("e{label} is not shown"))
                .tag
                .clone()
        };
        let (step, outcome) = match *event {
            Event::Click(label) => (
                format!("-- click {}@e{label} --", tag(label)),
                browser.click(label),
            ),
            Event::Keydown(label, ref keydown) => {
                let mut flags = String::new();
                for (name, set) in [
                    ("shift", keydown.shift_key),
                    ("ctrl", keydown.ctrl_key),
                    ("alt", keydown.alt_key),
                    ("meta", keydown.meta_key),
                    ("repeat", keydown.repeat),
                    ("composing", keydown.is_composing),
                ] {
                    if set {
                        write!(flags, " +{name}").unwrap();
                    }
                }
                (
                    format!(
                        "-- keydown {:?} {:?}{flags} on {}@e{label} --",
                        keydown.key,
                        keydown.code,
                        tag(label)
                    ),
                    browser.press(label, keydown),
                )
            }
            Event::Input(label, text) => (
                format!("-- type {text:?} into {}@e{label} --", tag(label)),
                browser.type_into(label, &text.encode_utf16().collect::<Vec<_>>()),
            ),
            Event::InputUtf16(label, units) => (
                format!(
                    "-- type UTF-16 {units:04x?} into {}@e{label} --",
                    tag(label)
                ),
                browser.type_into(label, units),
            ),
            Event::TakeFocus(label) => (
                format!(
                    "-- move focus to {}@e{label} in the live page --",
                    tag(label)
                ),
                browser.take_focus(label),
            ),
            Event::FocusIn(label) => (
                format!("-- focusin on {}@e{label} --", tag(label)),
                browser.focus(label, Focus::In),
            ),
            Event::FocusOut(label) => (
                format!("-- focusout on {}@e{label} --", tag(label)),
                browser.focus(label, Focus::Out),
            ),
            Event::Advance(ms) => (format!("-- advance {ms}ms --"), browser.advance(ms)),
        };
        steps.push(step.clone());
        snapshot = agreed(outcome, &steps);
        out.push_str(&format!("{step}\n{}", snapshot.description));
    }
    out
}

const TYPED: &[&str] = &["", "A", "AB", "<b>", "a\"b'c", "line\nbreak\r", "é", "a😀b"];

const PRESSED: &[(&str, &str)] = &[
    ("Enter", "Enter"),
    ("Escape", "Escape"),
    ("a", "KeyA"),
    ("A", "KeyA"),
    ("ArrowDown", "ArrowDown"),
    (" ", "Space"),
    ("Process", "KeyB"),
];

const MAX_SEED_BYTES: u32 = 16_384;

#[test]
#[ignore = "needs chromium"]
fn fuzz_server_rendered_islands_follow_the_reference() {
    let mut browser = IslandBrowser::start();
    arbtest::arbtest(|u| {
        let optimize_server: bool = u.arbitrary()?;
        let optimize_client: bool = u.arbitrary()?;
        let release: bool = u.arbitrary()?;
        let choices: [u8; 10] = u.arbitrary()?;
        let flat = insert_html_markers(random_program_with_test_page(u));
        let (_, args) = random_entrypoint_args(&flat, u)?.swap_remove(0);
        let page = &IrPage::for_entrypoints(&flat)[0];
        let server = match optimize_server {
            true => optimize_flat(flat.clone()),
            false => flat.clone(),
        };
        let client = match optimize_client {
            true => optimize_flat(flat.clone()),
            false => flat.clone(),
        };
        let args: Vec<(AttributeName, Value<'static>)> = flat.entrypoints[page.body.index()]
            .parameters
            .iter()
            .map(|param| (param.name().clone(), args[param.name()].clone()))
            .collect();
        let Ok(Served {
            html,
            module,
            assets,
        }) = serve(&server, &client, page, &args, release)
        else {
            return Ok(());
        };
        let reference = emit_reference(&flat, page.body);
        let context = || {
            format!(
                "optimize server: {optimize_server}, optimize client: {optimize_client}, release: {release}\n\nFlat:\n{flat}\nHTML:\n{html}\n\nModule:\n{}\nReference JS:\n{reference}",
                module.as_deref().unwrap_or("none")
            )
        };
        let agreed = |outcome: Result<Option<Snapshot>, String>, steps: &[String]| {
            outcome.unwrap_or_else(|error| panic!("after {steps:?}: {error}\n\n{}", context()))
        };
        let mut steps = vec!["render".to_string()];
        let Some(mut snapshot) = agreed(browser.load(&html, &assets, &reference, &args), &steps)
        else {
            return Ok(());
        };
        for (position, choice) in choices.into_iter().enumerate() {
            let typeable: Vec<&Target> = snapshot
                .targets
                .iter()
                .filter(|target| target.typeable)
                .collect();
            let clickable: Vec<&Target> = snapshot
                .targets
                .iter()
                .filter(|target| target.clickable)
                .collect();
            let pressable: Vec<&Target> = snapshot
                .targets
                .iter()
                .filter(|target| target.pressable)
                .collect();
            let focusable: Vec<&Target> = snapshot
                .targets
                .iter()
                .filter(|target| target.focusable)
                .collect();
            let outcome = if position == choices.len() / 2 {
                steps.push("navigate".to_string());
                browser.load(&html, &assets, &reference, &args)
            } else if choice % 4 == 0 && !typeable.is_empty() {
                let label = typeable[usize::from(choice / 4) % typeable.len()].label;
                let text = TYPED[usize::from(choice / 16) % TYPED.len()];
                steps.push(format!("type {text:?} into e{label}"));
                browser.type_into(label, &text.encode_utf16().collect::<Vec<_>>())
            } else if choice % 4 == 1
                && let Some(due) = snapshot.next_due
            {
                steps.push(format!("advance {due}ms"));
                browser.advance(due)
            } else if choice % 4 == 2 && !pressable.is_empty() {
                let label = pressable[usize::from(choice / 4) % pressable.len()].label;
                let (key, code) = PRESSED[usize::from(choice / 16) % PRESSED.len()];
                let keydown = Keydown {
                    key,
                    code,
                    shift_key: choice & 0x80 != 0,
                    ctrl_key: choice & 0x40 != 0,
                    alt_key: choice & 0x20 != 0,
                    meta_key: choice & 0x10 != 0,
                    repeat: choice & 0x08 != 0,
                    is_composing: choice & 0x04 != 0,
                };
                steps.push(format!("press {keydown:?} on e{label}"));
                browser.press(label, &keydown)
            } else if choice % 8 == 3 && !focusable.is_empty() {
                let label = focusable[usize::from(choice / 16) % focusable.len()].label;
                let kind = match choice & 0x08 != 0 {
                    true => Focus::In,
                    false => Focus::Out,
                };
                steps.push(format!("{kind:?} on e{label}"));
                browser.focus(label, kind)
            } else if !clickable.is_empty() {
                let label = clickable[usize::from(choice) % clickable.len()].label;
                steps.push(format!("click e{label}"));
                browser.click(label)
            } else {
                break;
            };
            let Some(next) = agreed(outcome, &steps) else {
                return Ok(());
            };
            snapshot = next;
        }
        Ok(())
    })
    .size_max(MAX_SEED_BYTES);
}

#[test]
#[ignore = "needs chromium"]
fn a_keydown_handler_takes_the_key_the_code_and_the_flags() {
    check(
        indoc! {r#"
            fn flag(set: Bool, name: String) -> String {
              match set {true => " +".concat(name), false => ""}
            }

            fn describe(event: KeyboardEvent) -> String {
              event.key
                .concat(" ")
                .concat(event.code)
                .concat(flag(event.shift_key, "shift"))
                .concat(flag(event.ctrl_key, "ctrl"))
                .concat(flag(event.alt_key, "alt"))
                .concat(flag(event.meta_key, "meta"))
                .concat(flag(event.repeat, "repeat"))
                .concat(flag(event.is_composing, "composing"))
            }

            page Test {
              state fn body() -> Html {
                let (last, set_last) = create_state("");
                <div tabindex="0" on:keydown={mut |event| set_last(|_| describe(event))}>
                  {last}
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Keydown(
                1,
                Keydown {
                    key: "Enter",
                    code: "Enter",
                    ..Keydown::default()
                },
            ),
            Event::Keydown(
                1,
                Keydown {
                    key: "A",
                    code: "KeyA",
                    shift_key: true,
                    ctrl_key: true,
                    alt_key: true,
                    meta_key: true,
                    repeat: true,
                    is_composing: true,
                },
            ),
        ],
        expect![[r#"
            -- render --
            <div@e1 tabindex="0"/>
            -- keydown "Enter" "Enter" on div@e1 --
            <div@e1 tabindex="0">Enter Enter</div>
            -- keydown "A" "KeyA" +shift +ctrl +alt +meta +repeat +composing on div@e1 --
            <div@e1 tabindex="0">A KeyA +shift +ctrl +alt +meta +repeat +composing</div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_keydown_reaches_the_handlers_around_its_target_until_one_stops_propagation() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (inner, set_inner) = create_state("");
                let (outer, set_outer) = create_state("");
                <div on:keydown={mut |event| set_outer(|curr| curr.concat(event.key))}>
                  <input on:keydown={mut |event| {
                    set_inner(|curr| curr.concat(event.key));
                    match event.key {
                      "Escape" => event.stop_propagation(),
                      _ => (),
                    }
                  }}/>
                  <b>{inner}</b>
                  <i>{outer}</i>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Keydown(
                2,
                Keydown {
                    key: "A",
                    code: "KeyA",
                    ..Keydown::default()
                },
            ),
            Event::Keydown(
                2,
                Keydown {
                    key: "Escape",
                    code: "Escape",
                    ..Keydown::default()
                },
            ),
            Event::Keydown(
                3,
                Keydown {
                    key: "B",
                    code: "KeyB",
                    ..Keydown::default()
                },
            ),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2/>
              <b@e3/>
              <i@e4/>
            </div>
            -- keydown "A" "KeyA" on input@e2 --
            <div@e1>
              <input@e2/>
              <b@e3>A</b>
              <i@e4>A</i>
            </div>
            -- keydown "Escape" "Escape" on input@e2 --
            <div@e1>
              <input@e2/>
              <b@e3>AEscape</b>
              <i@e4>A</i>
            </div>
            -- keydown "B" "KeyB" on b@e3 --
            <div@e1>
              <input@e2/>
              <b@e3>AEscape</b>
              <i@e4>AB</i>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_keydown_handler_forwarded_through_a_rest_parameter_runs() {
    check(
        indoc! {r#"
            fn Field(...rest: HtmlInputParams) -> Html {
              <input ...rest/>
            }

            page Test {
              state fn body() -> Html {
                let (keys, set_keys) = create_state("");
                <>
                  <Field on:keydown={mut |event| set_keys(|curr| curr.concat(event.key))}/>
                  <b>{keys}</b>
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Keydown(
                1,
                Keydown {
                    key: "A",
                    code: "KeyA",
                    ..Keydown::default()
                },
            ),
            Event::Keydown(
                1,
                Keydown {
                    key: "Enter",
                    code: "Enter",
                    ..Keydown::default()
                },
            ),
        ],
        expect![[r#"
            -- render --
            <input@e1/>
            <b@e2/>
            -- keydown "A" "KeyA" on input@e1 --
            <input@e1/>
            <b@e2>A</b>
            -- keydown "Enter" "Enter" on input@e1 --
            <input@e1/>
            <b@e2>AEnter</b>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_keydown_listener_hears_keys_pressed_anywhere_unless_a_handler_stops_them() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (heard, set_heard) = create_state("");
                create_keydown_listener(mut |event| set_heard(|curr| curr.concat(event.key)));
                <div>
                  <input/>
                  <input on:keydown={mut |event| match event.key {
                    "Escape" => event.stop_propagation(),
                    _ => (),
                  }}/>
                  <b>{heard}</b>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Keydown(
                2,
                Keydown {
                    key: "A",
                    code: "KeyA",
                    ..Keydown::default()
                },
            ),
            Event::Keydown(
                3,
                Keydown {
                    key: "B",
                    code: "KeyB",
                    ..Keydown::default()
                },
            ),
            Event::Keydown(
                3,
                Keydown {
                    key: "Escape",
                    code: "Escape",
                    ..Keydown::default()
                },
            ),
            Event::Keydown(
                4,
                Keydown {
                    key: "Escape",
                    code: "Escape",
                    ..Keydown::default()
                },
            ),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2/>
              <input@e3/>
              <b@e4/>
            </div>
            -- keydown "A" "KeyA" on input@e2 --
            <div@e1>
              <input@e2/>
              <input@e3/>
              <b@e4>A</b>
            </div>
            -- keydown "B" "KeyB" on input@e3 --
            <div@e1>
              <input@e2/>
              <input@e3/>
              <b@e4>AB</b>
            </div>
            -- keydown "Escape" "Escape" on input@e3 --
            <div@e1>
              <input@e2/>
              <input@e3/>
              <b@e4>AB</b>
            </div>
            -- keydown "Escape" "Escape" on b@e4 --
            <div@e1>
              <input@e2/>
              <input@e3/>
              <b@e4>ABEscape</b>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_keydown_listener_in_an_arm_stops_when_the_arm_goes_away() {
    check(
        indoc! {r#"
            state fn Menu(close: MutFn[Tuple[]]) -> Html {
              create_keydown_listener(mut |event| match event.key {
                "Escape" => close(),
                _ => (),
              });
              <ul><li>A</li></ul>
            }

            page Test {
              state fn body() -> Html {
                let (open, set_open) = create_state(true);
                let (pressed, set_pressed) = create_state(0);
                create_keydown_listener(mut |_| set_pressed(|curr| curr + 1));
                <div>
                  <button on:click={mut |_| set_open(|_| true)}>open</button>
                  <b>{pressed.to_string()}</b>
                  {match open {
                    true => <Menu close={mut || set_open(|_| false)}/>,
                    false => <></>,
                  }}
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Keydown(
                3,
                Keydown {
                    key: "Escape",
                    code: "Escape",
                    ..Keydown::default()
                },
            ),
            Event::Keydown(
                3,
                Keydown {
                    key: "Escape",
                    code: "Escape",
                    ..Keydown::default()
                },
            ),
            Event::Click(2),
            Event::Keydown(
                3,
                Keydown {
                    key: "Escape",
                    code: "Escape",
                    ..Keydown::default()
                },
            ),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2>open</button>
              <b@e3>0</b>
              <ul@e4>
                <li@e5>A</li>
              </ul>
            </div>
            -- keydown "Escape" "Escape" on b@e3 --
            <div@e1>
              <button@e2>open</button>
              <b@e3>1</b>
            </div>
            -- keydown "Escape" "Escape" on b@e3 --
            <div@e1>
              <button@e2>open</button>
              <b@e3>2</b>
            </div>
            -- click button@e2 --
            <div@e1>
              <button@e2>open</button>
              <b@e3>2</b>
              <ul@e6>
                <li@e7>A</li>
              </ul>
            </div>
            -- keydown "Escape" "Escape" on b@e3 --
            <div@e1>
              <button@e2>open</button>
              <b@e3>3</b>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_that_stops_propagation_keeps_the_handlers_around_it_from_running() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (inner, set_inner) = create_state(0);
                let (outer, set_outer) = create_state(0);
                <div on:click={mut |_| set_outer(|curr| curr + 1)}>
                  <button on:click={mut |event| {
                    set_inner(|curr| curr + 1);
                    match inner < 1 {
                      true => event.stop_propagation(),
                      false => (),
                    }
                  }}>
                    {inner.to_string()}
                  </button>
                  <b>{outer.to_string()}</b>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(2), Event::Click(3)],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2>0</button>
              <b@e3>0</b>
            </div>
            -- click button@e2 --
            <div@e1>
              <button@e2>1</button>
              <b@e3>0</b>
            </div>
            -- click button@e2 --
            <div@e1>
              <button@e2>2</button>
              <b@e3>1</b>
            </div>
            -- click b@e3 --
            <div@e1>
              <button@e2>2</button>
              <b@e3>2</b>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_click_handler_forwarded_through_rests_runs_on_click() {
    check(
        indoc! {r#"
            fn Button(...rest: Omit[HtmlButtonParams, "children"]) -> Html {
              <button ...rest>go</button>
            }

            fn Primary(...rest: Omit[Params[Button], "class"]) -> Html {
              <Button class="primary" ...rest/>
            }

            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                <>
                  <Primary on:click={mut |_| set_count(|curr| curr + 1)}/>
                  <Primary/>
                  <b>{count.to_string()}</b>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1 class="primary">go</button>
            <button@e2 class="primary">go</button>
            <b@e3>0</b>
            -- click button@e1 --
            <button@e1 class="primary">go</button>
            <button@e2 class="primary">go</button>
            <b@e3>1</b>
            -- click button@e1 --
            <button@e1 class="primary">go</button>
            <button@e2 class="primary">go</button>
            <b@e3>2</b>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_state_function_with_a_type_parameter_keeps_a_state_for_each_call() {
    check(
        indoc! {r#"
            record Item {
              label: String,
            }

            state fn Rows[T](
              items: Array[T],
              row: Fn[T, Html],
              ...rest: Omit[HtmlUlParams, "children"],
            ) -> Html {
              let (clicks, set_clicks) = create_state(0);
              <ul ...rest>
                <li>
                  <button on:click={mut |_| set_clicks(|curr| curr + 1)}>{clicks.to_string()}</button>
                </li>
                {for item in items { <li>{row(item)}</li> }}
              </ul>
            }

            page Test {
              state fn body() -> Html {
                <>
                  <Rows class="items" items={[Item {label: "A"}]} row={|item| <b>{item.label}</b>}/>
                  <Rows items={[1, 2]} row={|n| <i>{n.to_string()}</i>}/>
                  <Rows items={[3]} row={|n| <i>{n.to_string()}</i>}/>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(3), Event::Click(8), Event::Click(8)],
        expect![[r#"
            -- render --
            <ul@e1 class="items">
              <li@e2>
                <button@e3>0</button>
              </li>
              <li@e4>
                <b@e5>A</b>
              </li>
            </ul>
            <ul@e6>
              <li@e7>
                <button@e8>0</button>
              </li>
              <li@e9>
                <i@e10>1</i>
              </li>
              <li@e11>
                <i@e12>2</i>
              </li>
            </ul>
            <ul@e13>
              <li@e14>
                <button@e15>0</button>
              </li>
              <li@e16>
                <i@e17>3</i>
              </li>
            </ul>
            -- click button@e3 --
            <ul@e1 class="items">
              <li@e2>
                <button@e3>1</button>
              </li>
              <li@e4>
                <b@e5>A</b>
              </li>
            </ul>
            <ul@e6>
              <li@e7>
                <button@e8>0</button>
              </li>
              <li@e9>
                <i@e10>1</i>
              </li>
              <li@e11>
                <i@e12>2</i>
              </li>
            </ul>
            <ul@e13>
              <li@e14>
                <button@e15>0</button>
              </li>
              <li@e16>
                <i@e17>3</i>
              </li>
            </ul>
            -- click button@e8 --
            <ul@e1 class="items">
              <li@e2>
                <button@e3>1</button>
              </li>
              <li@e4>
                <b@e5>A</b>
              </li>
            </ul>
            <ul@e6>
              <li@e7>
                <button@e8>1</button>
              </li>
              <li@e9>
                <i@e10>1</i>
              </li>
              <li@e11>
                <i@e12>2</i>
              </li>
            </ul>
            <ul@e13>
              <li@e14>
                <button@e15>0</button>
              </li>
              <li@e16>
                <i@e17>3</i>
              </li>
            </ul>
            -- click button@e8 --
            <ul@e1 class="items">
              <li@e2>
                <button@e3>1</button>
              </li>
              <li@e4>
                <b@e5>A</b>
              </li>
            </ul>
            <ul@e6>
              <li@e7>
                <button@e8>2</button>
              </li>
              <li@e9>
                <i@e10>1</i>
              </li>
              <li@e11>
                <i@e12>2</i>
              </li>
            </ul>
            <ul@e13>
              <li@e14>
                <button@e15>0</button>
              </li>
              <li@e16>
                <i@e17>3</i>
              </li>
            </ul>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_state_of_a_loop_without_a_key_follows_the_index() {
    check(
        indoc! {r#"
            state fn Counter(label: String) -> Html {
              let (count, set_count) = create_state(0);
              let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
              
              <button on:click={incr_count}>
                {label}:{count.to_string()}
              </button>
            }
            
            page Test {
              state fn body() -> Html {
                let (reversed, set_reversed) = create_state(false);
                let reverse = mut |_: PointerEvent| set_reversed(|curr| !curr);
                let ids = match reversed {
                  true => [2, 1],
                  false => [1, 2],
                };
                
                <>
                  <b on:click={reverse}>flip</b>
                  {for id in ids {
                    <Counter label={id.to_string()}/>
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <button@e2>1:0</button>
            <button@e3>2:0</button>
            -- click button@e2 --
            <b@e1>flip</b>
            <button@e2>1:1</button>
            <button@e3>2:0</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <button@e2>2:1</button>
            <button@e3>1:0</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_and_an_element_of_a_call_in_an_arm_start_over_when_the_match_takes_the_arm_again() {
    check(
        indoc! {r#"
            state fn Counter() -> Html {
              let (count, set_count) = create_state(0);
              let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
              
              <button on:click={incr_count}>
                {count.to_string()}
              </button>
            }
            
            page Test {
              state fn body() -> Html {
                let (open, set_open) = create_state(true);
                let toggle_open = mut |_: PointerEvent| set_open(|curr| !curr);
                
                <>
                  <b on:click={toggle_open}>toggle</b>
                  {match open {
                    true => <Counter/>,
                    false => <i>closed</i>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(2),
            Event::Click(1),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <b@e1>toggle</b>
            <button@e2>0</button>
            -- click button@e2 --
            <b@e1>toggle</b>
            <button@e2>1</button>
            -- click button@e2 --
            <b@e1>toggle</b>
            <button@e2>2</button>
            -- click b@e1 --
            <b@e1>toggle</b>
            <i@e3>closed</i>
            -- click b@e1 --
            <b@e1>toggle</b>
            <button@e4>0</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_element_bound_outside_a_match_keeps_its_identity_in_each_arm() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(true);
                let toggle_on = mut |_: PointerEvent| set_on(|curr| !curr);
                let field = <input/>;
                
                <>
                  <button on:click={toggle_on}>toggle</button>
                  {match on {
                    true => <div>{field}</div>,
                    false => <p>{field}</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>toggle</button>
            <div@e2>
              <input@e3/>
            </div>
            -- click button@e1 --
            <button@e1>toggle</button>
            <p@e4>
              <input@e3/>
            </p>
            -- click button@e1 --
            <button@e1>toggle</button>
            <div@e5>
              <input@e3/>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_click_runs_the_handlers_of_the_elements_around_it_innermost_first() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (clicked, set_clicked) = create_state("none");
                let (inner, set_inner) = create_state(0);
                let div_click = mut |_: PointerEvent| set_clicked(|_| "div");
                let btn_click = mut |_: PointerEvent| {
                  set_clicked(|_| "button");
                  set_inner(|curr| curr + 1)
                };
                
                <div on:click={div_click}>
                  <button on:click={btn_click}>
                    {clicked} {inner.to_string()}
                  </button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(1)],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2>none 0</button>
            </div>
            -- click button@e2 --
            <div@e1>
              <button@e2>div 1</button>
            </div>
            -- click div@e1 --
            <div@e1>
              <button@e2>div 1</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_element_a_match_hides_keeps_its_identity_while_it_is_evaluated() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (shown, set_shown) = create_state(true);
                let toggle_shown = mut |_: PointerEvent| set_shown(|curr| !curr);
                let field = <input/>;
                
                <>
                  <button on:click={toggle_shown}>toggle</button>
                  {match shown {
                    true => <div>{field}</div>,
                    false => <p>hidden</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>toggle</button>
            <div@e2>
              <input@e3/>
            </div>
            -- click button@e1 --
            <button@e1>toggle</button>
            <p@e4>hidden</p>
            -- click button@e1 --
            <button@e1>toggle</button>
            <div@e5>
              <input@e3/>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_a_match_hides_keeps_its_value_while_it_is_evaluated() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (shown, set_shown) = create_state(true);
                let (count, set_count) = create_state(0);
                let toggle_shown = mut |_: PointerEvent| set_shown(|curr| !curr);
                let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
                
                <>
                  <b on:click={toggle_shown}>toggle</b>
                  {match shown {
                    true => <button on:click={incr_count}>{count.to_string()}</button>,
                    false => <p>hidden</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>toggle</b>
            <button@e2>0</button>
            -- click button@e2 --
            <b@e1>toggle</b>
            <button@e2>1</button>
            -- click b@e1 --
            <b@e1>toggle</b>
            <p@e3>hidden</p>
            -- click b@e1 --
            <b@e1>toggle</b>
            <button@e4>1</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_that_writes_in_one_arm_of_a_match_writes_nothing_in_the_other() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                let incr = mut |_: PointerEvent| match count < 1 {
                  true => set_count(|curr| curr + 1),
                  false => (),
                };
                
                <button on:click={incr}>
                  {count.to_string()}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            -- click button@e1 --
            <button@e1>1</button>
            -- click button@e1 --
            <button@e1>1</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_match_on_int_and_string_literals_takes_the_arm_of_the_current_value() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                let word = match count {
                  0 => "zero",
                  1 => "one",
                  _ => "many",
                };
                <button on:click={mut |_| set_count(|curr| curr + 1)}>
                  {match word {
                    "zero" => <i>{word}</i>,
                    _ => <b>{word}</b>,
                  }}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>
              <i@e2>zero</i>
            </button>
            -- click button@e1 --
            <button@e1>
              <b@e3>one</b>
            </button>
            -- click button@e1 --
            <button@e1>
              <b@e3>many</b>
            </button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_click_on_an_element_without_a_handler_runs_the_handlers_around_it() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
                
                <>
                  <button on:click={incr_count}>
                    <b>
                      {count.to_string()}
                    </b>
                  </button>
                  <p>no handler</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(3)],
        expect![[r#"
            -- render --
            <button@e1>
              <b@e2>0</b>
            </button>
            <p@e3>no handler</p>
            -- click b@e2 --
            <button@e1>
              <b@e2>1</b>
            </button>
            <p@e3>no handler</p>
            -- click p@e3 --
            <button@e1>
              <b@e2>1</b>
            </button>
            <p@e3>no handler</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_takes_its_initial_value_only_when_it_is_first_bound() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (a, set_a) = create_state(1);
                let (b, set_b) = create_state(a * 10);
                let incr_a = mut |_: PointerEvent| set_a(|curr| curr + 1);
                let incr_b = mut |_: PointerEvent| set_b(|curr| curr + 1);
                
                <>
                  <button on:click={incr_a}>
                    {a.to_string()}
                  </button>
                  <button on:click={incr_b}>
                    {b.to_string()}
                  </button>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>1</button>
            <button@e2>10</button>
            -- click button@e1 --
            <button@e1>2</button>
            <button@e2>10</button>
            -- click button@e2 --
            <button@e1>2</button>
            <button@e2>11</button>
            -- click button@e1 --
            <button@e1>3</button>
            <button@e2>11</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_keeps_its_value_when_the_argument_its_initial_value_reads_changes() {
    check(
        indoc! {r#"
            state fn Counter(start: Int) -> Html {
              let (count, set_count) = create_state(start);
              let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
              
              <button on:click={incr_count}>
                {start.to_string()}/{count.to_string()}
              </button>
            }
            page Test {
              state fn body() -> Html {
                let (base, set_base) = create_state(0);
                let incr_base = mut |_: PointerEvent| set_base(|curr| curr + 100);
                
                <>
                  <b on:click={incr_base}>incr</b>
                  <Counter start={base}/>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>incr</b>
            <button@e2>0/0</button>
            -- click button@e2 --
            <b@e1>incr</b>
            <button@e2>0/1</button>
            -- click b@e1 --
            <b@e1>incr</b>
            <button@e2>100/1</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn each_application_of_a_lambda_has_states_of_its_own_and_shares_the_states_it_captures() {
    check(
        indoc! {r#"
            fn Twice(row: StateFn[Html]) -> Html {
              <>
                {row()}
                {row()}
              </>
            }
            
            page Test {
              state fn body() -> Html {
                let (outer, set_outer) = create_state(0);
                
                <Twice row={state || {
                  let (inner, set_inner) = create_state(0);
                  let incr_both = mut |_: PointerEvent| {
                    set_inner(|curr| curr + 1);
                    set_outer(|curr| curr + 1)
                  };
                  
                  <button on:click={incr_both}>
                    {inner.to_string()}/{outer.to_string()}
                  </button>
                }}/>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(2), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0/0</button>
            <button@e2>0/0</button>
            -- click button@e2 --
            <button@e1>0/1</button>
            <button@e2>1/1</button>
            -- click button@e2 --
            <button@e1>0/2</button>
            <button@e2>2/2</button>
            -- click button@e1 --
            <button@e1>1/3</button>
            <button@e2>2/3</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_bound_in_an_arm_starts_over_when_the_match_takes_the_arm_again() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (left, set_left) = create_state(true);
                let toggle_left = mut |_: PointerEvent| set_left(|curr| !curr);
                
                <>
                  <b on:click={toggle_left}>switch</b>
                  {match left {
                    true => {
                      let (count, set_count) = create_state(0);
                      let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
                      
                      <button on:click={incr_count}>
                        left {count.to_string()}
                      </button>
                    },
                    false => {
                      let (count, set_count) = create_state(100);
                      let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
                      
                      <button on:click={incr}>
                        right {count.to_string()}
                      </button>
                    },
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(2),
            Event::Click(1),
            Event::Click(3),
            Event::Click(1),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <b@e1>switch</b>
            <button@e2>left 0</button>
            -- click button@e2 --
            <b@e1>switch</b>
            <button@e2>left 1</button>
            -- click button@e2 --
            <b@e1>switch</b>
            <button@e2>left 2</button>
            -- click b@e1 --
            <b@e1>switch</b>
            <button@e3>right 100</button>
            -- click button@e3 --
            <b@e1>switch</b>
            <button@e3>right 101</button>
            -- click b@e1 --
            <b@e1>switch</b>
            <button@e4>left 0</button>
            -- click b@e1 --
            <b@e1>switch</b>
            <button@e5>right 100</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_bound_in_a_loop_follows_its_key_and_starts_over_when_the_key_comes_back() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (ids, set_ids) = create_state([1, 2]);
                let flip = mut |_: PointerEvent| set_ids(|_| [2, 1]);
                let drop = mut |_: PointerEvent| set_ids(|_| [2]);
                
                <>
                  <b on:click={flip}>
                    flip
                  </b>
                  <i on:click={drop}>
                    drop
                  </i>
                  {for id in ids key id {
                    let (count, set_count) = create_state(0);
                    let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
                    
                    <button on:click={incr_count}>
                      {id.to_string()}:{count.to_string()}
                    </button>
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(3),
            Event::Click(1),
            Event::Click(2),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <i@e2>drop</i>
            <button@e3>1:0</button>
            <button@e4>2:0</button>
            -- click button@e3 --
            <b@e1>flip</b>
            <i@e2>drop</i>
            <button@e3>1:1</button>
            <button@e4>2:0</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <i@e2>drop</i>
            <button@e4>2:0</button>
            <button@e3>1:1</button>
            -- click i@e2 --
            <b@e1>flip</b>
            <i@e2>drop</i>
            <button@e4>2:0</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <i@e2>drop</i>
            <button@e4>2:0</button>
            <button@e5>1:0</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_loop_that_is_all_an_element_holds_adds_an_item_after_those_it_keeps() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (ids, set_ids) = create_state([1, 2]);
                let add = mut |_: PointerEvent| set_ids(|curr| curr.concat([3]));
                <>
                  <button on:click={add}>add</button>
                  <ul>
                    {for id in ids key id {
                      <li>{id.to_string()}</li>
                    }}
                  </ul>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>add</button>
            <ul@e2>
              <li@e3>1</li>
              <li@e4>2</li>
            </ul>
            -- click button@e1 --
            <button@e1>add</button>
            <ul@e2>
              <li@e3>1</li>
              <li@e4>2</li>
              <li@e5>3</li>
            </ul>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_slice_that_reads_a_state_shows_the_items_in_its_clamped_window_after_each_click() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (start, set_start) = create_state(-1);
                let next = mut |_: PointerEvent| set_start(|curr| curr + 2);
                let shown = ["a", "b", "c", "d"].slice(start, start + 2);
                <>
                  <button on:click={next}>next</button>
                  <ul>
                    {for item in shown {
                      <li>{item}</li>
                    }}
                  </ul>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>next</button>
            <ul@e2>
              <li@e3>a</li>
            </ul>
            -- click button@e1 --
            <button@e1>next</button>
            <ul@e2>
              <li@e3>b</li>
              <li@e4>c</li>
            </ul>
            -- click button@e1 --
            <button@e1>next</button>
            <ul@e2>
              <li@e3>d</li>
            </ul>
            -- click button@e1 --
            <button@e1>next</button>
            <ul@e2/>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_filter_that_reads_a_state_keeps_what_passes_after_each_click() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (min, set_min) = create_state(1);
                let raise = mut |_: PointerEvent| set_min(|curr| curr + 2);
                let big = [3, 1, 4, 1, 5].filter(|n| n > min);
                <>
                  <button on:click={raise}>raise</button>
                  <ul>
                    {for n in big {
                      <li>{n.to_string()}</li>
                    }}
                  </ul>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>raise</button>
            <ul@e2>
              <li@e3>3</li>
              <li@e4>4</li>
              <li@e5>5</li>
            </ul>
            -- click button@e1 --
            <button@e1>raise</button>
            <ul@e2>
              <li@e3>4</li>
              <li@e4>5</li>
            </ul>
            -- click button@e1 --
            <button@e1>raise</button>
            <ul@e2/>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_negative_zero_reaches_what_divides_by_it_after_a_click() {
    check(
        indoc! {r#"
            fn Reciprocal(x: Float) -> Html {
              <p>{(1.0 / x).to_int().to_string()}</p>
            }

            page Test {
              state fn body() -> Html {
                let (sign, set_sign) = create_state(1);
                let flip = mut |_: PointerEvent| set_sign(|curr| 0 - curr);
                let zero = 0.0 * sign.to_float();
                <>
                  <button on:click={flip}>flip</button>
                  <Reciprocal x={zero}/>
                  <p>{(1.0 / zero).to_int().to_string()}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <p@e2>2147483647</p>
            <p@e3>2147483647</p>
            -- click button@e1 --
            <button@e1>flip</button>
            <p@e2>-2147483648</p>
            <p@e3>-2147483648</p>
            -- click button@e1 --
            <button@e1>flip</button>
            <p@e2>2147483647</p>
            <p@e3>2147483647</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn float_to_int_gives_no_negative_zero_after_a_click() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (scale, set_scale) = create_state(1);
                let grow = mut |_: PointerEvent| set_scale(|curr| curr + 1);
                let small = -0.3 * scale.to_float();
                <>
                  <button on:click={grow}>grow</button>
                  <p>{(1.0 / small.to_int().to_float()).to_int().to_string()}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>grow</button>
            <p@e2>2147483647</p>
            -- click button@e1 --
            <button@e1>grow</button>
            <p@e2>2147483647</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_record_state_compared_to_a_saved_record_follows_clicks() {
    check(
        indoc! {r#"
            record Draft {
              title: String,
              tags: Array[String],
            }

            page Test {
              state fn body() -> Html {
                let saved = Draft {title: "A", tags: ["x"]};
                let (draft, set_draft) = create_state(Draft {title: "A", tags: ["x"]});
                let edit = mut |_: PointerEvent| set_draft(|curr| Draft {title: curr.title, tags: ["x", "y"]});
                let reset = mut |_: PointerEvent| set_draft(|_| Draft {title: "A", tags: ["x"]});
                <>
                  <button on:click={edit}>edit</button>
                  <button on:click={reset}>reset</button>
                  <p>
                    {match draft == saved {
                      true => <>saved</>,
                      false => <>unsaved</>,
                    }}
                  </p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <button@e1>edit</button>
            <button@e2>reset</button>
            <p@e3>saved</p>
            -- click button@e1 --
            <button@e1>edit</button>
            <button@e2>reset</button>
            <p@e3>unsaved</p>
            -- click button@e2 --
            <button@e1>edit</button>
            <button@e2>reset</button>
            <p@e3>saved</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_any_that_reads_a_state_flips_after_a_click() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (min, set_min) = create_state(3);
                let raise = mut |_: PointerEvent| set_min(|curr| curr + 2);
                let found = [3, 1, 4].any(|n| n >= min);
                <>
                  <button on:click={raise}>raise</button>
                  <p>
                    {match found {
                      true => <>found</>,
                      false => <>none</>,
                    }}
                  </p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>raise</button>
            <p@e2>found</p>
            -- click button@e1 --
            <button@e1>raise</button>
            <p@e2>none</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_fold_that_reads_states_follows_its_array_its_initial_value_and_its_body() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (items, set_items) = create_state([1, 2]);
                let (base, set_base) = create_state(0);
                let (scale, set_scale) = create_state(1);
                let add = mut |_: PointerEvent| set_items(|curr| curr.concat([curr.len() + 1]));
                let raise = mut |_: PointerEvent| set_base(|curr| curr + 10);
                let double = mut |_: PointerEvent| set_scale(|curr| curr * 2);
                let total = items.fold(base, |sum, n| sum + n * scale);
                <>
                  <button on:click={add}>add</button>
                  <button on:click={raise}>raise</button>
                  <button on:click={double}>double</button>
                  <p>{total.to_string()}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2), Event::Click(3)],
        expect![[r#"
            -- render --
            <button@e1>add</button>
            <button@e2>raise</button>
            <button@e3>double</button>
            <p@e4>3</p>
            -- click button@e1 --
            <button@e1>add</button>
            <button@e2>raise</button>
            <button@e3>double</button>
            <p@e4>6</p>
            -- click button@e2 --
            <button@e1>add</button>
            <button@e2>raise</button>
            <button@e3>double</button>
            <p@e4>16</p>
            -- click button@e3 --
            <button@e1>add</button>
            <button@e2>raise</button>
            <button@e3>double</button>
            <p@e4>22</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_find_that_reads_a_state_finds_another_element_after_each_click() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (min, set_min) = create_state(2);
                let raise = mut |_: PointerEvent| set_min(|curr| curr + 2);
                let found = [1, 3, 5].find(|n| n >= min);
                <>
                  <button on:click={raise}>raise</button>
                  <p>
                    {match found {
                      Some(n) => <>{n.to_string()}</>,
                      None => <>none</>,
                    }}
                  </p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>raise</button>
            <p@e2>3</p>
            -- click button@e1 --
            <button@e1>raise</button>
            <p@e2>5</p>
            -- click button@e1 --
            <button@e1>raise</button>
            <p@e2>none</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_option_map_that_reads_a_state_maps_another_value_after_each_click() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (step, set_step) = create_state(0);
                let raise = mut |_: PointerEvent| set_step(|curr| curr + 2);
                let found = [1, 3, 5].find(|n| n > step).map(|n| n * 10);
                let shifted = Some(1).map(|n| n + step);
                <>
                  <button on:click={raise}>raise</button>
                  <p>{found.map(|n| n.to_string()).unwrap_or("none")}</p>
                  <p>{shifted.map(|n| n.to_string()).unwrap_or("none")}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>raise</button>
            <p@e2>10</p>
            <p@e3>1</p>
            -- click button@e1 --
            <button@e1>raise</button>
            <p@e2>30</p>
            <p@e3>3</p>
            -- click button@e1 --
            <button@e1>raise</button>
            <p@e2>50</p>
            <p@e3>5</p>
            -- click button@e1 --
            <button@e1>raise</button>
            <p@e2>none</p>
            <p@e3>7</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_option_and_then_that_reads_a_state_gives_another_option_after_each_click() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (step, set_step) = create_state(0);
                let raise = mut |_: PointerEvent| set_step(|curr| curr + 1);
                let found = [1, 2, 3].get(step).and_then(|n| [10, 20].get(n - 1));
                let shifted = Some(step).and_then(|n| match n % 2 == 0 {
                  true => Some(n * 10),
                  false => None,
                });
                <>
                  <button on:click={raise}>raise</button>
                  <p>{found.map(|n| n.to_string()).unwrap_or("none")}</p>
                  <p>{shifted.map(|n| n.to_string()).unwrap_or("none")}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>raise</button>
            <p@e2>10</p>
            <p@e3>0</p>
            -- click button@e1 --
            <button@e1>raise</button>
            <p@e2>20</p>
            <p@e3>none</p>
            -- click button@e1 --
            <button@e1>raise</button>
            <p@e2>none</p>
            <p@e3>20</p>
            -- click button@e1 --
            <button@e1>raise</button>
            <p@e2>none</p>
            <p@e3>none</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_setter_that_filters_a_keyed_loop_removes_the_item_it_drops() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (ids, set_ids) = create_state([1, 2, 3]);
                <ul>
                  {for id in ids key id {
                    <li on:click={mut |_| set_ids(|curr| curr.filter(|n| n != id))}>
                      {id.to_string()}
                    </li>
                  }}
                </ul>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(3)],
        expect![[r#"
            -- render --
            <ul@e1>
              <li@e2>1</li>
              <li@e3>2</li>
              <li@e4>3</li>
            </ul>
            -- click li@e3 --
            <ul@e1>
              <li@e2>1</li>
              <li@e4>3</li>
            </ul>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_setter_that_maps_a_keyed_loop_updates_only_the_items_it_changes() {
    check(
        indoc! {r#"
            record Item {
              id: Int,
              label: String,
            }

            page Test {
              state fn body() -> Html {
                let (items, set_items) = create_state([
                  Item {id: 1, label: "a"},
                  Item {id: 2, label: "b"},
                  Item {id: 3, label: "c"},
                ]);
                let mark = mut |_: PointerEvent| set_items(|curr| curr.map(|item| match item.id % 2 == 0 {
                  true => Item {...item, label: item.label.concat("!")},
                  false => item,
                }));
                <>
                  <button on:click={mark}>mark</button>
                  <ul>
                    {for item in items key item.id {
                      <li>{item.label}</li>
                    }}
                  </ul>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>mark</button>
            <ul@e2>
              <li@e3>a</li>
              <li@e4>b</li>
              <li@e5>c</li>
            </ul>
            -- click button@e1 --
            <button@e1>mark</button>
            <ul@e2>
              <li@e3>a</li>
              <li@e4>b!</li>
              <li@e5>c</li>
            </ul>
            -- click button@e1 --
            <button@e1>mark</button>
            <ul@e2>
              <li@e3>a</li>
              <li@e4>b!!</li>
              <li@e5>c</li>
            </ul>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_loop_that_moves_from_all_an_element_holds_to_among_siblings_updates_where_it_moved() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (wrap, set_wrap) = create_state(true);
                let (ids, set_ids) = create_state([1]);
                let toggle = mut |_: PointerEvent| set_wrap(|curr| !curr);
                let add = mut |_: PointerEvent| set_ids(|curr| curr.concat([2]));
                let items = for id in ids key id {
                  <i>{id.to_string()}</i>
                };
                <>
                  <button on:click={toggle}>toggle</button>
                  <button on:click={add}>add</button>
                  {match wrap {
                    true => <p>{items}</p>,
                    false => <>{items}<b>end</b></>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <button@e1>toggle</button>
            <button@e2>add</button>
            <p@e3>
              <i@e4>1</i>
            </p>
            -- click button@e1 --
            <button@e1>toggle</button>
            <button@e2>add</button>
            <i@e4>1</i>
            <b@e5>end</b>
            -- click button@e2 --
            <button@e1>toggle</button>
            <button@e2>add</button>
            <i@e4>1</i>
            <i@e6>2</i>
            <b@e5>end</b>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_iterations_of_a_repeated_key_follow_the_order_they_take_it_in() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (ids, set_ids) = create_state([1, 1]);
                let drop = mut |_: PointerEvent| set_ids(|_| [1]);
                
                <>
                  <b on:click={drop}>
                    drop
                  </b>
                  {for id in ids key id {
                    let (count, set_count) = create_state(0);
                    let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
                    
                    <button on:click={incr}>
                      {id.to_string()}:{count.to_string()}
                    </button>
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(3), Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>drop</b>
            <button@e2>1:0</button>
            <button@e3>1:0</button>
            -- click button@e3 --
            <b@e1>drop</b>
            <button@e2>1:0</button>
            <button@e3>1:1</button>
            -- click b@e1 --
            <b@e1>drop</b>
            <button@e2>1:0</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_states_of_nested_loops_follow_the_keys_of_both_loops() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (rows, set_rows) = create_state(["a", "b"]);
                let flip = mut |_: PointerEvent| set_rows(|_| ["b", "a"]);
                
                <>
                  <b on:click={flip}>
                    flip
                  </b>
                  {for row in rows key row {
                    {for col in [1, 2] key col {
                      let (count, set_count) = create_state(0);
                      let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
                      
                      <button on:click={incr_count}>
                        {row}{col.to_string()}:{count.to_string()}
                      </button>
                    }}
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(4), Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <button@e2>a1:0</button>
            <button@e3>a2:0</button>
            <button@e4>b1:0</button>
            <button@e5>b2:0</button>
            -- click button@e4 --
            <b@e1>flip</b>
            <button@e2>a1:0</button>
            <button@e3>a2:0</button>
            <button@e4>b1:1</button>
            <button@e5>b2:0</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <button@e4>b1:1</button>
            <button@e5>b2:0</button>
            <button@e2>a1:0</button>
            <button@e3>a2:0</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_element_keeps_its_identity_when_the_value_of_an_attribute_changes() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(false);
                let toggle_on = mut |_: PointerEvent| set_on(|curr| !curr);
                
                <button
                  class={match on {
                    true => "on",
                    false => "off",
                  }}
                  on:click={toggle_on}
                >
                  toggle
                </button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1 class="off">toggle</button>
            -- click button@e1 --
            <button@e1 class="on">toggle</button>
            -- click button@e1 --
            <button@e1 class="off">toggle</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn each_level_of_a_recursive_call_has_states_of_its_own() {
    check(
        indoc! {r#"
            state fn Level(depth: Int, levels: Int) -> Html {
              let (count, set_count) = create_state(0);
              let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
              
              <div>
                <button on:click={incr_count}>
                  {depth.to_string()}:{count.to_string()}
                </button>
                {match depth + 1 < levels {
                  true => <Level depth={depth + 1} levels={levels}/>,
                  false => <></>,
                }}
              </div>
            }
            
            page Test {
              state fn body() -> Html {
                let (levels, set_levels) = create_state(2);
                let incr_levels = mut |_: PointerEvent| set_levels(|curr| curr + 1);
                
                <>
                  <b on:click={incr_levels}>deeper</b>
                  <Level depth={0} levels={levels}/>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(5), Event::Click(3), Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>deeper</b>
            <div@e2>
              <button@e3>0:0</button>
              <div@e4>
                <button@e5>1:0</button>
              </div>
            </div>
            -- click button@e5 --
            <b@e1>deeper</b>
            <div@e2>
              <button@e3>0:0</button>
              <div@e4>
                <button@e5>1:1</button>
              </div>
            </div>
            -- click button@e3 --
            <b@e1>deeper</b>
            <div@e2>
              <button@e3>0:1</button>
              <div@e4>
                <button@e5>1:1</button>
              </div>
            </div>
            -- click b@e1 --
            <b@e1>deeper</b>
            <div@e2>
              <button@e3>0:1</button>
              <div@e4>
                <button@e5>1:1</button>
                <div@e6>
                  <button@e7>2:0</button>
                </div>
              </div>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_calls_a_mut_fn_that_applies_the_mut_fns_it_takes() {
    check(
        indoc! {r#"
            mut fn both(
              first: MutFn[Tuple[]],
              second: MutFn[Tuple[]],
            ) -> Tuple[] {
              first();
              second()
            }
            
            page Test {
              state fn body() -> Html {
                let (a, set_a) = create_state(0);
                let (b, set_b) = create_state(0);
                let incr_a = mut || set_a(|curr| curr + 1);
                let incr_b = mut || set_b(|curr| curr + 10);
                let incr_both = mut |_: PointerEvent| both(incr_a, incr_b);
                
                <button on:click={incr_both}>
                  {a.to_string()}/{b.to_string()}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0/0</button>
            -- click button@e1 --
            <button@e1>1/10</button>
            -- click button@e1 --
            <button@e1>2/20</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_passed_as_a_parameter_is_the_click_of_the_element_that_takes_it() {
    check(
        indoc! {r#"
            fn Button(press: MutFn[PointerEvent, Tuple[]], children: Html) -> Html {
              <button on:click={press}>
                {children}
              </button>
            }
            
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
                let reset_count = mut |_: PointerEvent| set_count(|_| 0);
                
                <>
                  <Button press={incr_count}>
                    {count.to_string()}
                  </Button>
                  <Button press={reset_count}>
                    reset
                  </Button>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            <button@e2>reset</button>
            -- click button@e1 --
            <button@e1>1</button>
            <button@e2>reset</button>
            -- click button@e1 --
            <button@e1>2</button>
            <button@e2>reset</button>
            -- click button@e2 --
            <button@e1>0</button>
            <button@e2>reset</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_updates_a_field_of_a_record_in_state_and_keeps_the_others() {
    check(
        indoc! {r#"
            enum Mode { Light, Dark }
            record Setting { mode: Mode, level: Int }
            
            page Test {
              state fn body() -> Html {
                let (setting, set_setting) = create_state(Setting {mode: Mode::Light, level: 1});
                let dark = mut |_: PointerEvent| set_setting(|curr| Setting {...curr, mode: Mode::Dark});
                let raise = mut |_: PointerEvent| set_setting(|curr| Setting {...curr, level: curr.level + 1});
                let mode = match setting.mode {
                  Mode::Light => "light",
                  Mode::Dark => "dark",
                };
                
                <>
                  <button on:click={dark}>dark</button>
                  <button on:click={raise}>raise</button>
                  <p>{mode} {setting.level.to_string()}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <button@e1>dark</button>
            <button@e2>raise</button>
            <p@e3>light 1</p>
            -- click button@e2 --
            <button@e1>dark</button>
            <button@e2>raise</button>
            <p@e3>light 2</p>
            -- click button@e1 --
            <button@e1>dark</button>
            <button@e2>raise</button>
            <p@e3>dark 2</p>
            -- click button@e2 --
            <button@e1>dark</button>
            <button@e2>raise</button>
            <p@e3>dark 3</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn each_call_has_state_of_its_own() {
    check(
        indoc! {r#"
            state fn Counter() -> Html {
              let (count, set_count) = create_state(0);
              
              <button on:click={mut |_| set_count(|curr| curr + 1)}>
                {count.to_string()}
              </button>
            }
            
            page Test {
              fn body() -> Html {
                <><Counter/><Counter/></>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(2), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            <button@e2>0</button>
            -- click button@e2 --
            <button@e1>0</button>
            <button@e2>1</button>
            -- click button@e2 --
            <button@e1>0</button>
            <button@e2>2</button>
            -- click button@e1 --
            <button@e1>1</button>
            <button@e2>2</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_update_of_state_takes_the_value_an_earlier_update_of_the_click_gave() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                
                <button on:click={mut |_| {
                  set_count(|curr| curr + 1);
                  set_count(|curr| curr + 10)
                }}>
                  {count.to_string()}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            -- click button@e1 --
            <button@e1>11</button>
            -- click button@e1 --
            <button@e1>22</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_reads_state_as_the_value_the_render_gave() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                
                <button on:click={mut |_| {
                  set_count(|_| count + 1);
                  set_count(|_| count + 10)
                }}>
                  {count.to_string()}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            -- click button@e1 --
            <button@e1>10</button>
            -- click button@e1 --
            <button@e1>20</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_that_updates_a_record_state_twice_applies_both_updates() {
    check(
        indoc! {r#"
            record Setting { level: Int, size: Int }

            page Test {
              state fn body() -> Html {
                let (setting, set_setting) = create_state(Setting {level: 0, size: 0});
                let update = mut |_: PointerEvent| {
                  set_setting(|curr| Setting {...curr, level: curr.level + 1});
                  set_setting(|curr| Setting {...curr, size: curr.size + 1})
                };

                <button on:click={update}>
                  {setting.level.to_string()}/{setting.size.to_string()}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0/0</button>
            -- click button@e1 --
            <button@e1>1/1</button>
            -- click button@e1 --
            <button@e1>2/2</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_states_of_a_keyed_loop_follow_the_keys() {
    check(
        indoc! {r#"
            state fn Counter(label: String) -> Html {
              let (count, set_count) = create_state(0);
              let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
              
              <button on:click={incr_count}>
                {label}:{count.to_string()}
              </button>
            }
            
            page Test {
              state fn body() -> Html {
                let (ids, set_ids) = create_state([1, 2]);
                let flip = mut |_: PointerEvent| set_ids(|_| [2, 1]);
                
                <>
                  <b on:click={flip}>
                    flip
                  </b>
                  {for id in ids key id {
                    <Counter label={id.to_string()}/>
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <button@e2>1:0</button>
            <button@e3>2:0</button>
            -- click button@e2 --
            <b@e1>flip</b>
            <button@e2>1:1</button>
            <button@e3>2:0</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <button@e3>2:0</button>
            <button@e2>1:1</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_component_reads_and_writes_a_state_its_caller_passes() {
    check(
        indoc! {r#"
            state fn Stepper(value: Int, set_value: MutFn[Fn[Int, Int], Tuple[]]) -> Html {
              let step = mut |_: PointerEvent| {
                set_value(|curr| curr + 1);
                set_value(|curr| curr * 2)
              };

              <button on:click={step}>
                {value.to_string()}
              </button>
            }

            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(1);

                <>
                  <Stepper
                    value={count}
                    set_value={set_count}
                  />
                  <p>
                    {count.to_string()}
                  </p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>1</button>
            <p@e2>1</p>
            -- click button@e1 --
            <button@e1>4</button>
            <p@e2>4</p>
            -- click button@e1 --
            <button@e1>10</button>
            <p@e2>10</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_let_pattern_takes_apart_state_that_holds_a_tuple() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (pair, set_pair) = create_state((0, "a"));
                let (count, label) = pair;
                let step = mut |_: PointerEvent| set_pair(|curr| {
                  let (n, l) = curr;
                  (n + 1, l.concat("b"))
                });

                <button on:click={step}>
                  {label}:{count.to_string()}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>a:0</button>
            -- click button@e1 --
            <button@e1>ab:1</button>
            -- click button@e1 --
            <button@e1>abb:2</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn each_closure_a_state_fn_returns_reads_and_writes_the_state_of_its_own_call() {
    check(
        indoc! {r#"
            state fn counter() -> StateFn[String, Html] {
              let (count, set_count) = create_state(0);
              let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);

              state |label| {
                <button on:click={incr_count}>
                  {label}:{count.to_string()}
                </button>
              }
            }

            page Test {
              state fn body() -> Html {
                let a = counter();
                let b = counter();

                <>
                  {a("a")}
                  {b("b")}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <button@e1>a:0</button>
            <button@e2>b:0</button>
            -- click button@e1 --
            <button@e1>a:1</button>
            <button@e2>b:0</button>
            -- click button@e1 --
            <button@e1>a:2</button>
            <button@e2>b:0</button>
            -- click button@e2 --
            <button@e1>a:2</button>
            <button@e2>b:1</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_a_state_fn_returns_writes_the_state_of_its_own_call() {
    check(
        indoc! {r#"
            state fn incrementer(step: Int, set_total: MutFn[Fn[Int, Int], Tuple[]]) -> MutFn[PointerEvent, Tuple[]] {
              let (clicks, set_clicks) = create_state(0);
              mut |_| {
                set_clicks(|curr| curr + 1);
                set_total(|curr| curr + step * (clicks + 1))
              }
            }

            page Test {
              state fn body() -> Html {
                let (total, set_total) = create_state(0);
                let by_one = incrementer(1, set_total);
                let by_ten = incrementer(10, set_total);

                <>
                  <button on:click={by_one}>one</button>
                  <button on:click={by_ten}>ten</button>
                  <p>{total.to_string()}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <button@e1>one</button>
            <button@e2>ten</button>
            <p@e3>0</p>
            -- click button@e1 --
            <button@e1>one</button>
            <button@e2>ten</button>
            <p@e3>1</p>
            -- click button@e1 --
            <button@e1>one</button>
            <button@e2>ten</button>
            <p@e3>3</p>
            -- click button@e2 --
            <button@e1>one</button>
            <button@e2>ten</button>
            <p@e3>13</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_that_a_match_produces_runs_the_arm_of_the_latest_render() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                let step = match count < 2 {
                  true => mut |_: PointerEvent| set_count(|curr| curr + 1),
                  false => mut |_: PointerEvent| set_count(|curr| curr + 10),
                };
                <button on:click={step}>{count.to_string()}</button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            -- click button@e1 --
            <button@e1>1</button>
            -- click button@e1 --
            <button@e1>2</button>
            -- click button@e1 --
            <button@e1>12</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_handler_that_a_state_fn_returns_from_a_match_runs_the_arm_of_the_latest_render() {
    check(
        indoc! {r#"
            state fn stepper(count: Int, set_count: MutFn[Fn[Int, Int], Tuple[]]) -> MutFn[PointerEvent, Tuple[]] {
              match count < 2 {
                true => mut |_| set_count(|curr| curr + 1),
                false => mut |_| set_count(|curr| curr + 10),
              }
            }

            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                let step = stepper(count, set_count);
                <button on:click={step}>{count.to_string()}</button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            -- click button@e1 --
            <button@e1>1</button>
            -- click button@e1 --
            <button@e1>2</button>
            -- click button@e1 --
            <button@e1>12</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_of_a_closure_starts_over_when_a_match_produces_another_lambda() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (bold, set_bold) = create_state(false);
                let flip = mut |_: PointerEvent| set_bold(|curr| !curr);
                let counter = match bold {
                  true => state || {
                    let (count, set_count) = create_state(0);
                    let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
                    <b on:click={incr}>{count.to_string()}</b>
                  },
                  false => state || {
                    let (count, set_count) = create_state(0);
                    let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
                    <i on:click={incr}>{count.to_string()}</i>
                  },
                };
                <>
                  <button on:click={flip}>flip</button>
                  {counter()}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(2),
            Event::Click(1),
            Event::Click(3),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <i@e2>0</i>
            -- click i@e2 --
            <button@e1>flip</button>
            <i@e2>1</i>
            -- click i@e2 --
            <button@e1>flip</button>
            <i@e2>2</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <b@e3>0</b>
            -- click b@e3 --
            <button@e1>flip</button>
            <b@e3>1</b>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e4>0</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_of_a_closure_stays_when_every_arm_of_a_match_produces_the_same_closure() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (flag, set_flag) = create_state(false);
                let flip = mut |_: PointerEvent| set_flag(|curr| !curr);
                let counter = state || {
                  let (count, set_count) = create_state(0);
                  let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
                  <i on:click={incr}>{count.to_string()}</i>
                };
                let chosen = match flag {
                  true => counter,
                  false => counter,
                };
                <>
                  <button on:click={flip}>flip</button>
                  {chosen()}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
        ],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <i@e2>0</i>
            -- click i@e2 --
            <button@e1>flip</button>
            <i@e2>1</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e2>1</i>
            -- click i@e2 --
            <button@e1>flip</button>
            <i@e2>2</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e2>2</i>
            -- click i@e2 --
            <button@e1>flip</button>
            <i@e2>3</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_of_a_closure_stays_when_a_match_produces_the_same_lambda_with_other_captures() {
    check(
        indoc! {r#"
            state fn counter(step: Int) -> StateFn[Html] {
              state || {
                let (count, set_count) = create_state(0);
                let incr = mut |_: PointerEvent| set_count(|curr| curr + step);
                <i on:click={incr}>{count.to_string()}</i>
              }
            }

            page Test {
              state fn body() -> Html {
                let (big, set_big) = create_state(false);
                let flip = mut |_: PointerEvent| set_big(|curr| !curr);
                let chosen = match big {
                  true => counter(10),
                  false => counter(1),
                };
                <>
                  <button on:click={flip}>flip</button>
                  {chosen()}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
        ],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <i@e2>0</i>
            -- click i@e2 --
            <button@e1>flip</button>
            <i@e2>1</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e2>1</i>
            -- click i@e2 --
            <button@e1>flip</button>
            <i@e2>11</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e2>11</i>
            -- click i@e2 --
            <button@e1>flip</button>
            <i@e2>12</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_of_a_closure_applied_in_each_arm_starts_over_when_the_match_takes_another_arm() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (flag, set_flag) = create_state(false);
                let flip = mut |_: PointerEvent| set_flag(|curr| !curr);
                let counter = state || {
                  let (count, set_count) = create_state(0);
                  let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
                  <i on:click={incr}>{count.to_string()}</i>
                };
                <>
                  <button on:click={flip}>flip</button>
                  {match flag {
                    true => counter(),
                    false => counter(),
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(1),
            Event::Click(3),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <i@e2>0</i>
            -- click i@e2 --
            <button@e1>flip</button>
            <i@e2>1</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e3>0</i>
            -- click i@e3 --
            <button@e1>flip</button>
            <i@e3>1</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e4>0</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn html_passed_to_a_closure_moves_to_the_lambda_a_match_switches_to() {
    check(
        indoc! {r#"
            enum Place { Wrap, Bare, Strike }

            page Test {
              state fn body() -> Html {
                let (place, set_place) = create_state(Place::Wrap);
                let (count, set_count) = create_state(0);
                let wrap = mut |_: PointerEvent| set_place(|_| Place::Wrap);
                let bare = mut |_: PointerEvent| set_place(|_| Place::Bare);
                let strike = mut |_: PointerEvent| set_place(|_| Place::Strike);
                let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
                let show = match place {
                  Place::Wrap => |content: Html| -> Html { <b>{content}</b> },
                  Place::Bare => |content: Html| -> Html { content },
                  Place::Strike => |content: Html| -> Html { <s>{content}</s> },
                };
                <>
                  <button on:click={wrap}>wrap</button>
                  <button on:click={bare}>bare</button>
                  <button on:click={strike}>strike</button>
                  {show(<i on:click={incr}>{count.to_string()}</i>)}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(5),
            Event::Click(2),
            Event::Click(1),
            Event::Click(3),
            Event::Click(2),
            Event::Click(3),
            Event::Click(1),
            Event::Click(5),
        ],
        expect![[r#"
            -- render --
            <button@e1>wrap</button>
            <button@e2>bare</button>
            <button@e3>strike</button>
            <b@e4>
              <i@e5>0</i>
            </b>
            -- click i@e5 --
            <button@e1>wrap</button>
            <button@e2>bare</button>
            <button@e3>strike</button>
            <b@e4>
              <i@e5>1</i>
            </b>
            -- click button@e2 --
            <button@e1>wrap</button>
            <button@e2>bare</button>
            <button@e3>strike</button>
            <i@e5>1</i>
            -- click button@e1 --
            <button@e1>wrap</button>
            <button@e2>bare</button>
            <button@e3>strike</button>
            <b@e6>
              <i@e5>1</i>
            </b>
            -- click button@e3 --
            <button@e1>wrap</button>
            <button@e2>bare</button>
            <button@e3>strike</button>
            <s@e7>
              <i@e5>1</i>
            </s>
            -- click button@e2 --
            <button@e1>wrap</button>
            <button@e2>bare</button>
            <button@e3>strike</button>
            <i@e5>1</i>
            -- click button@e3 --
            <button@e1>wrap</button>
            <button@e2>bare</button>
            <button@e3>strike</button>
            <s@e8>
              <i@e5>1</i>
            </s>
            -- click button@e1 --
            <button@e1>wrap</button>
            <button@e2>bare</button>
            <button@e3>strike</button>
            <b@e9>
              <i@e5>1</i>
            </b>
            -- click i@e5 --
            <button@e1>wrap</button>
            <button@e2>bare</button>
            <button@e3>strike</button>
            <b@e9>
              <i@e5>2</i>
            </b>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn handlers_in_an_array_of_tuples_update_the_state_they_capture() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
                let decr = mut |_: PointerEvent| set_count(|curr| curr - 2);
                let steps = [
                  (incr, "+"),
                  (decr, "-"),
                ];
                <>
                  <b>{count.to_string()}</b>
                  {for step in steps {
                    let (run, label) = step;
                    <button on:click={run}>{label}</button>
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(2), Event::Click(3)],
        expect![[r#"
            -- render --
            <b@e1>0</b>
            <button@e2>+</button>
            <button@e3>-</button>
            -- click button@e2 --
            <b@e1>1</b>
            <button@e2>+</button>
            <button@e3>-</button>
            -- click button@e2 --
            <b@e1>2</b>
            <button@e2>+</button>
            <button@e3>-</button>
            -- click button@e3 --
            <b@e1>0</b>
            <button@e2>+</button>
            <button@e3>-</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_of_closures_in_the_fields_of_records_follows_the_key_of_the_loop_that_applies_them() {
    check(
        indoc! {r#"
            record Counter {
              label: String,
              show: StateFn[Html],
            }

            state fn counter(label: String) -> Counter {
              Counter {
                label: label,
                show: state || {
                  let (count, set_count) = create_state(0);
                  let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
                  <b on:click={incr}>{label}{count.to_string()}</b>
                },
              }
            }

            page Test {
              state fn body() -> Html {
                let (flipped, set_flipped) = create_state(false);
                let flip = mut |_: PointerEvent| set_flipped(|curr| !curr);
                let counters = match flipped {
                  true => [counter("b"), counter("a")],
                  false => [counter("a"), counter("b")],
                };
                <>
                  <button on:click={flip}>flip</button>
                  {for each in counters key each.label {
                    let show = each.show;
                    show()
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(2),
            Event::Click(3),
            Event::Click(1),
            Event::Click(2),
        ],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <b@e2>a0</b>
            <b@e3>b0</b>
            -- click b@e2 --
            <button@e1>flip</button>
            <b@e2>a1</b>
            <b@e3>b0</b>
            -- click b@e2 --
            <button@e1>flip</button>
            <b@e2>a2</b>
            <b@e3>b0</b>
            -- click b@e3 --
            <button@e1>flip</button>
            <b@e2>a2</b>
            <b@e3>b1</b>
            -- click button@e1 --
            <button@e1>flip</button>
            <b@e3>b1</b>
            <b@e2>a2</b>
            -- click b@e2 --
            <button@e1>flip</button>
            <b@e3>b1</b>
            <b@e2>a3</b>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_keyed_for_pattern_reads_the_parts_of_a_row_that_changes_in_place() {
    check(
        indoc! {r#"
            state fn Counter(tag: String) -> Html {
              let (count, set_count) = create_state(0);
              let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
              <b on:click={incr}>{tag}{count.to_string()}</b>
            }

            page Test {
              state fn body() -> Html {
                let (flipped, set_flipped) = create_state(false);
                let flip = mut |_: PointerEvent| set_flipped(|curr| !curr);
                let rows = match flipped {
                  true => [(2, "B"), (1, "A")],
                  false => [(1, "a"), (2, "b")],
                };
                <>
                  <button on:click={flip}>flip</button>
                  {for (id, label) in rows key id {
                    <>
                      <i>{id.to_string()}{label}</i>
                      <Counter tag={label}/>
                    </>
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(3), Event::Click(1), Event::Click(3)],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <i@e2>1a</i>
            <b@e3>a0</b>
            <i@e4>2b</i>
            <b@e5>b0</b>
            -- click b@e3 --
            <button@e1>flip</button>
            <i@e2>1a</i>
            <b@e3>a1</b>
            <i@e4>2b</i>
            <b@e5>b0</b>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e4>2B</i>
            <b@e5>B0</b>
            <i@e2>1A</i>
            <b@e3>A1</b>
            -- click b@e3 --
            <button@e1>flip</button>
            <i@e4>2B</i>
            <b@e5>B0</b>
            <i@e2>1A</i>
            <b@e3>A2</b>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn lambda_parameter_patterns_read_the_parts_of_values_that_change() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (flipped, set_flipped) = create_state(false);
                let flip = mut |_: PointerEvent| set_flipped(|curr| !curr);
                let rows = match flipped {
                  true => [(2, "B"), (1, "A")],
                  false => [(1, "a"), (2, "b")],
                };
                let labels = rows.map(|(id, label)| format!("{}{}", id.to_string(), label));
                let show = |(id, label): Tuple[Int, String]| <i>{label}{id.to_string()}</i>;
                <>
                  <button on:click={flip}>flip</button>
                  {for label in labels {
                    <b>{label}</b>
                  }}
                  {for (id, label) in rows key id {
                    show((id, label))
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <b@e2>1a</b>
            <b@e3>2b</b>
            <i@e4>a1</i>
            <i@e5>b2</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <b@e2>2B</b>
            <b@e3>1A</b>
            <i@e5>B2</i>
            <i@e4>A1</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <b@e2>1a</b>
            <b@e3>2b</b>
            <i@e4>a1</i>
            <i@e5>b2</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_of_a_closure_in_an_option_starts_over_when_the_option_holds_another_lambda() {
    check(
        indoc! {r#"
            state fn Counter(tag: String) -> Html {
              let (count, set_count) = create_state(0);
              let incr = mut |_: PointerEvent| set_count(|curr| curr + 1);
              <b on:click={incr}>{tag}{count.to_string()}</b>
            }

            page Test {
              state fn body() -> Html {
                let (step, set_step) = create_state(0);
                let next = mut |_: PointerEvent| set_step(|curr| curr + 1);
                let shown = match step == 0 {
                  true => Some(|| <Counter tag="a"/>),
                  false => match step == 1 {
                    true => Some(|| <Counter tag="b"/>),
                    false => None,
                  },
                };
                <>
                  <button on:click={next}>next</button>
                  {match shown {
                    Some(show) => show(),
                    None => {
                      <i>none</i>
                    },
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(1),
            Event::Click(3),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <button@e1>next</button>
            <b@e2>a0</b>
            -- click b@e2 --
            <button@e1>next</button>
            <b@e2>a1</b>
            -- click button@e1 --
            <button@e1>next</button>
            <b@e3>b0</b>
            -- click b@e3 --
            <button@e1>next</button>
            <b@e3>b1</b>
            -- click button@e1 --
            <button@e1>next</button>
            <i@e4>none</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_match_that_gives_data_applies_a_state_closure_it_binds() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(true);
                let toggle = mut |_: PointerEvent| set_on(|curr| !curr);
                let counter = match on {
                  true => Some(state || -> Int {
                    let (count, _) = create_state(1);
                    count
                  }),
                  false => None,
                };
                let count = match counter {
                  Some(f) => f(),
                  None => 0,
                };
                <>
                  <button on:click={toggle}>toggle</button>
                  <p>{count.to_string()}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>toggle</button>
            <p@e2>1</p>
            -- click button@e1 --
            <button@e1>toggle</button>
            <p@e2>0</p>
            -- click button@e1 --
            <button@e1>toggle</button>
            <p@e2>1</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn closures_that_two_calls_of_a_function_make_capture_values_of_their_own() {
    check(
        indoc! {r#"
            fn adder(n: Int) -> Fn[Int, Int] {
              |x| x + n
            }

            page Test {
              state fn body() -> Html {
                let (n, set_n) = create_state(0);
                let bump = mut |_: PointerEvent| set_n(|curr| curr + 1);
                let adders = [adder(1), adder(2)];
                let sum = match adders.get(n) {
                  Some(add) => add(10).to_string(),
                  None => "none",
                };
                <button on:click={bump}>{sum}</button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>11</button>
            -- click button@e1 --
            <button@e1>12</button>
            -- click button@e1 --
            <button@e1>none</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn each_call_of_a_state_fn_that_returns_a_state_has_a_state_of_its_own() {
    check(
        indoc! {r#"
            state fn counter(start: Int) -> Tuple[Int, MutFn[Fn[Int, Int], Tuple[]]] {
              create_state(start)
            }

            page Test {
              state fn body() -> Html {
                let (a, set_a) = counter(0);
                let (b, set_b) = counter(10);
                <>
                  <button on:click={mut |_| set_a(|curr| curr + 1)}>{a.to_string()}</button>
                  <button on:click={mut |_| set_b(|curr| curr + 1)}>{b.to_string()}</button>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2), Event::Click(2)],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            <button@e2>10</button>
            -- click button@e1 --
            <button@e1>1</button>
            <button@e2>10</button>
            -- click button@e2 --
            <button@e1>1</button>
            <button@e2>11</button>
            -- click button@e2 --
            <button@e1>1</button>
            <button@e2>12</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_updater_chooses_the_next_record_state_from_the_current_one() {
    check(
        indoc! {r#"
            enum CounterErr {
              CantIncrease,
              CantDecrease,
            }

            record CounterState {
              count: Int,
              err: Option[CounterErr],
              min: Int,
              max: Int,
            }

            impl CounterState {
              fn new(min: Int, max: Int) -> CounterState {
                CounterState {count: min, err: None, min: min, max: max}
              }

              fn increment(self) -> CounterState {
                match self.count >= self.max {
                  true => CounterState {...self, err: Some(CounterErr::CantIncrease)},
                  false => CounterState {...self, count: self.count + 1, err: None},
                }
              }

              fn decrement(self) -> CounterState {
                match self.count <= self.min {
                  true => CounterState {...self, err: Some(CounterErr::CantDecrease)},
                  false => CounterState {...self, count: self.count - 1, err: None},
                }
              }
            }

            state fn Counter() -> Html {
              let (counter, update) = create_state(CounterState::new(min: 0, max: 2));
              <div>
                {counter.count.to_string()}
                {match counter.err {
                  None => <></>,
                  Some(CounterErr::CantIncrease) => <div>Can't increase counter</div>,
                  Some(CounterErr::CantDecrease) => <div>Can't decrease counter</div>,
                }}
                <button on:click={mut |_| update(|s| s.increment())}>
                  incr
                </button>
                <button on:click={mut |_| update(|s| s.decrement())}>
                  decr
                </button>
              </div>
            }

            page Test {
              fn body() -> Html {
                <Counter/>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(3),
            Event::Click(2),
            Event::Click(2),
            Event::Click(2),
            Event::Click(3),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              0
              <button@e2>incr</button>
              <button@e3>decr</button>
            </div>
            -- click button@e3 --
            <div@e1>
              0
              <div@e4>Can't decrease counter</div>
              <button@e2>incr</button>
              <button@e3>decr</button>
            </div>
            -- click button@e2 --
            <div@e1>
              1
              <button@e2>incr</button>
              <button@e3>decr</button>
            </div>
            -- click button@e2 --
            <div@e1>
              2
              <button@e2>incr</button>
              <button@e3>decr</button>
            </div>
            -- click button@e2 --
            <div@e1>
              2
              <div@e5>Can't increase counter</div>
              <button@e2>incr</button>
              <button@e3>decr</button>
            </div>
            -- click button@e3 --
            <div@e1>
              1
              <button@e2>incr</button>
              <button@e3>decr</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_text_an_arm_binds_stays_when_the_subject_is_set_to_an_equal_value() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (picked, set_picked) = create_state(Some("a"));
                let again = mut |_: PointerEvent| set_picked(|curr| match curr {
                  Some(s) => Some(s),
                  None => None,
                });

                <>
                  <b on:click={again}>again</b>
                  {match picked {
                    Some(s) => <p>{s}</p>,
                    None => <i>none</i>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>again</b>
            <p@e2>a</p>
            -- click b@e1 --
            <b@e1>again</b>
            <p@e2>a</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_stays_when_a_state_the_match_no_longer_chooses_changes() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (use_x, set_use_x) = create_state(true);
                let (x, set_x) = create_state("x");
                let flip = mut |_: PointerEvent| set_use_x(|curr| !curr);
                let grow = mut |_: PointerEvent| set_x(|curr| curr.concat("!"));
                let shown = match use_x {
                  true => x,
                  false => "y",
                };

                <>
                  <b on:click={flip}>flip</b>
                  <i on:click={grow}>grow</i>
                  <p>{shown}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <i@e2>grow</i>
            <p@e3>x</p>
            -- click b@e1 --
            <b@e1>flip</b>
            <i@e2>grow</i>
            <p@e3>y</p>
            -- click i@e2 --
            <b@e1>flip</b>
            <i@e2>grow</i>
            <p@e3>y</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_arm_a_match_leaves_does_not_take_the_element_the_new_arm_shows() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(false);
                let toggle = mut |_: PointerEvent| set_on(|curr| !curr);
                let field = <input/>;

                <>
                  <b on:click={toggle}>toggle</b>
                  {match on {
                    true => field,
                    false => {
                      <div>
                        {match on {
                          true => field,
                          false => <p>off</p>,
                        }}
                      </div>
                    }
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>toggle</b>
            <div@e2>
              <p@e3>off</p>
            </div>
            -- click b@e1 --
            <b@e1>toggle</b>
            <input@e4/>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_presence_attribute_follows_its_state_on_and_off() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(false);
                let toggle = mut |_: PointerEvent| set_on(|curr| !curr);

                <>
                  <b on:click={toggle}>toggle</b>
                  <input readonly={on}/>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>toggle</b>
            <input@e2/>
            -- click b@e1 --
            <b@e1>toggle</b>
            <input@e2 readonly=""/>
            -- click b@e1 --
            <b@e1>toggle</b>
            <input@e2/>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn each_lambda_in_an_array_has_state_of_its_own() {
    check(
        indoc! {r#"
            record Model {
              count: Int,
            }

            impl Model {
              fn new() -> Model {
                Model {count: 0}
              }

              fn incr(self, by: Int) -> Model {
                Model {count: self.count + by}
              }
            }

            page Test {
              state fn body() -> Html {
                let shows = [
                  state || {
                    let (model, set_model) = create_state(Model::new());
                    let incr = mut |_: PointerEvent| set_model(|curr| curr.incr(1));
                    <b on:click={incr}>{model.count.to_string()}</b>
                  },
                  state || {
                    let (model, set_model) = create_state(Model::new());
                    let incr = mut |_: PointerEvent| set_model(|curr| curr.incr(10));
                    <i on:click={incr}>{model.count.to_string()}</i>
                  },
                ];
                <>
                  {for show in shows {
                    show()
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(1),
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
        ],
        expect![[r#"
            -- render --
            <b@e1>0</b>
            <i@e2>0</i>
            -- click b@e1 --
            <b@e1>1</b>
            <i@e2>0</i>
            -- click i@e2 --
            <b@e1>1</b>
            <i@e2>10</i>
            -- click b@e1 --
            <b@e1>2</b>
            <i@e2>10</i>
            -- click i@e2 --
            <b@e1>2</b>
            <i@e2>20</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_of_lambdas_in_an_array_starts_over_when_a_loop_without_a_key_applies_another_at_the_index()
{
    check(
        indoc! {r#"
            record Model {
              count: Int,
            }

            impl Model {
              fn new() -> Model {
                Model {count: 0}
              }

              fn incr(self, by: Int) -> Model {
                Model {count: self.count + by}
              }
            }

            page Test {
              state fn body() -> Html {
                let (flipped, set_flipped) = create_state(false);
                let flip = mut |_: PointerEvent| set_flipped(|curr| !curr);
                let first = state || {
                  let (model, set_model) = create_state(Model::new());
                  let incr = mut |_: PointerEvent| set_model(|curr| curr.incr(1));
                  <b on:click={incr}>{model.count.to_string()}</b>
                };
                let second = state || {
                  let (model, set_model) = create_state(Model::new());
                  let incr = mut |_: PointerEvent| set_model(|curr| curr.incr(10));
                  <i on:click={incr}>{model.count.to_string()}</i>
                };
                let shows = match flipped {
                  true => [second, first],
                  false => [first, second],
                };
                <>
                  <button on:click={flip}>flip</button>
                  {for show in shows {
                    show()
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(3),
            Event::Click(1),
            Event::Click(4),
            Event::Click(5),
            Event::Click(1),
            Event::Click(6),
        ],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <b@e2>0</b>
            <i@e3>0</i>
            -- click b@e2 --
            <button@e1>flip</button>
            <b@e2>1</b>
            <i@e3>0</i>
            -- click i@e3 --
            <button@e1>flip</button>
            <b@e2>1</b>
            <i@e3>10</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e4>0</i>
            <b@e5>0</b>
            -- click i@e4 --
            <button@e1>flip</button>
            <i@e4>10</i>
            <b@e5>0</b>
            -- click b@e5 --
            <button@e1>flip</button>
            <i@e4>10</i>
            <b@e5>1</b>
            -- click button@e1 --
            <button@e1>flip</button>
            <b@e6>0</b>
            <i@e7>0</i>
            -- click b@e6 --
            <button@e1>flip</button>
            <b@e6>1</b>
            <i@e7>0</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_of_lambdas_in_an_array_follows_the_key_of_the_loop_that_applies_them() {
    check(
        indoc! {r#"
            record Model {
              count: Int,
            }

            impl Model {
              fn new() -> Model {
                Model {count: 0}
              }

              fn incr(self, by: Int) -> Model {
                Model {count: self.count + by}
              }
            }

            record Item {
              label: String,
              show: StateFn[Html],
            }

            page Test {
              state fn body() -> Html {
                let (flipped, set_flipped) = create_state(false);
                let flip = mut |_: PointerEvent| set_flipped(|curr| !curr);
                let first = Item {
                  label: "A",
                  show: state || {
                    let (model, set_model) = create_state(Model::new());
                    let incr = mut |_: PointerEvent| set_model(|curr| curr.incr(1));
                    <b on:click={incr}>{model.count.to_string()}</b>
                  },
                };
                let second = Item {
                  label: "B",
                  show: state || {
                    let (model, set_model) = create_state(Model::new());
                    let incr = mut |_: PointerEvent| set_model(|curr| curr.incr(10));
                    <i on:click={incr}>{model.count.to_string()}</i>
                  },
                };
                let items = match flipped {
                  true => [second, first],
                  false => [first, second],
                };
                <>
                  <button on:click={flip}>flip</button>
                  {for item in items key item.label {
                    let show = item.show;
                    show()
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(3),
            Event::Click(1),
            Event::Click(2),
            Event::Click(3),
            Event::Click(1),
            Event::Click(2),
        ],
        expect![[r#"
            -- render --
            <button@e1>flip</button>
            <b@e2>0</b>
            <i@e3>0</i>
            -- click b@e2 --
            <button@e1>flip</button>
            <b@e2>1</b>
            <i@e3>0</i>
            -- click i@e3 --
            <button@e1>flip</button>
            <b@e2>1</b>
            <i@e3>10</i>
            -- click button@e1 --
            <button@e1>flip</button>
            <i@e3>10</i>
            <b@e2>1</b>
            -- click b@e2 --
            <button@e1>flip</button>
            <i@e3>10</i>
            <b@e2>2</b>
            -- click i@e3 --
            <button@e1>flip</button>
            <i@e3>20</i>
            <b@e2>2</b>
            -- click button@e1 --
            <button@e1>flip</button>
            <b@e2>2</b>
            <i@e3>20</i>
            -- click b@e2 --
            <button@e1>flip</button>
            <b@e2>3</b>
            <i@e3>20</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_arm_stays_when_the_updates_of_a_click_leave_its_subject_the_same() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (a, set_a) = create_state(0);
                let (b, set_b) = create_state(0);
                let (c, _) = create_state(0);
                let rest = b + c;
                let sum = a + rest;
                let shift = mut |_: PointerEvent| {
                  set_a(|curr| curr + 1);
                  set_b(|curr| curr - 1)
                };

                <>
                  <b on:click={shift}>shift</b>
                  {match sum == 0 {
                    true => <p>same</p>,
                    false => <p>other</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>shift</b>
            <p@e2>same</p>
            -- click b@e1 --
            <b@e1>shift</b>
            <p@e2>same</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_rows_a_loop_keeps_show_state_bound_outside_the_loop() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);

                <>
                  <b on:click={incr_count}>raise</b>
                  {for id in [1, 2] {
                    <p>{id.to_string()}:{count.to_string()}</p>
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>raise</b>
            <p@e2>1:0</p>
            <p@e3>2:0</p>
            -- click b@e1 --
            <b@e1>raise</b>
            <p@e2>1:1</p>
            <p@e3>2:1</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_arm_stays_when_the_value_its_pattern_binds_changes() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (picked, set_picked) = create_state(Some(0));
                let raise = mut |_: PointerEvent| set_picked(|curr| match curr {
                  Some(n) => Some(n + 1),
                  None => None,
                });

                <>
                  <b on:click={raise}>raise</b>
                  {match picked {
                    Some(n) => <p>{n.to_string()}</p>,
                    None => <i>none</i>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>raise</b>
            <p@e2>0</p>
            -- click b@e1 --
            <b@e1>raise</b>
            <p@e2>1</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_closures_in_an_array_applied_outside_a_match_keep_their_state_and_elements() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (first, set_first) = create_state(true);
                let flip = mut |_: PointerEvent| set_first(|curr| !curr);
                let counters = [
                  state || -> Html {
                    let (count, set_count) = create_state(0);
                    let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
                    <button on:click={incr_count}>A:{count.to_string()}</button>
                  },
                  state || -> Html {
                    let (count, set_count) = create_state(0);
                    let incr_count = mut |_: PointerEvent| set_count(|curr| curr + 1);
                    <button on:click={incr_count}>B:{count.to_string()}</button>
                  },
                ];
                let show_a = counters.get(0).unwrap_or(state || -> Html { <></> });
                let show_b = counters.get(1).unwrap_or(state || -> Html { <></> });
                let a = show_a();
                let b = show_b();

                <>
                  <b on:click={flip}>flip</b>
                  {match first {
                    true => a,
                    false => b,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(1),
            Event::Click(3),
            Event::Click(3),
            Event::Click(1),
            Event::Click(2),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <button@e2>A:0</button>
            -- click button@e2 --
            <b@e1>flip</b>
            <button@e2>A:1</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <button@e3>B:0</button>
            -- click button@e3 --
            <b@e1>flip</b>
            <button@e3>B:1</button>
            -- click button@e3 --
            <b@e1>flip</b>
            <button@e3>B:2</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <button@e2>A:1</button>
            -- click button@e2 --
            <b@e1>flip</b>
            <button@e2>A:2</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <button@e3>B:2</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_match_keeps_its_arm_when_a_nested_match_changes_arm_and_gives_the_same_value() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (entered, set_entered) = create_state(false);
                let (n, set_n) = create_state(0);
                let enter = mut |_: PointerEvent| set_entered(|_| true);
                let raise = mut |_: PointerEvent| set_n(|curr| curr + 1);
                let zero = match entered {
                  true => match n == 0 {
                    true => n,
                    false => 0,
                  },
                  false => 0,
                };

                <>
                  <b on:click={enter}>enter</b>
                  <i on:click={raise}>raise</i>
                  {match zero == 0 {
                    true => <p>zero</p>,
                    false => <p>nonzero</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <p@e3>zero</p>
            -- click b@e1 --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <p@e3>zero</p>
            -- click i@e2 --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <p@e3>zero</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_stays_when_the_match_takes_an_arm_that_gives_the_same_value() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (picked, set_picked) = create_state(Some("none"));
                let clear = mut |_: PointerEvent| set_picked(|_| None);
                let shown = match picked {
                  Some(s) => s,
                  None => "none",
                };

                <>
                  <b on:click={clear}>clear</b>
                  <p>{shown}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>clear</b>
            <p@e2>none</p>
            -- click b@e1 --
            <b@e1>clear</b>
            <p@e2>none</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn text_reading_a_nested_match_in_an_arm() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (entered, set_entered) = create_state(false);
                let (on, set_on) = create_state(false);
                let enter = mut |_: PointerEvent| set_entered(|_| true);
                let flip = mut |_: PointerEvent| set_on(|curr| !curr);
                let inner = match entered {
                  true => match on {
                    true => "A",
                    false => "B",
                  },
                  false => "-",
                };
                let mark = match on {
                  true => "1",
                  false => "0",
                };

                <>
                  <b on:click={enter}>enter</b>
                  <i on:click={flip}>flip</i>
                  <p>{inner.concat(mark)}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <b@e1>enter</b>
            <i@e2>flip</i>
            <p@e3>-0</p>
            -- click b@e1 --
            <b@e1>enter</b>
            <i@e2>flip</i>
            <p@e3>B0</p>
            -- click i@e2 --
            <b@e1>enter</b>
            <i@e2>flip</i>
            <p@e3>A1</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_bound_in_an_arm_takes_the_latest_value_of_a_nested_match() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (entered, set_entered) = create_state(false);
                let (on, set_on) = create_state(false);
                let enter = mut |_: PointerEvent| set_entered(|_| true);
                let flip = mut |_: PointerEvent| set_on(|curr| !curr);
                let inner = match entered {
                  true => match on {
                    true => "A",
                    false => "B",
                  },
                  false => "-",
                };

                <>
                  <b on:click={enter}>enter</b>
                  <i on:click={flip}>flip</i>
                  {match on {
                    true => {
                      let (first, _) = create_state(inner);
                      <p>{first}</p>
                    },
                    false => <p>off</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <b@e1>enter</b>
            <i@e2>flip</i>
            <p@e3>off</p>
            -- click b@e1 --
            <b@e1>enter</b>
            <i@e2>flip</i>
            <p@e3>off</p>
            -- click i@e2 --
            <b@e1>enter</b>
            <i@e2>flip</i>
            <p@e4>A</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn nested_loops_over_the_same_keys_both_follow_a_reorder() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (keys, set_keys) = create_state(["A", "B"]);
                let flip = mut |_: PointerEvent| set_keys(|_| ["B", "A"]);

                <>
                  <b on:click={flip}>flip</b>
                  {for row in keys key row {
                    {for col in keys key col {
                      <i>{row.concat(col)}</i>
                    }}
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <i@e2>AA</i>
            <i@e3>AB</i>
            <i@e4>BA</i>
            <i@e5>BB</i>
            -- click b@e1 --
            <b@e1>flip</b>
            <i@e5>BB</i>
            <i@e4>BA</i>
            <i@e3>AB</i>
            <i@e2>AA</i>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_bound_in_an_arm_takes_the_latest_value_that_an_arm_two_matches_out_binds() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (picked, set_picked) = create_state(Some(1));
                let (open, _) = create_state(true);
                let (n, set_n) = create_state(0);
                let both = mut |_: PointerEvent| {
                  set_n(|_| 1);
                  set_picked(|_| Some(2))
                };

                <>
                  <b on:click={both}>both</b>
                  {match picked {
                    Some(x) => <>
                      <u>{x.to_string()}</u>
                      {match open {
                        true => match n < 1 {
                          true => <p>off</p>,
                          false => {
                            let (kept, _) = create_state(x);
                            <p>{kept.to_string()}</p>
                          },
                        },
                        false => <p>closed</p>,
                      }}
                    </>,
                    None => <p>none</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>both</b>
            <u@e2>1</u>
            <p@e3>off</p>
            -- click b@e1 --
            <b@e1>both</b>
            <u@e2>2</u>
            <p@e4>2</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_bound_in_an_arm_starts_when_the_match_takes_the_arm_before_anything_reads_its_value() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (entered, set_entered) = create_state(false);
                let (shown, set_shown) = create_state(false);
                let (n, set_n) = create_state(0);
                let enter = mut |_: PointerEvent| set_entered(|_| true);
                let raise = mut |_: PointerEvent| set_n(|curr| curr + 1);
                let show = mut |_: PointerEvent| set_shown(|_| true);
                let first = match entered {
                  true => {
                    let (kept, _) = create_state(n);
                    kept
                  },
                  false => 0,
                };

                <>
                  <b on:click={enter}>enter</b>
                  <i on:click={raise}>raise</i>
                  <u on:click={show}>show</u>
                  {match shown {
                    true => <p>{first.to_string()}</p>,
                    false => <p>off</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
            Event::Click(3),
        ],
        expect![[r#"
            -- render --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <u@e3>show</u>
            <p@e4>off</p>
            -- click i@e2 --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <u@e3>show</u>
            <p@e4>off</p>
            -- click b@e1 --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <u@e3>show</u>
            <p@e4>off</p>
            -- click i@e2 --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <u@e3>show</u>
            <p@e4>off</p>
            -- click u@e3 --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <u@e3>show</u>
            <p@e5>1</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_bound_in_an_arm_takes_the_latest_value_of_a_nested_match_that_binds_state_in_an_arm() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (entered, set_entered) = create_state(false);
                let (on, set_on) = create_state(false);
                let enter = mut |_: PointerEvent| set_entered(|_| true);
                let flip = mut |_: PointerEvent| set_on(|curr| !curr);
                let inner = match entered {
                  true => match on {
                    true => {
                      let (kept, _) = create_state("A");
                      kept
                    },
                    false => "B",
                  },
                  false => "-",
                };

                <>
                  <b on:click={enter}>enter</b>
                  <i on:click={flip}>flip</i>
                  {match on {
                    true => {
                      let (first, _) = create_state(inner);
                      <p>{first}</p>
                    },
                    false => <p>off</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <b@e1>enter</b>
            <i@e2>flip</i>
            <p@e3>off</p>
            -- click b@e1 --
            <b@e1>enter</b>
            <i@e2>flip</i>
            <p@e3>off</p>
            -- click i@e2 --
            <b@e1>enter</b>
            <i@e2>flip</i>
            <p@e4>A</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn text_reading_a_value_that_a_nested_match_in_an_arm_binds() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (entered, set_entered) = create_state(false);
                let (picked, set_picked) = create_state(Some(1));
                let enter = mut |_: PointerEvent| set_entered(|_| true);
                let raise = mut |_: PointerEvent| set_picked(|_| Some(2));
                let inner = match entered {
                  true => match picked {
                    Some(x) => x,
                    None => 0,
                  },
                  false => 0,
                };
                let outer = match picked {
                  Some(y) => y,
                  None => 0,
                };

                <>
                  <b on:click={enter}>enter</b>
                  <i on:click={raise}>raise</i>
                  <p>{(inner + outer).to_string()}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2)],
        expect![[r#"
            -- render --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <p@e3>1</p>
            -- click b@e1 --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <p@e3>2</p>
            -- click i@e2 --
            <b@e1>enter</b>
            <i@e2>raise</i>
            <p@e3>4</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_match_that_changes_as_the_arm_around_it_drops_it_leaves_the_page() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(true);
                let toggle_on = mut |_: PointerEvent| set_on(|curr| !curr);
                let inner = match on {
                  true => <i>a</i>,
                  false => <b>b</b>,
                };
                
                <>
                  <button on:click={toggle_on}>toggle</button>
                  {match on {
                    true => inner,
                    false => <p>p</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>toggle</button>
            <i@e2>a</i>
            -- click button@e1 --
            <button@e1>toggle</button>
            <p@e3>p</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_match_that_changes_as_the_arm_around_it_moves_it_shows_its_new_arm_where_it_moves() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(true);
                let toggle_on = mut |_: PointerEvent| set_on(|curr| !curr);
                let inner = match on {
                  true => <i>a</i>,
                  false => <b>b</b>,
                };
                let fields = <><input/><input/><input/><input/></>;
                
                <>
                  <button on:click={toggle_on}>toggle</button>
                  {match on {
                    true => <>{inner}{fields}</>,
                    false => <>{fields}{inner}</>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>toggle</button>
            <i@e2>a</i>
            <input@e3/>
            <input@e4/>
            <input@e5/>
            <input@e6/>
            -- click button@e1 --
            <button@e1>toggle</button>
            <input@e3/>
            <input@e4/>
            <input@e5/>
            <input@e6/>
            <b@e7>b</b>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_that_an_arm_of_a_match_returns_updates_while_the_match_keeps_the_arm() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(true);
                let flip = mut |_: PointerEvent| set_on(|curr| !curr);
                let (count, set_count) = match on {
                  true => create_state(0),
                  false => create_state(100),
                };
                let bump = mut |_: PointerEvent| set_count(|curr| curr + 1);
                <>
                  <b on:click={flip}>flip</b>
                  <button on:click={bump}>{count.to_string()}</button>
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <button@e2>0</button>
            -- click button@e2 --
            <b@e1>flip</b>
            <button@e2>1</button>
            -- click button@e2 --
            <b@e1>flip</b>
            <button@e2>2</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <button@e2>100</button>
            -- click button@e2 --
            <b@e1>flip</b>
            <button@e2>101</button>
            -- click b@e1 --
            <b@e1>flip</b>
            <button@e2>0</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_value_that_an_arm_binding_state_gives_follows_a_state_bound_outside_the_match() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(true);
                let (n, set_n) = create_state(0);
                let flip = mut |_: PointerEvent| set_on(|curr| !curr);
                let raise = mut |_: PointerEvent| set_n(|curr| curr + 1);
                let shown = match on {
                  true => {
                    let (k, _) = create_state(10);
                    k + n
                  },
                  false => 0,
                };
                <>
                  <b on:click={flip}>flip</b>
                  <i on:click={raise}>raise</i>
                  <p>{shown.to_string()}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
        ],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>10</p>
            -- click i@e2 --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>11</p>
            -- click b@e1 --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>0</p>
            -- click i@e2 --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>0</p>
            -- click b@e1 --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>12</p>
            -- click i@e2 --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>13</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_a_match_gives_starts_over_when_the_match_takes_the_arm_again() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (big, set_big) = create_state(false);
                let flip = mut |_: PointerEvent| set_big(|curr| !curr);
                let (count, set_count) = match big {
                  true => create_state(100),
                  false => create_state(0),
                };
                let raise = mut |_: PointerEvent| set_count(|curr| curr + 1);

                <>
                  <b on:click={flip}>flip</b>
                  <i on:click={raise}>raise</i>
                  <p>{count.to_string()}</p>
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(1),
            Event::Click(2),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>0</p>
            -- click i@e2 --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>1</p>
            -- click b@e1 --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>100</p>
            -- click i@e2 --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>101</p>
            -- click b@e1 --
            <b@e1>flip</b>
            <i@e2>raise</i>
            <p@e3>0</p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_keeps_what_is_typed_until_its_value_changes() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input value={text}/>
                  <button on:click={mut |_| set_text(|_| "")}>clear</button>
                  <button on:click={mut |_| set_text(|_| "B")}>set B</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(2, "AB"),
            Event::Click(3),
            Event::Input(2, "AB"),
            Event::Click(3),
            Event::Click(4),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <button@e3>clear</button>
              <button@e4>set B</button>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>clear</button>
              <button@e4>set B</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2/>
              <button@e3>clear</button>
              <button@e4>set B</button>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>clear</button>
              <button@e4>set B</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>clear</button>
              <button@e4>set B</button>
            </div>
            -- click button@e4 --
            <div@e1>
              <input@e2 {value: "B"}/>
              <button@e3>clear</button>
              <button@e4>set B</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_input_handler_that_takes_the_text_into_state_lets_the_text_stay() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input value={text} on:input={mut |event| set_text(|_| event.target_value)}/>
                  <p>{text}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(2, "AB"),
            Event::Input(2, ""),
            Event::Input(2, "A\nB\r"),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <p@e3>A</p>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <p@e3>AB</p>
            </div>
            -- type "" into input@e2 --
            <div@e1>
              <input@e2/>
              <p@e3/>
            </div>
            -- type "A\nB\r" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <p@e3>AB</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn typed_text_is_measured_and_sliced_by_unicode_scalar_values() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A😀B");
                <div>
                  <input value={text} on:input={mut |event| set_text(|_| event.target_value)}/>
                  <p>{text.len().to_string()}</p>
                  <p>{text.slice(1, 3)}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(2, "日本語"),
            Event::Input(2, "é"),
            Event::InputUtf16(2, &[0x41, 0xd800, 0x42]),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A😀B"}/>
              <p@e3>3</p>
              <p@e4>😀B</p>
            </div>
            -- type "日本語" into input@e2 --
            <div@e1>
              <input@e2 {value: "日本語"}/>
              <p@e3>3</p>
              <p@e4>本語</p>
            </div>
            -- type "é" into input@e2 --
            <div@e1>
              <input@e2 {value: "é"}/>
              <p@e3>1</p>
              <p@e4/>
            </div>
            -- type UTF-16 [0041, d800, 0042] into input@e2 --
            <div@e1>
              <input@e2 {value: "A�B"}/>
              <p@e3>3</p>
              <p@e4>�B</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn typed_lone_surrogates_reach_the_handler_as_replacement_characters() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("");
                <div>
                  <input on:input={mut |event| set_text(|_| event.target_value)}/>
                  <p>{text.encode_uri_component()}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::InputUtf16(2, &[0x41, 0xd800]),
            Event::InputUtf16(2, &[0xdc00, 0x42]),
            Event::InputUtf16(2, &[0xd83d, 0xde00]),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2/>
              <p@e3/>
            </div>
            -- type UTF-16 [0041, d800] into input@e2 --
            <div@e1>
              <input@e2 {value: "A�"}/>
              <p@e3>A%EF%BF%BD</p>
            </div>
            -- type UTF-16 [dc00, 0042] into input@e2 --
            <div@e1>
              <input@e2 {value: "�B"}/>
              <p@e3>%EF%BF%BDB</p>
            </div>
            -- type UTF-16 [d83d, de00] into input@e2 --
            <div@e1>
              <input@e2 {value: "😀"}/>
              <p@e3>%F0%9F%98%80</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_title_shows_the_text_of_its_state() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                <div>
                  <title text={format!("A {} & <b>", count.to_string())}/>
                  <button on:click={mut |_| set_count(|c| c + 1)}>add</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(3)],
        expect![[r#"
            -- render --
            <div@e1>
              <title@e2>A 0 &amp; &lt;b&gt;</title>
              <button@e3>add</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <title@e2>A 1 &amp; &lt;b&gt;</title>
              <button@e3>add</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_textarea_handler_that_takes_the_text_into_state_lets_the_text_stay() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <textarea value={text} on:input={mut |event| set_text(|_| event.target_value)}/>
                  <p>{text}</p>
                  <button on:click={mut |_| set_text(|_| "B")}>set B</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(2, "AB"),
            Event::Input(2, "A\nB\r"),
            Event::Click(4),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <textarea@e2 {value: "A"}/>
              <p@e3>A</p>
              <button@e4>set B</button>
            </div>
            -- type "AB" into textarea@e2 --
            <div@e1>
              <textarea@e2 {value: "AB"}/>
              <p@e3>AB</p>
              <button@e4>set B</button>
            </div>
            -- type "A\nB\r" into textarea@e2 --
            <div@e1>
              <textarea@e2 {value: "A\nB\n"}/>
              <p@e3>A
            B
            </p>
              <button@e4>set B</button>
            </div>
            -- click button@e4 --
            <div@e1>
              <textarea@e2 {value: "B"}/>
              <p@e3>B</p>
              <button@e4>set B</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_input_handler_that_does_not_store_the_text_leaves_it_in_the_field() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input value={text} on:input={mut |event| match event.target_value == "AB" {
                    true => (),
                    false => set_text(|_| event.target_value),
                  }}/>
                  <p>{text}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Input(2, "AC"), Event::Input(2, "AB")],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <p@e3>A</p>
            </div>
            -- type "AC" into input@e2 --
            <div@e1>
              <input@e2 {value: "AC"}/>
              <p@e3>AC</p>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <p@e3>AC</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_input_handler_that_stores_the_value_it_had_leaves_the_typed_text_in_the_field() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input value={text} on:input={mut |event| set_text(|old| match event.target_value == "AB" {
                    true => old,
                    false => event.target_value,
                  })}/>
                  <p>{text}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(2, "AB"),
            Event::Input(2, "C"),
            Event::Input(2, "AB"),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <p@e3>A</p>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <p@e3>A</p>
            </div>
            -- type "C" into input@e2 --
            <div@e1>
              <input@e2 {value: "C"}/>
              <p@e3>C</p>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <p@e3>C</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_input_handler_that_changes_the_text_shows_the_changed_text() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <input value={text} on:input={mut |event| set_text(|_| format!("{}!", event.target_value))}/>
              }
            }
        "#},
        |_| vec![],
        &[Event::Input(1, "AB"), Event::Input(1, "AB!C")],
        expect![[r#"
            -- render --
            <input@e1 {value: "A"}/>
            -- type "AB" into input@e1 --
            <input@e1 {value: "AB!"}/>
            -- type "AB!C" into input@e1 --
            <input@e1 {value: "AB!C!"}/>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_contains_on_the_text_of_an_input_follows_what_is_typed() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input value={text} on:input={mut |event| set_text(|_| event.target_value)}/>
                  <p>
                    {match text.contains("😀B") {
                      true => "has",
                      false => "lacks",
                    }}
                  </p>
                  <p>
                    {match "A😀B".contains(text) {
                      true => "part",
                      false => "other",
                    }}
                  </p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(2, "A😀B"),
            Event::Input(2, "😀BA"),
            Event::Input(2, ""),
            Event::Input(2, "B"),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <p@e3>lacks</p>
              <p@e4>part</p>
            </div>
            -- type "A😀B" into input@e2 --
            <div@e1>
              <input@e2 {value: "A😀B"}/>
              <p@e3>has</p>
              <p@e4>part</p>
            </div>
            -- type "😀BA" into input@e2 --
            <div@e1>
              <input@e2 {value: "😀BA"}/>
              <p@e3>has</p>
              <p@e4>other</p>
            </div>
            -- type "" into input@e2 --
            <div@e1>
              <input@e2/>
              <p@e3>lacks</p>
              <p@e4>part</p>
            </div>
            -- type "B" into input@e2 --
            <div@e1>
              <input@e2 {value: "B"}/>
              <p@e3>lacks</p>
              <p@e4>part</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_starts_with_and_an_ends_with_on_the_text_of_an_input_follow_what_is_typed() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input value={text} on:input={mut |event| set_text(|_| event.target_value)}/>
                  <p>
                    {match text.starts_with("A😀") {
                      true => "starts",
                      false => "other",
                    }}
                  </p>
                  <p>
                    {match text.ends_with("😀B") {
                      true => "ends",
                      false => "other",
                    }}
                  </p>
                  <p>
                    {match "A😀B".starts_with(text) {
                      true => "prefix",
                      false => "other",
                    }}
                  </p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(2, "A😀B"),
            Event::Input(2, "😀B"),
            Event::Input(2, ""),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <p@e3>other</p>
              <p@e4>other</p>
              <p@e5>prefix</p>
            </div>
            -- type "A😀B" into input@e2 --
            <div@e1>
              <input@e2 {value: "A😀B"}/>
              <p@e3>starts</p>
              <p@e4>ends</p>
              <p@e5>prefix</p>
            </div>
            -- type "😀B" into input@e2 --
            <div@e1>
              <input@e2 {value: "😀B"}/>
              <p@e3>other</p>
              <p@e4>ends</p>
              <p@e5>other</p>
            </div>
            -- type "" into input@e2 --
            <div@e1>
              <input@e2/>
              <p@e3>other</p>
              <p@e4>other</p>
              <p@e5>prefix</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_encode_uri_component_on_the_text_of_an_input_follows_what_is_typed() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A B");
                <div>
                  <input value={text} on:input={mut |event| set_text(|_| event.target_value)}/>
                  <a href={"/search?q=".concat(text.encode_uri_component())}>{text}</a>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(2, "A&B=😀"),
            Event::Input(2, "!'()*~"),
            Event::Input(2, ""),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A B"}/>
              <a@e3 href="/search?q=A%20B">A B</a>
            </div>
            -- type "A&B=😀" into input@e2 --
            <div@e1>
              <input@e2 {value: "A&B=😀"}/>
              <a@e3 href="/search?q=A%26B%3D%F0%9F%98%80">A&amp;B=😀</a>
            </div>
            -- type "!'()*~" into input@e2 --
            <div@e1>
              <input@e2 {value: "!'()*~"}/>
              <a@e3 href="/search?q=%21%27%28%29%2A~">!'()*~</a>
            </div>
            -- type "" into input@e2 --
            <div@e1>
              <input@e2/>
              <a@e3 href="/search?q="/>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_takes_its_value_and_its_handlers_from_a_rest() {
    check(
        indoc! {r#"
            fn Field(...rest: HtmlInputParams) -> Html {
              <input ...rest/>
            }
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                let (clicks, set_clicks) = create_state(0);
                <div>
                  <Field
                    value={text}
                    on:input={mut |event| set_text(|_| event.target_value)}
                    on:click={mut |_| set_clicks(|count| count + 1)}
                  />
                  <p>{text} {clicks.to_string()}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Input(2, "AB"), Event::Click(2)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <p@e3>A 0</p>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <p@e3>AB 0</p>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <p@e3>AB 1</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn two_text_inputs_with_the_value_of_one_state_show_what_is_typed_into_either() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input value={text} on:input={mut |event| set_text(|_| event.target_value)}/>
                  <input value={text} on:input={mut |event| set_text(|_| event.target_value)}/>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Input(2, "AB"), Event::Input(3, "B")],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <input@e3 {value: "A"}/>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <input@e3 {value: "AB"}/>
            </div>
            -- type "B" into input@e3 --
            <div@e1>
              <input@e2 {value: "B"}/>
              <input@e3 {value: "B"}/>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_a_match_hides_shows_the_value_its_state_has_when_it_comes_back() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (shown, set_shown) = create_state(true);
                let (text, set_text) = create_state("A");
                let field = <input value={text}/>;
                <>
                  <button on:click={mut |_| set_shown(|curr| !curr)}>toggle</button>
                  <button on:click={mut |_| set_text(|_| "B")}>set B</button>
                  {match shown {
                    true => <div>{field}</div>,
                    false => <p>hidden</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(2), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>toggle</button>
            <button@e2>set B</button>
            <div@e3>
              <input@e4 {value: "A"}/>
            </div>
            -- click button@e1 --
            <button@e1>toggle</button>
            <button@e2>set B</button>
            <p@e5>hidden</p>
            -- click button@e2 --
            <button@e1>toggle</button>
            <button@e2>set B</button>
            <p@e5>hidden</p>
            -- click button@e1 --
            <button@e1>toggle</button>
            <button@e2>set B</button>
            <div@e6>
              <input@e4 {value: "B"}/>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_without_a_value_keeps_what_is_typed() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input on:input={mut |event| set_text(|_| event.target_value)}/>
                  <input/>
                  <button on:click={mut |_| set_text(|_| "")}>clear</button>
                  <p>{text}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Input(2, "AB"), Event::Input(3, "B"), Event::Click(4)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2/>
              <input@e3/>
              <button@e4>clear</button>
              <p@e5>A</p>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <input@e3/>
              <button@e4>clear</button>
              <p@e5>AB</p>
            </div>
            -- type "B" into input@e3 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <input@e3 {value: "B"}/>
              <button@e4>clear</button>
              <p@e5>AB</p>
            </div>
            -- click button@e4 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <input@e3 {value: "B"}/>
              <button@e4>clear</button>
              <p@e5/>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_a_match_hides_keeps_what_is_typed_unless_its_value_changes() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (shown, set_shown) = create_state(true);
                let (text, set_text) = create_state("A");
                let field = <input value={text}/>;
                <>
                  <button on:click={mut |_| set_shown(|curr| !curr)}>toggle</button>
                  <button on:click={mut |_| set_text(|curr| match curr == "A" {
                    true => "B",
                    false => "A",
                  })}>swap</button>
                  {match shown {
                    true => <div>{field}</div>,
                    false => <p>hidden</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(4, "AB"),
            Event::Click(1),
            Event::Click(1),
            Event::Input(4, "AB"),
            Event::Click(1),
            Event::Click(2),
            Event::Click(2),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <button@e1>toggle</button>
            <button@e2>swap</button>
            <div@e3>
              <input@e4 {value: "A"}/>
            </div>
            -- type "AB" into input@e4 --
            <button@e1>toggle</button>
            <button@e2>swap</button>
            <div@e3>
              <input@e4 {value: "AB"}/>
            </div>
            -- click button@e1 --
            <button@e1>toggle</button>
            <button@e2>swap</button>
            <p@e5>hidden</p>
            -- click button@e1 --
            <button@e1>toggle</button>
            <button@e2>swap</button>
            <div@e6>
              <input@e4 {value: "AB"}/>
            </div>
            -- type "AB" into input@e4 --
            <button@e1>toggle</button>
            <button@e2>swap</button>
            <div@e6>
              <input@e4 {value: "AB"}/>
            </div>
            -- click button@e1 --
            <button@e1>toggle</button>
            <button@e2>swap</button>
            <p@e7>hidden</p>
            -- click button@e2 --
            <button@e1>toggle</button>
            <button@e2>swap</button>
            <p@e7>hidden</p>
            -- click button@e2 --
            <button@e1>toggle</button>
            <button@e2>swap</button>
            <p@e7>hidden</p>
            -- click button@e1 --
            <button@e1>toggle</button>
            <button@e2>swap</button>
            <div@e8>
              <input@e4 {value: "A"}/>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_input_that_is_not_a_text_field_takes_its_value_as_its_type_does() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input type="checkbox"/>
                  <input type="checkbox" value={text}/>
                  <input type="hidden" value={text}/>
                  <input type="number" value={text}/>
                  <button on:click={mut |_| set_text(|_| "B")}>set B</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(6)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="checkbox"/>
              <input@e3 type="checkbox" value="A"/>
              <input@e4 type="hidden" value="A"/>
              <input@e5 type="number"/>
              <button@e6>set B</button>
            </div>
            -- click button@e6 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <input@e3 type="checkbox" value="B"/>
              <input@e4 type="hidden" value="B"/>
              <input@e5 type="number"/>
              <button@e6>set B</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_keeps_what_is_typed_when_a_handler_sets_its_value_and_sets_it_back() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                <div>
                  <input value={text}/>
                  <button on:click={mut |_| {
                    set_text(|_| "B");
                    set_text(|_| "A")
                  }}>there and back</button>
                  <button on:click={mut |_| set_text(|_| "B")}>set B</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Input(2, "AB"), Event::Click(3), Event::Click(4)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <button@e3>there and back</button>
              <button@e4>set B</button>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>there and back</button>
              <button@e4>set B</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>there and back</button>
              <button@e4>set B</button>
            </div>
            -- click button@e4 --
            <div@e1>
              <input@e2 {value: "B"}/>
              <button@e3>there and back</button>
              <button@e4>set B</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_keeps_what_is_typed_when_a_parameter_beside_its_rest_changes() {
    check(
        indoc! {r#"
            fn Field(note: String, ...rest: HtmlInputParams) -> Html {
              <div>
                <input ...rest/>
                <p>{note}</p>
              </div>
            }
            page Test {
              state fn body() -> Html {
                let (text, set_text) = create_state("A");
                let (count, set_count) = create_state(0);
                <>
                  <button on:click={mut |_| set_count(|curr| curr + 1)}>bump</button>
                  <button on:click={mut |_| set_text(|curr| curr)}>same</button>
                  <button on:click={mut |_| set_text(|_| "B")}>set B</button>
                  <Field value={text} note={count.to_string()}/>
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(5, "AB"),
            Event::Click(1),
            Event::Click(2),
            Event::Click(3),
        ],
        expect![[r#"
            -- render --
            <button@e1>bump</button>
            <button@e2>same</button>
            <button@e3>set B</button>
            <div@e4>
              <input@e5 {value: "A"}/>
              <p@e6>0</p>
            </div>
            -- type "AB" into input@e5 --
            <button@e1>bump</button>
            <button@e2>same</button>
            <button@e3>set B</button>
            <div@e4>
              <input@e5 {value: "AB"}/>
              <p@e6>0</p>
            </div>
            -- click button@e1 --
            <button@e1>bump</button>
            <button@e2>same</button>
            <button@e3>set B</button>
            <div@e4>
              <input@e5 {value: "AB"}/>
              <p@e6>1</p>
            </div>
            -- click button@e2 --
            <button@e1>bump</button>
            <button@e2>same</button>
            <button@e3>set B</button>
            <div@e4>
              <input@e5 {value: "AB"}/>
              <p@e6>1</p>
            </div>
            -- click button@e3 --
            <button@e1>bump</button>
            <button@e2>same</button>
            <button@e3>set B</button>
            <div@e4>
              <input@e5 {value: "B"}/>
              <p@e6>1</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_keeps_what_is_typed_when_another_field_of_its_record_changes() {
    check(
        indoc! {r#"
            record Item {
              name: String,
              count: Int,
            }
            page Test {
              state fn body() -> Html {
                let (item, set_item) = create_state(Item {name: "A", count: 0});
                <div>
                  <input value={item.name}/>
                  <button on:click={mut |_| set_item(|curr| Item {name: curr.name, count: curr.count + 1})}>bump</button>
                  <button on:click={mut |_| set_item(|curr| Item {name: "B", count: curr.count})}>set B</button>
                  <p>{item.count.to_string()}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Input(2, "AB"), Event::Click(3), Event::Click(4)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>0</p>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>0</p>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>1</p>
            </div>
            -- click button@e4 --
            <div@e1>
              <input@e2 {value: "B"}/>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>1</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_in_a_keyed_loop_keeps_what_is_typed_when_its_item_moves() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (items, set_items) = create_state(["A", "B"]);
                <div>
                  <button on:click={mut |_| set_items(|_| ["B", "A"])}>swap</button>
                  <button on:click={mut |_| set_items(|_| ["A", "B", "C"])}>grow</button>
                  {for item in items key item {
                    <input value={item}/>
                  }}
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(4, "AB"),
            Event::Click(2),
            Event::Click(3),
            Event::Click(3),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2>swap</button>
              <button@e3>grow</button>
              <input@e4 {value: "A"}/>
              <input@e5 {value: "B"}/>
            </div>
            -- type "AB" into input@e4 --
            <div@e1>
              <button@e2>swap</button>
              <button@e3>grow</button>
              <input@e4 {value: "AB"}/>
              <input@e5 {value: "B"}/>
            </div>
            -- click button@e2 --
            <div@e1>
              <button@e2>swap</button>
              <button@e3>grow</button>
              <input@e5 {value: "B"}/>
              <input@e4 {value: "AB"}/>
            </div>
            -- click button@e3 --
            <div@e1>
              <button@e2>swap</button>
              <button@e3>grow</button>
              <input@e4 {value: "AB"}/>
              <input@e5 {value: "B"}/>
              <input@e6 {value: "C"}/>
            </div>
            -- click button@e3 --
            <div@e1>
              <button@e2>swap</button>
              <button@e3>grow</button>
              <input@e4 {value: "AB"}/>
              <input@e5 {value: "B"}/>
              <input@e6 {value: "C"}/>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_in_an_arm_keeps_what_is_typed_when_the_arm_is_selected_again() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (shown, set_shown) = create_state(Some("A"));
                let (count, set_count) = create_state(0);
                <div>
                  <button on:click={mut |_| set_shown(|_| Some("A"))}>again</button>
                  <button on:click={mut |_| set_count(|curr| curr + 1)}>bump</button>
                  <button on:click={mut |_| set_shown(|_| Some("B"))}>set B</button>
                  {match shown {
                    Some(text) => {
                      <p>
                        <input value={text}/>
                        <input value="C"/>
                        {count.to_string()}
                      </p>
                    },
                    None => <p>none</p>,
                  }}
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(6, "AB"),
            Event::Input(7, "CD"),
            Event::Click(2),
            Event::Click(3),
            Event::Click(4),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2>again</button>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>
                <input@e6 {value: "A"}/>
                <input@e7 {value: "C"}/>
                0
              </p>
            </div>
            -- type "AB" into input@e6 --
            <div@e1>
              <button@e2>again</button>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>
                <input@e6 {value: "AB"}/>
                <input@e7 {value: "C"}/>
                0
              </p>
            </div>
            -- type "CD" into input@e7 --
            <div@e1>
              <button@e2>again</button>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>
                <input@e6 {value: "AB"}/>
                <input@e7 {value: "CD"}/>
                0
              </p>
            </div>
            -- click button@e2 --
            <div@e1>
              <button@e2>again</button>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>
                <input@e6 {value: "AB"}/>
                <input@e7 {value: "CD"}/>
                0
              </p>
            </div>
            -- click button@e3 --
            <div@e1>
              <button@e2>again</button>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>
                <input@e6 {value: "AB"}/>
                <input@e7 {value: "CD"}/>
                1
              </p>
            </div>
            -- click button@e4 --
            <div@e1>
              <button@e2>again</button>
              <button@e3>bump</button>
              <button@e4>set B</button>
              <p@e5>
                <input@e6 {value: "B"}/>
                <input@e7 {value: "CD"}/>
                1
              </p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_text_input_keeps_what_is_typed_when_another_arm_gives_an_equal_value() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (first, set_first) = create_state(true);
                let (a, set_a) = create_state("A");
                let (b, set_b) = create_state("A");
                <div>
                  <input value={match first {
                    true => a,
                    false => b,
                  }}/>
                  <button on:click={mut |_| set_first(|curr| !curr)}>toggle</button>
                  <button on:click={mut |_| set_a(|_| "B")}>set a</button>
                  <button on:click={mut |_| set_b(|_| "B")}>set b</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Input(2, "AB"),
            Event::Click(3),
            Event::Click(4),
            Event::Click(3),
            Event::Input(2, "AB"),
            Event::Click(5),
            Event::Click(3),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 {value: "A"}/>
              <button@e3>toggle</button>
              <button@e4>set a</button>
              <button@e5>set b</button>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>toggle</button>
              <button@e4>set a</button>
              <button@e5>set b</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>toggle</button>
              <button@e4>set a</button>
              <button@e5>set b</button>
            </div>
            -- click button@e4 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>toggle</button>
              <button@e4>set a</button>
              <button@e5>set b</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 {value: "B"}/>
              <button@e3>toggle</button>
              <button@e4>set a</button>
              <button@e5>set b</button>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>toggle</button>
              <button@e4>set a</button>
              <button@e5>set b</button>
            </div>
            -- click button@e5 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>toggle</button>
              <button@e4>set a</button>
              <button@e5>set b</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <button@e3>toggle</button>
              <button@e4>set a</button>
              <button@e5>set b</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_checkbox_keeps_what_is_clicked_until_its_checked_changes() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (done, set_done) = create_state(false);
                <div>
                  <input type="checkbox" checked={done}/>
                  <button on:click={mut |_| set_done(|_| false)}>clear</button>
                  <button on:click={mut |_| set_done(|_| true)}>set</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(3),
            Event::Click(4),
            Event::Click(2),
            Event::Click(4),
            Event::Click(3),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox" {checked: true}/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 type="checkbox" {checked: true}/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click button@e4 --
            <div@e1>
              <input@e2 type="checkbox" {checked: true}/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click button@e4 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_click_on_a_radio_leaves_the_other_radio_of_its_group_unchecked() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (first, set_first) = create_state(true);
                let (count, set_count) = create_state(0);
                <div>
                  <input type="radio" name="pick" checked={first}/>
                  <input type="radio" name="pick" checked={!first}/>
                  <button on:click={mut |_| set_first(|curr| !curr)}>swap</button>
                  <button on:click={mut |_| set_count(|curr| curr + 1)}>{count.to_string()}</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(3),
            Event::Click(5),
            Event::Click(2),
            Event::Click(5),
            Event::Click(4),
            Event::Click(5),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="radio" name="pick" {checked: true}/>
              <input@e3 type="radio" name="pick"/>
              <button@e4>swap</button>
              <button@e5>0</button>
            </div>
            -- click input@e3 --
            <div@e1>
              <input@e2 type="radio" name="pick"/>
              <input@e3 type="radio" name="pick" {checked: true}/>
              <button@e4>swap</button>
              <button@e5>0</button>
            </div>
            -- click button@e5 --
            <div@e1>
              <input@e2 type="radio" name="pick"/>
              <input@e3 type="radio" name="pick" {checked: true}/>
              <button@e4>swap</button>
              <button@e5>1</button>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="radio" name="pick" {checked: true}/>
              <input@e3 type="radio" name="pick"/>
              <button@e4>swap</button>
              <button@e5>1</button>
            </div>
            -- click button@e5 --
            <div@e1>
              <input@e2 type="radio" name="pick" {checked: true}/>
              <input@e3 type="radio" name="pick"/>
              <button@e4>swap</button>
              <button@e5>2</button>
            </div>
            -- click button@e4 --
            <div@e1>
              <input@e2 type="radio" name="pick"/>
              <input@e3 type="radio" name="pick" {checked: true}/>
              <button@e4>swap</button>
              <button@e5>2</button>
            </div>
            -- click button@e5 --
            <div@e1>
              <input@e2 type="radio" name="pick"/>
              <input@e3 type="radio" name="pick" {checked: true}/>
              <button@e4>swap</button>
              <button@e5>3</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_input_handler_that_takes_the_checked_into_state_lets_the_checkbox_stay() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (done, set_done) = create_state(false);
                <div>
                  <input type="checkbox" checked={done} on:input={mut |event| set_done(|_| event.target_checked)}/>
                  <p>
                    {match done {
                      true => "done",
                      false => "open",
                    }}
                  </p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(2)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="checkbox"/>
              <p@e3>open</p>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox" {checked: true}/>
              <p@e3>done</p>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <p@e3>open</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_click_that_prevents_its_default_leaves_a_checkbox_as_it_was_and_gives_no_input() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (done, set_done) = create_state(false);
                let (clicks, set_clicks) = create_state(0);
                <div>
                  <input
                    type="checkbox"
                    checked={done}
                    on:click={mut |event| {
                      event.prevent_default();
                      set_clicks(|curr| curr + 1)
                    }}
                    on:input={mut |event| set_done(|_| event.target_checked)}
                  />
                  <p>
                    {clicks.to_string()}
                    {" "}
                    {match done {
                      true => "done",
                      false => "open",
                    }}
                  </p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(2)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="checkbox"/>
              <p@e3>0 open</p>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <p@e3>1 open</p>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <p@e3>2 open</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_click_that_prevents_its_default_leaves_a_checkbox_as_it_was_though_its_checked_changes() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (done, set_done) = create_state(false);
                <div>
                  <input
                    type="checkbox"
                    checked={done}
                    on:click={mut |event| {
                      event.prevent_default();
                      set_done(|_| true)
                    }}
                  />
                  <button on:click={mut |_| set_done(|_| false)}>clear</button>
                  <button on:click={mut |_| set_done(|_| true)}>set</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(2),
            Event::Click(3),
            Event::Click(4),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
            -- click button@e4 --
            <div@e1>
              <input@e2 type="checkbox" {checked: true}/>
              <button@e3>clear</button>
              <button@e4>set</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_checked_that_changes_in_a_click_on_its_checkbox_takes_the_place_of_the_click() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                let (seen, set_seen) = create_state("none");
                <div>
                  <input
                    type="checkbox"
                    checked={count == 2}
                    on:click={mut |_| set_count(|curr| curr + 1)}
                    on:input={mut |event| set_seen(|_| match event.target_checked {
                      true => "checked",
                      false => "unchecked",
                    })}
                  />
                  <p>{count.to_string()} {seen}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(2), Event::Click(2)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="checkbox"/>
              <p@e3>0 none</p>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox" {checked: true}/>
              <p@e3>1 checked</p>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox" {checked: true}/>
              <p@e3>2 checked</p>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <p@e3>3 unchecked</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_checkbox_that_its_click_hides_stays_clicked_and_gives_no_input() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (shown, set_shown) = create_state(true);
                let (seen, set_seen) = create_state("none");
                let field = <input
                  type="checkbox"
                  on:click={mut |_| set_shown(|_| false)}
                  on:input={mut |_| set_seen(|_| "input")}
                />;
                <>
                  <button on:click={mut |_| set_shown(|_| true)}>show</button>
                  <p>{seen}</p>
                  {match shown {
                    true => <div>{field}</div>,
                    false => <p>hidden</p>,
                  }}
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(4), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>show</button>
            <p@e2>none</p>
            <div@e3>
              <input@e4 type="checkbox"/>
            </div>
            -- click input@e4 --
            <button@e1>show</button>
            <p@e2>none</p>
            <p@e5>hidden</p>
            -- click button@e1 --
            <button@e1>show</button>
            <p@e2>none</p>
            <div@e6>
              <input@e4 type="checkbox" {checked: true}/>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_checkbox_takes_its_checked_its_value_and_its_handler_from_a_rest() {
    check(
        indoc! {r#"
            fn Tick(...rest: Omit[HtmlInputParams, "type"]) -> Html {
              <input type="checkbox" ...rest/>
            }
            page Test {
              state fn body() -> Html {
                let (done, set_done) = create_state(true);
                let (seen, set_seen) = create_state("none");
                <div>
                  <Tick
                    checked={done}
                    value="A"
                    on:input={mut |event| {
                      set_done(|_| event.target_checked);
                      set_seen(|_| event.target_value)
                    }}
                  />
                  <Tick on:input={mut |event| set_seen(|_| event.target_value)}/>
                  <p>{seen}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(3)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="checkbox" value="A" {checked: true}/>
              <input@e3 type="checkbox"/>
              <p@e4>none</p>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox" value="A"/>
              <input@e3 type="checkbox"/>
              <p@e4>A</p>
            </div>
            -- click input@e3 --
            <div@e1>
              <input@e2 type="checkbox" value="A"/>
              <input@e3 type="checkbox" {checked: true}/>
              <p@e4>on</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_click_that_leaves_an_arm_and_slows_its_interval_stops_the_interval() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (running, set_running) = create_state(true);
                let (count, set_count) = create_state(0);
                <div>
                  {match running {
                    true => {
                      let (period, set_period) = create_state(100);
                      create_interval(period, mut || set_count(|curr| curr + 1));
                      <button on:click={mut |_| {
                        set_period(|curr| curr * 2);
                        set_running(|_| false)
                      }}>stop</button>
                    },
                    false => <i>stopped</i>,
                  }}
                  <b>{count.to_string()}</b>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Advance(100), Event::Click(2), Event::Advance(200)],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2>stop</button>
              <b@e3>0</b>
            </div>
            interval every 100ms, next at 100ms
            -- advance 100ms --
            <div@e1>
              <button@e2>stop</button>
              <b@e3>1</b>
            </div>
            interval every 100ms, next at 200ms
            -- click button@e2 --
            <div@e1>
              <i@e4>stopped</i>
              <b@e3>1</b>
            </div>
            -- advance 200ms --
            <div@e1>
              <i@e4>stopped</i>
              <b@e3>1</b>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_tick_runs_the_handler_of_an_interval() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state(0);
                create_interval(1000, mut || set_count(|curr| curr + 1));
                <b>{count.to_string()}</b>
              }
            }
        "#},
        |_| vec![],
        &[Event::Advance(1000), Event::Advance(1000)],
        expect![[r#"
            -- render --
            <b@e1>0</b>
            interval every 1000ms, next at 1000ms
            -- advance 1000ms --
            <b@e1>1</b>
            interval every 1000ms, next at 2000ms
            -- advance 1000ms --
            <b@e1>2</b>
            interval every 1000ms, next at 3000ms
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_interval_in_an_arm_is_declared_only_while_the_match_takes_the_arm() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (running, set_running) = create_state(false);
                let (count, set_count) = create_state(0);
                match running {
                  true => create_interval(100, mut || set_count(|curr| curr + 1)),
                  false => (),
                };
                <button on:click={mut |_| set_running(|on| !on)}>
                  {count.to_string()}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(1),
            Event::Advance(100),
            Event::Click(1),
            Event::Click(1),
            Event::Advance(100),
        ],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            -- click button@e1 --
            <button@e1>0</button>
            interval every 100ms, next at 100ms
            -- advance 100ms --
            <button@e1>1</button>
            interval every 100ms, next at 200ms
            -- click button@e1 --
            <button@e1>1</button>
            -- click button@e1 --
            <button@e1>1</button>
            interval every 100ms, next at 200ms
            -- advance 100ms --
            <button@e1>2</button>
            interval every 100ms, next at 300ms
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_state_fn_that_returns_data_keeps_its_interval() {
    check(
        indoc! {r#"
            state fn counter() -> Int {
              let (x, set_x) = create_state(1);
              create_interval(1000, mut || set_x(|old| old * 2));
              x
            }

            page Test {
              state fn body() -> Html {
                <b>{counter().to_string()}</b>
              }
            }
        "#},
        |_| vec![],
        &[Event::Advance(1000), Event::Advance(1000)],
        expect![[r#"
            -- render --
            <b@e1>1</b>
            interval every 1000ms, next at 1000ms
            -- advance 1000ms --
            <b@e1>2</b>
            interval every 1000ms, next at 2000ms
            -- advance 1000ms --
            <b@e1>4</b>
            interval every 1000ms, next at 3000ms
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_state_fn_keeps_its_interval_whether_or_not_its_result_is_shown() {
    check(
        indoc! {r#"
            state fn use_ticker(set_y: MutFn[Fn[Int, Int], Tuple[]]) -> Tuple[] {
              create_interval(1000, mut || set_y(|y| y + 1))
            }

            state fn Hidden() -> Html {
              let (z, set_z) = create_state(0);
              create_interval(500, mut || set_z(|curr| curr + 1));
              <i>{z.to_string()}</i>
            }

            page Test {
              state fn body() -> Html {
                let (y, set_y) = create_state(0);
                let (shown, set_shown) = create_state(false);
                use_ticker(set_y);
                let hidden = <Hidden/>;
                <b on:click={mut |_| set_shown(|on| !on)}>
                  {y.to_string()}
                  {match shown {
                    true => hidden,
                    false => <></>,
                  }}
                </b>
              }
            }
        "#},
        |_| vec![],
        &[Event::Advance(500), Event::Advance(500), Event::Click(1)],
        expect![[r#"
            -- render --
            <b@e1>0</b>
            interval every 1000ms, next at 1000ms
            interval every 500ms, next at 500ms
            -- advance 500ms --
            <b@e1>0</b>
            interval every 1000ms, next at 1000ms
            interval every 500ms, next at 1000ms
            -- advance 500ms --
            <b@e1>1</b>
            interval every 1000ms, next at 2000ms
            interval every 500ms, next at 1500ms
            -- click b@e1 --
            <b@e1>
              1
              <i@e2>2</i>
            </b>
            interval every 1000ms, next at 2000ms
            interval every 500ms, next at 1500ms
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_handler_of_an_interval_sees_the_latest_render() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (a, set_a) = create_state(0);
                let (b, set_b) = create_state(0);
                create_interval(1000, mut || set_b(|_| a));
                <button on:click={mut |_| set_a(|curr| curr + 1)}>
                  {a.to_string().concat(" ").concat(b.to_string())}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(1), Event::Advance(1000)],
        expect![[r#"
            -- render --
            <button@e1>0 0</button>
            interval every 1000ms, next at 1000ms
            -- click button@e1 --
            <button@e1>1 0</button>
            interval every 1000ms, next at 1000ms
            -- click button@e1 --
            <button@e1>2 0</button>
            interval every 1000ms, next at 1000ms
            -- advance 1000ms --
            <button@e1>2 2</button>
            interval every 1000ms, next at 2000ms
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_intervals_of_a_keyed_loop_follow_their_keys() {
    check(
        indoc! {r#"
            state fn Row(label: String, period: Int) -> Html {
              let (count, set_count) = create_state(0);
              create_interval(period, mut || set_count(|curr| curr + 1));
              <li>{label.concat(count.to_string())}</li>
            }

            page Test {
              state fn body() -> Html {
                let (items, set_items) = create_state(["A", "B"]);
                <ul>
                  <button on:click={mut |_| set_items(|_| ["B", "A"])}>flip</button>
                  {for item in items key item {
                    <Row label={item} period={match item == "A" {
                      true => 1000,
                      false => 1500,
                    }}/>
                  }}
                </ul>
              }
            }
        "#},
        |_| vec![],
        &[Event::Advance(1000), Event::Click(2), Event::Advance(1000)],
        expect![[r#"
            -- render --
            <ul@e1>
              <button@e2>flip</button>
              <li@e3>A0</li>
              <li@e4>B0</li>
            </ul>
            interval every 1000ms, next at 1000ms
            interval every 1500ms, next at 1500ms
            -- advance 1000ms --
            <ul@e1>
              <button@e2>flip</button>
              <li@e3>A1</li>
              <li@e4>B0</li>
            </ul>
            interval every 1000ms, next at 2000ms
            interval every 1500ms, next at 1500ms
            -- click button@e2 --
            <ul@e1>
              <button@e2>flip</button>
              <li@e4>B0</li>
              <li@e3>A1</li>
            </ul>
            interval every 1000ms, next at 2000ms
            interval every 1500ms, next at 1500ms
            -- advance 1000ms --
            <ul@e1>
              <button@e2>flip</button>
              <li@e4>B1</li>
              <li@e3>A2</li>
            </ul>
            interval every 1000ms, next at 3000ms
            interval every 1500ms, next at 3000ms
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_interval_takes_the_period_of_the_latest_render() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (period, set_period) = create_state(100);
                create_interval(period, mut || set_period(|curr| curr * 2));
                <b>{period.to_string()}</b>
              }
            }
        "#},
        |_| vec![],
        &[Event::Advance(100), Event::Advance(200)],
        expect![[r#"
            -- render --
            <b@e1>100</b>
            interval every 100ms, next at 100ms
            -- advance 100ms --
            <b@e1>200</b>
            interval every 200ms, next at 300ms
            -- advance 200ms --
            <b@e1>400</b>
            interval every 400ms, next at 700ms
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn counters_that_a_function_without_state_places_in_a_keyed_loop_follow_the_keys() {
    check(
        indoc! {r#"
            state fn Counter(start: Int) -> Html {
              let (count, set_count) = create_state(start);
              <button on:click={mut |_| set_count(|curr| curr + 1)}>
                {count.to_string()}
              </button>
            }

            fn Board(starts: Array[Int]) -> Html {
              <>
                {for start in starts key start {
                  <Counter start={start}/>
                }}
              </>
            }

            state fn Reorder(first: Array[Int], second: Array[Int]) -> Html {
              let (flipped, set_flipped) = create_state(false);
              <>
                <Board starts={match flipped {true => second, false => first}}/>
                <a on:click={mut |_| set_flipped(|curr| !curr)}>flip</a>
              </>
            }

            page Test {
              fn body() -> Html {
                <Reorder first={[10, 20]} second={[20, 10]}/>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(2),
            Event::Click(3),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <button@e1>10</button>
            <button@e2>20</button>
            <a@e3>flip</a>
            -- click button@e2 --
            <button@e1>10</button>
            <button@e2>21</button>
            <a@e3>flip</a>
            -- click button@e2 --
            <button@e1>10</button>
            <button@e2>22</button>
            <a@e3>flip</a>
            -- click a@e3 --
            <button@e2>22</button>
            <button@e1>10</button>
            <a@e3>flip</a>
            -- click button@e1 --
            <button@e2>22</button>
            <button@e1>11</button>
            <a@e3>flip</a>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn each_application_of_a_lambda_without_state_places_a_counter_of_its_own() {
    check(
        indoc! {r#"
            state fn Counter() -> Html {
              let (count, set_count) = create_state(0);
              <button on:click={mut |_| set_count(|curr| curr + 1)}>
                {count.to_string()}
              </button>
            }

            fn Twice(row: Fn[Html]) -> Html {
              <>
                {row()}
                {row()}
              </>
            }

            page Test {
              fn body() -> Html {
                <Twice row={|| <Counter/>}/>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(2), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>0</button>
            <button@e2>0</button>
            -- click button@e2 --
            <button@e1>0</button>
            <button@e2>1</button>
            -- click button@e2 --
            <button@e1>0</button>
            <button@e2>2</button>
            -- click button@e1 --
            <button@e1>1</button>
            <button@e2>2</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_in_an_arm_starts_over_when_a_checkbox_click_leaves_the_arm_and_takes_it_again() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(false);
                <div>
                  <input
                    type="checkbox"
                    checked={on}
                    on:click={mut |_| set_on(|curr| !curr)}
                    on:input={mut |event| set_on(|_| !event.target_checked)}
                  />
                  {match on {
                    true => <b>on</b>,
                    false => {
                      let (count, set_count) = create_state(0);
                      <button on:click={mut |_| set_count(|curr| curr + 1)}>
                        {count.to_string()}
                      </button>
                    },
                  }}
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(3), Event::Click(2)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>0</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>1</button>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e4>0</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn state_in_an_arm_stays_when_one_click_leaves_the_arm_and_takes_it_again() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(false);
                let flip_twice = mut |_: PointerEvent| {
                  set_on(|curr| !curr);
                  set_on(|curr| !curr)
                };
                <div>
                  <button on:click={flip_twice}>flip twice</button>
                  {match on {
                    true => <b>on</b>,
                    false => {
                      let (count, set_count) = create_state(0);
                      <button on:click={mut |_| set_count(|curr| curr + 1)}>
                        {count.to_string()}
                      </button>
                    },
                  }}
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(3), Event::Click(2)],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2>flip twice</button>
              <button@e3>0</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <button@e2>flip twice</button>
              <button@e3>1</button>
            </div>
            -- click button@e2 --
            <div@e1>
              <button@e2>flip twice</button>
              <button@e3>1</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_state_keeps_the_initial_value_that_states_and_intervals_in_it_gave() {
    check(
        indoc! {r#"
            state fn ticker() -> Int {
              let (x, set_x) = create_state(1);
              create_interval(1000, mut || set_x(|old| old * 2));
              x
            }

            page Test {
              state fn body() -> Html {
                let (count, set_count) = create_state({
                  let (start, set_start) = create_state(ticker());
                  create_interval(1000, mut || set_start(|old| old + 1));
                  start * 10
                });
                <button on:click={mut |_| set_count(|curr| curr + 1)}>
                  {count.to_string()} {ticker().to_string()}
                </button>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Advance(1000),
            Event::Click(1),
            Event::Advance(1000),
            Event::Click(1),
        ],
        expect![[r#"
            -- render --
            <button@e1>10 1</button>
            interval every 1000ms, next at 1000ms
            interval every 1000ms, next at 1000ms
            interval every 1000ms, next at 1000ms
            -- advance 1000ms --
            <button@e1>10 2</button>
            interval every 1000ms, next at 2000ms
            interval every 1000ms, next at 2000ms
            interval every 1000ms, next at 2000ms
            -- click button@e1 --
            <button@e1>11 2</button>
            interval every 1000ms, next at 2000ms
            interval every 1000ms, next at 2000ms
            interval every 1000ms, next at 2000ms
            -- advance 1000ms --
            <button@e1>11 4</button>
            interval every 1000ms, next at 3000ms
            interval every 1000ms, next at 3000ms
            interval every 1000ms, next at 3000ms
            -- click button@e1 --
            <button@e1>12 4</button>
            interval every 1000ms, next at 3000ms
            interval every 1000ms, next at 3000ms
            interval every 1000ms, next at 3000ms
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_state_function_keeps_a_value_of_a_type_parameter_bound_to_storable_in_a_state() {
    check(
        indoc! {r#"
            state fn Toggle[T: Storable](
              first: T,
              second: T,
              show: Fn[T, Html],
            ) -> Html {
              let ((value, _), set_shown) = create_state((first, true));
              let flip = mut |_: PointerEvent| set_shown(|(_, on)| match on {
                true => (second, false),
                false => (first, true),
              });
              <button on:click={flip}>{show(value)}</button>
            }

            page Test {
              state fn body() -> Html {
                <>
                  <Toggle first={1} second={2} show={|n| <i>{n.to_string()}</i>}/>
                  <Toggle first={["a"]} second={["b", "c"]} show={|items| <b>{items.len().to_string()}</b>}/>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1), Event::Click(3), Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>
              <i@e2>1</i>
            </button>
            <button@e3>
              <b@e4>1</b>
            </button>
            -- click button@e1 --
            <button@e1>
              <i@e2>2</i>
            </button>
            <button@e3>
              <b@e4>1</b>
            </button>
            -- click button@e3 --
            <button@e1>
              <i@e2>2</i>
            </button>
            <button@e3>
              <b@e4>2</b>
            </button>
            -- click button@e1 --
            <button@e1>
              <i@e2>1</i>
            </button>
            <button@e3>
              <b@e4>2</b>
            </button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_page_args_reach_the_state_of_the_body() {
    check(
        indoc! {r#"
            page Test(start: Int, ratio: Float, label: String) {
              state fn body() -> Html {
                let (count, set_count) = create_state(start);
                <button on:click={mut |_| set_count(|curr| curr + 1)}>
                  {label}{count.to_string()}:{ratio.to_int().to_string()}
                </button>
              }
            }
        "#},
        |b| {
            vec![
                ("start", b.int(41)),
                ("ratio", b.float(-0.0)),
                ("label", b.str("\"A\"\n\\B")),
            ]
        },
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>&quot;A&quot;
            \B41:0</button>
            -- click button@e1 --
            <button@e1>&quot;A&quot;
            \B42:0</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_page_without_state_shows_what_its_args_pick() {
    check(
        indoc! {r#"
            enum Kind {
              A,
              B {count: Int},
            }

            page Test(kind: Kind, note: Option[String]) {
              fn body() -> Html {
                <div>
                  {match kind {
                    Kind::A => <b>A</b>,
                    Kind::B {count: count} => <i>{count.to_string()}</i>,
                  }}
                  {match note {
                    Some(text) => <p>{text}</p>,
                    None => <></>,
                  }}
                </div>
              }
            }
        "#},
        |b| {
            vec![
                (
                    "kind",
                    b.enum_variant_with_fields("Kind", "B", vec![("count", b.int(-3))]),
                ),
                ("note", b.some(b.str("<!-- x -->"))),
            ]
        },
        &[],
        expect![[r#"
            -- render --
            <div@e1>
              <i@e2>-3</i>
              <p@e3>&lt;!-- x --&gt;</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn text_that_starts_empty_next_to_other_text_shows_what_is_typed() {
    check(
        indoc! {r#"
            page Test(prefix: String) {
              state fn body() -> Html {
                let (text, set_text) = create_state("");
                <div>
                  <input on:input={mut |event| set_text(|_| event.target_value)}/>
                  <b>{prefix}{text}</b>
                </div>
              }
            }
        "#},
        |b| vec![("prefix", b.str("> "))],
        &[Event::Input(2, "A")],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2/>
              <b@e3>&gt; </b>
            </div>
            -- type "A" into input@e2 --
            <div@e1>
              <input@e2 {value: "A"}/>
              <b@e3>&gt; A</b>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn text_the_server_leaves_out_of_an_island_shows_what_it_becomes() {
    check(
        indoc! {r#"
            state fn Echo() -> Html {
              let (text, set_text) = create_state("");
              <>
                <button on:click={mut |_| set_text(|_| "A")}>set</button>
                {text}
              </>
            }

            page Test {
              fn body() -> Html {
                <main>
                  <Echo/>
                </main>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2)],
        expect![[r#"
            -- render --
            <main@e1>
              <button@e2>set</button>
            </main>
            -- click button@e2 --
            <main@e1>
              <button@e2>set</button>
              A
            </main>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_checkbox_that_starts_checked_keeps_what_is_clicked() {
    check(
        indoc! {r#"
            page Test(done: Bool) {
              state fn body() -> Html {
                let (checked, set_checked) = create_state(done);
                <div>
                  <input type="checkbox" checked={checked}/>
                  <button on:click={mut |_| set_checked(|_| false)}>clear</button>
                </div>
              }
            }
        "#},
        |b| vec![("done", b.bool(true))],
        &[Event::Click(2), Event::Click(3)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2 type="checkbox" {checked: true}/>
              <button@e3>clear</button>
            </div>
            -- click input@e2 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <input@e2 type="checkbox"/>
              <button@e3>clear</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_textarea_keeps_a_leading_newline_and_an_end_tag_in_its_text() {
    check(
        indoc! {r#"
            page Test(start: String) {
              state fn body() -> Html {
                let (text, set_text) = create_state(start);
                <div>
                  <textarea value={text}/>
                  <button on:click={mut |_| set_text(|_| "B")}>set B</button>
                </div>
              }
            }
        "#},
        |b| vec![("start", b.str("\nA</textarea>"))],
        &[Event::Click(3)],
        expect![[r#"
            -- render --
            <div@e1>
              <textarea@e2 {value: "\nA</textarea>"}/>
              <button@e3>set B</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <textarea@e2 {value: "B"}/>
              <button@e3>set B</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_select_follows_the_selected_of_its_options() {
    check(
        indoc! {r#"
            page Test(first: String) {
              state fn body() -> Html {
                let (second, set_second) = create_state(true);
                <div>
                  <select>
                    <option value={first}>A</option>
                    <option value="b" selected={second}>B</option>
                  </select>
                  <button on:click={mut |_| set_second(|curr| !curr)}>toggle</button>
                </div>
              }
            }
        "#},
        |b| vec![("first", b.str("a"))],
        &[Event::Click(5)],
        expect![[r#"
            -- render --
            <div@e1>
              <select@e2 {value: "b"}>
                <option@e3 value="a">A</option>
                <option@e4 value="b" selected="">B</option>
              </select>
              <button@e5>toggle</button>
            </div>
            -- click button@e5 --
            <div@e1>
              <select@e2 {value: "a"}>
                <option@e3 value="a">A</option>
                <option@e4 value="b">B</option>
              </select>
              <button@e5>toggle</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn calls_in_a_loop_without_state_keep_states_of_their_own() {
    check(
        indoc! {r#"
            state fn Counter(label: String) -> Html {
              let (count, set_count) = create_state(0);
              <button on:click={mut |_| set_count(|curr| curr + 1)}>{label}{count.to_string()}</button>
            }

            page Test(labels: Array[String]) {
              fn body() -> Html {
                <ul>{for label in labels { <li><Counter label={label}/></li> }}</ul>
              }
            }
        "#},
        |b| vec![("labels", b.array(vec![b.str("A"), b.str("B")]))],
        &[Event::Click(5)],
        expect![[r#"
            -- render --
            <ul@e1>
              <li@e2>
                <button@e3>A0</button>
              </li>
              <li@e4>
                <button@e5>B0</button>
              </li>
            </ul>
            -- click button@e5 --
            <ul@e1>
              <li@e2>
                <button@e3>A0</button>
              </li>
              <li@e4>
                <button@e5>B1</button>
              </li>
            </ul>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_call_in_an_arm_of_a_match_without_state_keeps_its_state() {
    check(
        indoc! {r#"
            state fn Counter(label: String) -> Html {
              let (count, set_count) = create_state(0);
              <button on:click={mut |_| set_count(|curr| curr + 1)}>{label}{count.to_string()}</button>
            }

            page Test(first: Option[String], second: Option[String]) {
              fn body() -> Html {
                <div>
                  {match first {
                    Some(label) => <Counter label={label}/>,
                    None => <p>none</p>,
                  }}
                  {match second {
                    Some(label) => <Counter label={label}/>,
                    None => <p>none</p>,
                  }}
                </div>
              }
            }
        "#},
        |b| vec![("first", b.some(b.str("A"))), ("second", b.none())],
        &[Event::Click(2)],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2>A0</button>
              <p@e3>none</p>
            </div>
            -- click button@e2 --
            <div@e1>
              <button@e2>A1</button>
              <p@e3>none</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_call_passed_as_children_to_a_function_without_state_keeps_its_state() {
    check(
        indoc! {r#"
            state fn Counter(label: String) -> Html {
              let (count, set_count) = create_state(0);
              <button on:click={mut |_| set_count(|curr| curr + 1)}>{label}{count.to_string()}</button>
            }

            fn Card(title: String, children: Html) -> Html {
              <section><h2>{title}</h2>{children}</section>
            }

            page Test {
              fn body() -> Html {
                <Card title="A"><Counter label="B"/></Card>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(3)],
        expect![[r#"
            -- render --
            <section@e1>
              <h2@e2>A</h2>
              <button@e3>B0</button>
            </section>
            -- click button@e3 --
            <section@e1>
              <h2@e2>A</h2>
              <button@e3>B1</button>
            </section>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_function_without_state_places_a_counter_both_outside_and_inside_a_call_with_state() {
    check(
        indoc! {r#"
            state fn Counter(label: String) -> Html {
              let (count, set_count) = create_state(0);
              <button on:click={mut |_| set_count(|curr| curr + 1)}>{label}{count.to_string()}</button>
            }

            fn Labeled(label: String) -> Html {
              <span><Counter label={label}/></span>
            }

            state fn Outer() -> Html {
              <div><Labeled label="B"/></div>
            }

            page Test {
              fn body() -> Html {
                <>
                  <Labeled label="A"/>
                  <Outer/>
                </>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(2), Event::Click(5)],
        expect![[r#"
            -- render --
            <span@e1>
              <button@e2>A0</button>
            </span>
            <div@e3>
              <span@e4>
                <button@e5>B0</button>
              </span>
            </div>
            -- click button@e2 --
            <span@e1>
              <button@e2>A1</button>
            </span>
            <div@e3>
              <span@e4>
                <button@e5>B0</button>
              </span>
            </div>
            -- click button@e5 --
            <span@e1>
              <button@e2>A1</button>
            </span>
            <div@e3>
              <span@e4>
                <button@e5>B1</button>
              </span>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn calls_that_place_rows_of_a_table_or_options_of_a_select_keep_their_state() {
    check(
        indoc! {r#"
            state fn Row(label: String) -> Html {
              let (count, set_count) = create_state(0);
              <tr>
                <td>{label}</td>
                <td><button on:click={mut |_| set_count(|curr| curr + 1)}>{count.to_string()}</button></td>
              </tr>
            }

            state fn Options(labels: Array[String]) -> Html {
              let (ticks, set_ticks) = create_state(0);
              create_interval(1000, mut || set_ticks(|curr| curr + 1));
              <>
                {for label in labels {
                  <option value={label} selected={ticks % 2 == 0}>{label}</option>
                }}
              </>
            }

            page Test(labels: Array[String]) {
              fn body() -> Html {
                <>
                  <table>
                    <tbody>{for label in labels { <Row label={label}/> }}</tbody>
                  </table>
                  <select><Options labels={labels}/></select>
                </>
              }
            }
        "#},
        |b| vec![("labels", b.array(vec![b.str("A"), b.str("B")]))],
        &[Event::Click(6), Event::Advance(1000)],
        expect![[r#"
            -- render --
            <table@e1>
              <tbody@e2>
                <tr@e3>
                  <td@e4>A</td>
                  <td@e5>
                    <button@e6>0</button>
                  </td>
                </tr>
                <tr@e7>
                  <td@e8>B</td>
                  <td@e9>
                    <button@e10>0</button>
                  </td>
                </tr>
              </tbody>
            </table>
            <select@e11 {value: "B"}>
              <option@e12 value="A" selected="">A</option>
              <option@e13 value="B" selected="">B</option>
            </select>
            interval every 1000ms, next at 1000ms
            -- click button@e6 --
            <table@e1>
              <tbody@e2>
                <tr@e3>
                  <td@e4>A</td>
                  <td@e5>
                    <button@e6>1</button>
                  </td>
                </tr>
                <tr@e7>
                  <td@e8>B</td>
                  <td@e9>
                    <button@e10>0</button>
                  </td>
                </tr>
              </tbody>
            </table>
            <select@e11 {value: "B"}>
              <option@e12 value="A" selected="">A</option>
              <option@e13 value="B" selected="">B</option>
            </select>
            interval every 1000ms, next at 1000ms
            -- advance 1000ms --
            <table@e1>
              <tbody@e2>
                <tr@e3>
                  <td@e4>A</td>
                  <td@e5>
                    <button@e6>1</button>
                  </td>
                </tr>
                <tr@e7>
                  <td@e8>B</td>
                  <td@e9>
                    <button@e10>0</button>
                  </td>
                </tr>
              </tbody>
            </table>
            <select@e11 {value: "A"}>
              <option@e12 value="A">A</option>
              <option@e13 value="B">B</option>
            </select>
            interval every 1000ms, next at 2000ms
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_call_keeps_its_state_when_another_page_calls_another_state_fn() {
    check(
        indoc! {r#"
            state fn Toggle() -> Html {
              let (on, set_on) = create_state(false);
              <button on:click={mut |_| set_on(|curr| !curr)}>
                {match on {
                  true => "on",
                  false => "off",
                }}
              </button>
            }

            page Other {
              fn body() -> Html {
                <Toggle/>
              }
            }

            state fn Counter(label: String) -> Html {
              let (count, set_count) = create_state(0);
              <button on:click={mut |_| set_count(|curr| curr + 1)}>{label}{count.to_string()}</button>
            }

            page Test {
              fn body() -> Html {
                <Counter label="A"/>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>A0</button>
            -- click button@e1 --
            <button@e1>A1</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_server_rendered_pre_and_svg_keep_their_content_as_they_hydrate() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (on, set_on) = create_state(false);
                let flip = mut |_: PointerEvent| set_on(|curr| !curr);
                <div>
                  <pre>{"\nA"}</pre>
                  <svg><circle class={match on {true => "on", false => "off"}}/></svg>
                  <button on:click={flip}>flip</button>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Click(5)],
        expect![[r#"
            -- render --
            <div@e1>
              <pre@e2>
            A</pre>
              <svg@e3>
                <circle@e4 class="off"/>
              </svg>
              <button@e5>flip</button>
            </div>
            -- click button@e5 --
            <div@e1>
              <pre@e2>
            A</pre>
              <svg@e3>
                <circle@e4 class="on"/>
              </svg>
              <button@e5>flip</button>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn adjacent_and_empty_texts_hydrate_and_update() {
    check(
        indoc! {r#"
            page Test(a: String, b: String) {
              state fn body() -> Html {
                let (suffix, set_suffix) = create_state("");
                <p on:click={mut |_| set_suffix(|_| "!")}>{a}{b}{suffix}<b>{suffix}</b></p>
              }
            }
        "#},
        |b| vec![("a", b.str("A")), ("b", b.str(""))],
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <p@e1>
              A
              <b@e2/>
            </p>
            -- click p@e1 --
            <p@e1>
              A!
              <b@e2>!</b>
            </p>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn islands_in_a_loop_and_an_arm_of_a_page_without_state_count_on_their_own() {
    check(
        indoc! {r#"
            state fn Counter(label: String) -> Html {
              let (count, set_count) = create_state(0);
              <button on:click={mut |_| set_count(|old| old + 1)}>{label}{count.to_string()}</button>
            }

            page Test(items: Array[String], wide: Bool) {
              fn body() -> Html {
                <>
                  {for item in items {
                    <Counter label={item}/>
                  }}
                  {match wide {
                    true => <Counter label="W"/>,
                    false => <i>narrow</i>,
                  }}
                </>
              }
            }
        "#},
        |b| {
            vec![
                ("items", b.array(vec![b.str("A"), b.str("B")])),
                ("wide", b.bool(true)),
            ]
        },
        &[Event::Click(2), Event::Click(3), Event::Click(3)],
        expect![[r#"
            -- render --
            <button@e1>A0</button>
            <button@e2>B0</button>
            <button@e3>W0</button>
            -- click button@e2 --
            <button@e1>A0</button>
            <button@e2>B1</button>
            <button@e3>W0</button>
            -- click button@e3 --
            <button@e1>A0</button>
            <button@e2>B1</button>
            <button@e3>W1</button>
            -- click button@e3 --
            <button@e1>A0</button>
            <button@e2>B1</button>
            <button@e3>W2</button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_island_inside_another_island_belongs_to_the_outer_one() {
    check(
        indoc! {r#"
            state fn Counter(label: String) -> Html {
              let (count, set_count) = create_state(0);
              <button on:click={mut |_| set_count(|old| old + 1)}>{label}{count.to_string()}</button>
            }

            fn Labelled(label: String) -> Html {
              <p>{label}<Counter label={label}/></p>
            }

            state fn Panel() -> Html {
              let (open, set_open) = create_state(true);
              <section>
                <button on:click={mut |_| set_open(|curr| !curr)}>toggle</button>
                {match open {
                  true => <Labelled label="inner"/>,
                  false => <></>,
                }}
              </section>
            }

            page Test {
              fn body() -> Html {
                <>
                  <Labelled label="outer"/>
                  <Panel/>
                </>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::Click(2),
            Event::Click(6),
            Event::Click(4),
            Event::Click(4),
        ],
        expect![[r#"
            -- render --
            <p@e1>
              outer
              <button@e2>outer0</button>
            </p>
            <section@e3>
              <button@e4>toggle</button>
              <p@e5>
                inner
                <button@e6>inner0</button>
              </p>
            </section>
            -- click button@e2 --
            <p@e1>
              outer
              <button@e2>outer1</button>
            </p>
            <section@e3>
              <button@e4>toggle</button>
              <p@e5>
                inner
                <button@e6>inner0</button>
              </p>
            </section>
            -- click button@e6 --
            <p@e1>
              outer
              <button@e2>outer1</button>
            </p>
            <section@e3>
              <button@e4>toggle</button>
              <p@e5>
                inner
                <button@e6>inner1</button>
              </p>
            </section>
            -- click button@e4 --
            <p@e1>
              outer
              <button@e2>outer1</button>
            </p>
            <section@e3>
              <button@e4>toggle</button>
            </section>
            -- click button@e4 --
            <p@e1>
              outer
              <button@e2>outer1</button>
            </p>
            <section@e3>
              <button@e4>toggle</button>
              <p@e7>
                inner
                <button@e8>inner0</button>
              </p>
            </section>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn the_arguments_of_a_state_page_reach_its_island_as_the_server_had_them() {
    check(
        indoc! {r#"
            record Item {
              label: String,
              size: Float,
            }

            enum Kind {
              A,
              B {note: Option[String]},
            }

            page Test(item: Item, kind: Kind, zero: Float, nan: Float, tags: Array[String]) {
              state fn body() -> Html {
                let (shown, set_shown) = create_state(false);
                <button on:click={mut |_| set_shown(|curr| !curr)}>
                  {item.label}|{(item.size * 10.0).to_int().to_string()}|
                  {match 1.0 / zero < 0.0 {true => "negative zero", false => "zero"}}|
                  {match nan < 0.0 || nan >= 0.0 {true => "number", false => "nan"}}|
                  {match kind {
                    Kind::A => "A",
                    Kind::B {note: Some(note)} => note,
                    Kind::B {note: None} => "none",
                  }}|{for tag in tags {<i>{tag}</i>}}|{match shown {true => "shown", false => "hidden"}}
                </button>
              }
            }
        "#},
        |b| {
            vec![
                (
                    "item",
                    b.record(
                        "Item",
                        vec![("label", b.str("a-->b<c\"d")), ("size", b.float(0.1))],
                    ),
                ),
                (
                    "kind",
                    b.enum_variant_with_fields("Kind", "B", vec![("note", b.some(b.str("-->")))]),
                ),
                ("zero", b.float(-0.0)),
                ("nan", b.float(f64::NAN)),
                ("tags", b.array(vec![b.str("x"), b.str("y")])),
            ]
        },
        &[Event::Click(1)],
        expect![[r#"
            -- render --
            <button@e1>
              a--&gt;b&lt;c&quot;d|1|negative zero|nan|--&gt;|
              <i@e2>x</i>
              <i@e3>y</i>
              |hidden
            </button>
            -- click button@e1 --
            <button@e1>
              a--&gt;b&lt;c&quot;d|1|negative zero|nan|--&gt;|
              <i@e2>x</i>
              <i@e3>y</i>
              |shown
            </button>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn an_input_event_carries_its_data_type_composition_and_target() {
    check(
        indoc! {r#"
            fn describe(event: InputEvent) -> String {
              format!(
                "data={} type={} composing={} value={} checked={}",
                match event.data {
                  Some(data) => data,
                  None => "-",
                },
                event.input_type,
                match event.is_composing {
                  true => "yes",
                  false => "no",
                },
                event.target_value,
                match event.target_checked {
                  true => "yes",
                  false => "no",
                },
              )
            }

            page Test {
              state fn body() -> Html {
                let (seen, set_seen) = create_state("");
                <div>
                  <input on:input={mut |event| set_seen(|_| describe(event))}/>
                  <input type="checkbox" on:input={mut |event| set_seen(|_| describe(event))}/>
                  <p>{seen}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::Input(2, "AB"), Event::Click(3)],
        expect![[r#"
            -- render --
            <div@e1>
              <input@e2/>
              <input@e3 type="checkbox"/>
              <p@e4/>
            </div>
            -- type "AB" into input@e2 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <input@e3 type="checkbox"/>
              <p@e4>data=AB type=insertText composing=no value=AB checked=no</p>
            </div>
            -- click input@e3 --
            <div@e1>
              <input@e2 {value: "AB"}/>
              <input@e3 type="checkbox" {checked: true}/>
              <p@e4>data=- type= composing=no value=on checked=yes</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn focus_events_reach_the_handlers_around_their_target_until_one_stops_propagation() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (log, set_log) = create_state("");
                <div
                  on:focusin={mut |_| set_log(|l| l.concat("outer-in "))}
                  on:focusout={mut |_| set_log(|l| l.concat("outer-out "))}
                >
                  <button on:focusin={mut |_| set_log(|l| l.concat("A-in "))}>A</button>
                  <button on:focusout={mut |event| {
                    event.stop_propagation();
                    set_log(|l| l.concat("B-out "))
                  }}>B</button>
                  <p>{log}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[
            Event::FocusIn(2),
            Event::FocusOut(2),
            Event::FocusIn(3),
            Event::FocusOut(3),
        ],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2>A</button>
              <button@e3>B</button>
              <p@e4/>
            </div>
            -- focusin on button@e2 --
            <div@e1>
              <button@e2>A</button>
              <button@e3>B</button>
              <p@e4>A-in outer-in </p>
            </div>
            -- focusout on button@e2 --
            <div@e1>
              <button@e2>A</button>
              <button@e3>B</button>
              <p@e4>A-in outer-in outer-out </p>
            </div>
            -- focusin on button@e3 --
            <div@e1>
              <button@e2>A</button>
              <button@e3>B</button>
              <p@e4>A-in outer-in outer-out outer-in </p>
            </div>
            -- focusout on button@e3 --
            <div@e1>
              <button@e2>A</button>
              <button@e3>B</button>
              <p@e4>A-in outer-in outer-out outer-in B-out </p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn a_focus_handler_forwarded_through_a_rest_parameter_runs() {
    check(
        indoc! {r#"
            fn Item(...rest: Omit[HtmlButtonParams, "type"]) -> Html {
              <button type="button" ...rest/>
            }

            page Test {
              state fn body() -> Html {
                let (focused, set_focused) = create_state(false);
                <div>
                  <Item
                    on:focusin={mut |_| set_focused(|_| true)}
                    on:focusout={mut |_| set_focused(|_| false)}
                  >
                    A
                  </Item>
                  <p>{match focused {true => "focused", false => "blurred"}}</p>
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::FocusIn(2), Event::FocusOut(2)],
        expect![[r#"
            -- render --
            <div@e1>
              <button@e2 type="button">A</button>
              <p@e3>blurred</p>
            </div>
            -- focusin on button@e2 --
            <div@e1>
              <button@e2 type="button">A</button>
              <p@e3>focused</p>
            </div>
            -- focusout on button@e2 --
            <div@e1>
              <button@e2 type="button">A</button>
              <p@e3>blurred</p>
            </div>
        "#]],
    );
}

#[test]
#[ignore = "needs chromium"]
fn removing_the_focused_element_does_not_start_a_transaction_inside_another() {
    check(
        indoc! {r#"
            page Test {
              state fn body() -> Html {
                let (shown, set_shown) = create_state(true);
                let (lost, set_lost) = create_state(0);
                <div on:focusout={mut |_| set_lost(|n| n + 1)}>
                  <b>{lost.to_string()}</b>
                  {match shown {
                    true => <button on:click={mut |_| set_shown(|_| false)}>A</button>,
                    false => <p>B</p>,
                  }}
                </div>
              }
            }
        "#},
        |_| vec![],
        &[Event::TakeFocus(3), Event::Click(3)],
        expect![[r#"
            -- render --
            <div@e1>
              <b@e2>0</b>
              <button@e3>A</button>
            </div>
            -- move focus to button@e3 in the live page --
            <div@e1>
              <b@e2>0</b>
              <button@e3>A</button>
            </div>
            -- click button@e3 --
            <div@e1>
              <b@e2>0</b>
              <p@e4>B</p>
            </div>
        "#]],
    );
}
