mod build;
mod bundlers;
mod dev;
mod docs;
mod fmt;
mod lsp;
mod project;
mod test;

use clap::{CommandFactory, Parser, Subcommand};
use project::Project;
use std::path::Path;
use std::process::ExitCode;

#[derive(Parser)]
#[command(name = "hop")]
#[command(about = "The hop compiler - https://hoplang.com")]
#[command(version = env!("CARGO_PKG_VERSION"))]
struct Cli {
    #[command(subcommand)]
    command: Option<Commands>,
}

#[derive(Subcommand)]
enum Commands {
    /// Build a hop project
    Build {
        /// Path to project root
        #[arg(long)]
        project: Option<String>,
        /// Skip optimization passes
        #[arg(long, hide = true)]
        no_optimize: bool,
        /// Suppress output (errors are still shown)
        #[arg(long)]
        silent: bool,
    },
    /// Format source code
    Fmt {
        /// Path to project root
        #[arg(long)]
        project: Option<String>,
        /// Specific .hop file to format (formats all files if not specified)
        file: Option<String>,
    },
    /// Run the tests of a hop project
    Test {
        /// Path to project root
        #[arg(long)]
        project: Option<String>,
        /// Run only the tests of this .hop file
        #[arg(long)]
        file: Option<String>,
        /// Run only the tests with this name
        name: Option<String>,
    },
    /// Serve the pages of a hop project and reload them as it changes
    #[command(hide = true)]
    Dev {
        /// Path to project root
        #[arg(long)]
        project: Option<String>,
        /// Port to listen on, on 127.0.0.1
        #[arg(long, default_value_t = 4000)]
        port: u16,
    },
    /// Print the language reference
    Docs,
    /// Run the LSP server
    #[command(hide = true)]
    Lsp,
}

fn print_header(message: &str) {
    println!();
    println!("  hop | {}", message);
    println!();
}

impl Commands {
    fn name(&self) -> &'static str {
        match self {
            Commands::Build { .. } => "build",
            Commands::Fmt { .. } => "fmt",
            Commands::Test { .. } => "test",
            Commands::Dev { .. } => "dev",
            Commands::Docs => "docs",
            Commands::Lsp => "lsp",
        }
    }
}

fn main() -> ExitCode {
    let cli = Cli::parse();

    let Some(command) = &cli.command else {
        Cli::command().print_help().unwrap();
        return ExitCode::SUCCESS;
    };

    match run(command) {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            print_header(&format!("{} failed", command.name()));
            eprintln!("{error:?}");
            ExitCode::FAILURE
        }
    }
}

fn run(command: &Commands) -> anyhow::Result<()> {
    match command {
        Commands::Docs => {
            docs::execute();
        }
        Commands::Lsp => {
            tokio::runtime::Builder::new_multi_thread()
                .enable_all()
                .build()?
                .block_on(lsp::execute());
        }
        Commands::Dev { project, port } => {
            let proj = match project {
                Some(d) => Project::open(Path::new(d))?,
                None => Project::find_traversing_superdirectories(Path::new("."))?,
            };
            tokio::runtime::Builder::new_multi_thread()
                .enable_io()
                .enable_time()
                .build()?
                .block_on(async {
                    let listener = tokio::net::TcpListener::bind(("127.0.0.1", *port)).await?;
                    print_header(&format!("dev server at http://127.0.0.1:{port}"));
                    dev::serve(proj, listener).await
                })?;
        }
        Commands::Fmt { project, file } => {
            use std::time::Instant;
            let start_time = Instant::now();

            let proj = match project {
                Some(d) => Project::open(Path::new(d))?,
                None => Project::find_traversing_superdirectories(Path::new("."))?,
            };

            let result = fmt::execute(&proj, file.as_deref())?;
            let elapsed = start_time.elapsed();

            print_header(&format!("formatted in {} ms", elapsed.as_millis()));
            println!(
                "    {} file(s) formatted, {} unchanged",
                result.files_formatted, result.files_unchanged
            );

            println!();
        }
        Commands::Test {
            project,
            file,
            name,
        } => {
            use std::time::Instant;
            let start_time = Instant::now();

            let proj = match (project, file) {
                (Some(d), _) => Project::open(Path::new(d))?,
                // A file names its project, wherever the command runs.
                (None, Some(file)) => Project::find_traversing_superdirectories(Path::new(file))?,
                (None, None) => Project::find_traversing_superdirectories(Path::new("."))?,
            };

            let results = test::execute(&proj, file.as_deref(), name.as_deref())?;
            let elapsed = start_time.elapsed();

            if results.is_empty() && (file.is_some() || name.is_some()) {
                anyhow::bail!("No test matched");
            }

            let failed = results
                .iter()
                .filter(|result| !result.failures.is_empty())
                .count();
            print_header(&format!(
                "{} passed, {failed} failed in {} ms",
                results.len() - failed,
                elapsed.as_millis()
            ));
            println!("{}", test::render(&results));

            if failed > 0 {
                std::process::exit(1);
            }
        }
        Commands::Build {
            project,
            no_optimize,
            silent,
        } => {
            use std::time::Instant;
            let start_time = Instant::now();

            let proj = match project {
                Some(d) => Project::open(Path::new(d))?,
                None => Project::find_traversing_superdirectories(Path::new("."))?,
            };

            let result = build::execute(&proj, *no_optimize)?;
            let elapsed = start_time.elapsed();

            if !silent {
                print_header(&format!("built in {} ms", elapsed.as_millis()));

                println!("  output");
                println!();
                println!("    {}", result.output_path.display());

                println!();
            }
        }
    }

    Ok(())
}
