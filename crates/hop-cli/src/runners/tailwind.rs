use std::{fs, path::PathBuf};

#[derive(Debug, thiserror::Error)]
pub enum TailwindError {
    #[error("Tailwind CSS failed: {stderr}")]
    ExecutionFailed { stderr: String },
    #[error(
        "Failed to run tailwindcss. Is tailwindcss installed and on your PATH?\n\
         {source}"
    )]
    Spawn {
        #[source]
        source: std::io::Error,
    },
    #[error("Failed to create temp directory: {0}")]
    TempDir(#[source] std::io::Error),
    #[error("Failed to write sources file: {0}")]
    WriteSources(#[source] std::io::Error),
}

pub struct TailwindRunner {}

pub struct TailwindConfig {
    pub input_path: PathBuf,
    pub output_path: PathBuf,
    pub working_dir: PathBuf,
}

impl Default for TailwindRunner {
    fn default() -> Self {
        Self::new()
    }
}

impl TailwindRunner {
    pub fn new() -> Self {
        Self {}
    }

    /// Compile sources to CSS in an isolated temp directory.
    ///
    /// This is the high-level API for one-shot compilation. It creates a temp
    /// directory, writes the sources, runs Tailwind, and returns the generated CSS.
    pub fn compile_once(
        &self,
        css_input: &str,
        sources_input: &str,
    ) -> Result<String, TailwindError> {
        // Create temp directory for isolation
        let tmp_dir = tempfile::tempdir().map_err(TailwindError::TempDir)?;

        let css_input_path = tmp_dir.path().join("input.css");
        let sources_input_path = tmp_dir.path().join("sources.hop");

        // Write input files
        fs::write(css_input_path.as_path(), css_input).map_err(TailwindError::WriteSources)?;
        fs::write(sources_input_path.as_path(), sources_input)
            .map_err(TailwindError::WriteSources)?;

        let css_output_path = tmp_dir.path().join("tailwind-output.css");
        let config = TailwindConfig {
            input_path: css_input_path,
            output_path: css_output_path.clone(),
            working_dir: tmp_dir.path().to_path_buf(),
        };

        self.run_once(&config)?;

        fs::read_to_string(&css_output_path).map_err(TailwindError::WriteSources)
    }

    fn run_once(&self, config: &TailwindConfig) -> Result<(), TailwindError> {
        let input_str = config.input_path.display().to_string();
        let output_str = config.output_path.display().to_string();
        let args = vec!["--input", &input_str, "--output", &output_str, "--minify"];

        let output = std::process::Command::new("tailwindcss")
            .args(&args)
            .current_dir(&config.working_dir)
            .output()
            .map_err(|e| TailwindError::Spawn { source: e })?;

        let stderr = String::from_utf8_lossy(&output.stderr);

        if !output.status.success() {
            return Err(TailwindError::ExecutionFailed {
                stderr: stderr.to_string(),
            });
        }

        if stderr.contains("warning") {
            eprintln!("{stderr}");
        }

        Ok(())
    }
}
