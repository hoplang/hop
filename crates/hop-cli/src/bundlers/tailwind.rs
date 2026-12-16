use anyhow::{Context, Result, bail};
use std::{fs, process};

pub fn compile_css(css_input: &str, sources: &str) -> Result<String> {
    let tmp_dir = tempfile::tempdir().context("Failed to create temp directory")?;
    let input_path = tmp_dir.path().join("input.css");
    let output_path = tmp_dir.path().join("tailwind-output.css");

    fs::write(&input_path, css_input).context("Failed to write Tailwind input")?;
    fs::write(tmp_dir.path().join("sources.hop"), sources)
        .context("Failed to write sources file")?;

    let output = process::Command::new("tailwindcss")
        .arg("--input")
        .arg(&input_path)
        .arg("--output")
        .arg(&output_path)
        .arg("--minify")
        .current_dir(tmp_dir.path())
        .output()
        .context("Failed to run tailwindcss. Is tailwindcss installed and on your PATH?")?;

    let stderr = String::from_utf8_lossy(&output.stderr);

    if !output.status.success() {
        bail!("Tailwind CSS failed:\n{}", stderr);
    }

    if stderr.contains("warning") {
        eprintln!("{stderr}");
    }

    let css = fs::read_to_string(&output_path).context("Failed to read Tailwind output")?;

    Ok(css)
}
