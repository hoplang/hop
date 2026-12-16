use anyhow::{Context, Result, bail};
use std::{path::Path, process};

/// Bundle a JS/TS file using esbuild, returning the bundled JS as a string.
pub fn bundle_script(input_path: &Path, minify: bool) -> Result<String> {
    let path_str = input_path.display().to_string();
    let mut args = vec![path_str.as_str(), "--bundle", "--format=esm"];

    if minify {
        args.push("--minify");
    }

    let output = process::Command::new("esbuild")
        .args(&args)
        .output()
        .with_context(|| "Failed to run esbuild. Is esbuild installed and on your PATH?")?;

    if !output.status.success() {
        let stderr = String::from_utf8_lossy(&output.stderr);
        bail!("esbuild failed:\n{}", stderr);
    }

    let js = String::from_utf8(output.stdout).context("esbuild output is not valid UTF-8")?;

    Ok(js)
}
