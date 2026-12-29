//! Stream the human report while tests run, or collect one JSON document.

use std::path::Path;

use crate::cli::TestOptions;
use crate::coverage::Summary;
use crate::json::Json;

#[derive(Default)]
struct Details {
    tests: Vec<Json>,
    errors: Vec<Json>,
}

#[derive(Default)]
pub struct TestReport {
    passed: usize,
    failed: usize,
    broken: usize,
    details: Option<Details>,
}

impl TestReport {
    pub fn new(json: bool) -> Self {
        Self {
            details: json.then(Details::default),
            ..Self::default()
        }
    }

    pub fn broken(&mut self, path: &Path, message: String) {
        self.broken += 1;
        if let Some(details) = &mut self.details {
            details.errors.push(Json::object([
                ("file", path.display().to_string().into()),
                ("message", message.into()),
            ]));
        } else {
            eprintln!("{message}");
            println!("  FAIL  does not compile");
        }
    }

    pub fn test(&mut self, path: &Path, name: &str, failure: Option<String>) {
        if failure.is_some() {
            self.failed += 1;
        } else {
            self.passed += 1;
        }
        if let Some(details) = &mut self.details {
            details.tests.push(Json::object([
                ("file", path.display().to_string().into()),
                ("name", name.into()),
                ("passed", failure.is_none().into()),
                ("failure", failure.map_or(Json::Null, Json::from)),
            ]));
        } else if let Some(output) = failure {
            println!("  FAIL  {name}");
            for line in output.lines() {
                println!("        {line}");
            }
        } else {
            println!("  ok    {name}");
        }
    }

    pub fn finish(self, options: &TestOptions, run: Result<Option<Summary>, u8>) -> Result<(), u8> {
        let empty = self.passed + self.failed + self.broken == 0;
        let interrupted = run.is_err();
        let error = if interrupted {
            Some("test run interrupted, see standard error".to_string())
        } else if empty {
            Some(match &options.name {
                Some(name) => format!("no `@test` function has `{name}` in its name"),
                None => "no `@test` functions found".to_string(),
            })
        } else {
            None
        };
        let coverage = run.ok().flatten();
        let threshold = coverage
            .as_ref()
            .zip(options.minimum)
            .and_then(|(summary, minimum)| summary.failure(minimum));
        let ok = error.is_none() && self.failed + self.broken == 0 && threshold.is_none();
        if let Some(details) = self.details {
            let mut report = Json::object([
                ("ok", ok.into()),
                ("passed", self.passed.into()),
                ("failed", self.failed.into()),
                ("tests", details.tests.into()),
                ("buildErrors", details.errors.into()),
                ("error", error.map_or(Json::Null, Json::from)),
            ]);
            if let Some(coverage) = coverage {
                let mut lines = coverage.json();
                if let Some(minimum) = options.minimum {
                    lines.set("minimum", minimum.into());
                    lines.set("meetsMinimum", threshold.is_none().into());
                }
                report.set("coverage", lines);
            }
            println!("{report}");
        } else {
            if interrupted {
                return Err(1);
            }
            if let Some(message) = error {
                eprintln!("error: {message}");
                return Err(1);
            }
            let mut summary = format!("{} passed, {} failed", self.passed, self.failed);
            if self.broken > 0 {
                let files = if self.broken == 1 {
                    "file does"
                } else {
                    "files do"
                };
                summary.push_str(&format!(", {} {files} not compile", self.broken));
            }
            println!("{summary}");
            if let Some(coverage) = coverage {
                coverage.print();
            }
            if let Some(minimum) = options.minimum {
                if let Some(reason) = threshold {
                    eprintln!("error: {reason}");
                } else {
                    println!("Coverage meets the minimum of {minimum}%.");
                }
            }
        }
        if ok { Ok(()) } else { Err(1) }
    }
}
