//! Solved golden fixture verification runs as part of the regular test suite so
//! render regressions fail `./run-tests` without a separate manual command.

#![cfg(feature = "debug-tools")]

use game::game::snapshot::debug;

#[test]
fn solved_goldens_match_approved_references() {
    let report = debug::verify_issues(&[])
        .unwrap_or_else(|error| panic!("solved golden fixture check failed:\n{error}"));
    let summary = report.lines().last().unwrap_or("");
    let checked = summary
        .strip_prefix("all ")
        .and_then(|rest| rest.strip_suffix(" fixtures OK"))
        .and_then(|count| count.parse::<usize>().ok())
        .unwrap_or_else(|| panic!("unexpected verify-issues summary {summary:?}:\n{report}"));
    assert!(
        checked > 0,
        "no solved golden fixtures were checked; snapshot discovery may be broken:\n{report}"
    );
}
