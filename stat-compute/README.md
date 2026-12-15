# Public statistical compute sandbox

Reusable GitHub-hosted R and Python smoke tests. This directory contains synthetic examples only. Do not upload unpublished research code, study-specific parameters, results, patient data, credentials, or private-repository archives here. Public Actions logs and artifacts may be visible to anyone. Private research remains in private repositories; call a private workflow for confidential computation (public reusable workflows do not grant free public-runner billing to private callers).

## Running
Open Actions → Statistical compute smoke test → Run workflow on master, or push changes to this directory/workflow. The workflow pins R 4.5.2 and Python 3.12. Base R only; no package installation is required for the smoke test. The runner is ubuntu-24.04. It verifies reproducible random draws, exact binomial intervals, bounded optimization and numeric agreement between R and Python on a synthetic fixture. It uploads outputs and session information (7-day retention). All output is synthetic. This is an infrastructure check, not a validated clinical statistical program or approval to publish private research.

For future public methods, use a reviewed public-safe script and pin dependencies (renv when needed). Keep credentials out of logs, workflow inputs, and artifacts. No secrets are required for this workflow.
