# Fortran 2018 snap-loading sweep

`snap_loading.f90` models a single-degree-of-freedom mass with a clearance
spring and a negative-stiffness branch stabilized by cubic hardening. The
tabulated stiffness ratio is the magnitude of the negative branch divided by
the base spring stiffness. It uses
fixed-step classical RK4, harmonic forcing, and runs each case at `dt=0.001 s`
and `dt/2` for a peak-displacement convergence comparison.

The full parameter grid is 4 gaps x 4 snap-stiffness ratios x 4 damping ratios
(64 cases). The smoke lane is an 8-case short grid. Each case reports maximum
tensile spring force and corresponding stress (assuming a 100 mm^2 section),
maximum absolute spring/external force, amplification relative to linear static
deflection, damping energy dissipated, timestep convergence, and snap-threshold
crossings. CSV rows are flushed after every completed case; a JSON checkpoint
is rewritten and flushed at the same point. Existing case IDs in a block CSV
are skipped, so a partially completed block can be resumed from its artifact.

## Run a short smoke check

On a local machine with gfortran:

```sh
gfortran -std=f2018 -O2 -Wall -Wextra -fcheck=all snap_loading.f90 -o snap_loading
mkdir -p results/smoke
./snap_loading smoke 0 16 results
```

The local full-lane validation snapshot in `validation-local/` is kept
separate from cloud-run artifacts and is not evidence of a GitHub-hosted run.

In GitHub Actions, use **Fortran snap-loading sweep → Run workflow → smoke**.
The short lane runs automatically on relevant pushes and pull requests.

## Run and resume the full sweep on free cloud runners

The repository is public; use only GitHub-hosted `ubuntu-latest` standard
runners. A job is capped at 300 minutes (below the hosted-runner job limit), and
the largest selectable block is 32 cases. The full lane has 64 cases and defaults
to blocks of 16: blocks 0-3, one job at a time. This uses no paid runner type.

Start block 0 without a resume run ID. For each later block, restore the artifact
from the most recently completed run so prior CSV/JSON checkpoints are carried
forward. In the Actions UI, copy that run's ID and enter it as `resume_run_id`.
The same process resumes a partial block: completed case IDs in its CSV are
skipped, while the JSON status and flushed CSV reflect progress. Do not start a
new full sweep with a prior run ID unless you intend to resume that sweep.

Equivalent manual commands using GitHub CLI:

```sh
gh workflow run snap-loading.yml --ref feat/fortran-snap-loading-rk4 \
  -f lane=full -f block=0 -f block_size=16
# Wait for completion, then obtain the latest run ID with:
gh run list --workflow snap-loading.yml --limit 1
# Start the next block using that prior run's ID:
gh workflow run snap-loading.yml --ref feat/fortran-snap-loading-rk4 \
  -f lane=full -f block=1 -f block_size=16 -f resume_run_id=RUN_ID
```

Repeat sequentially for blocks 2 and 3, always using the immediately preceding
run ID. Each run publishes the accumulated `results/` tree as the
`snap-checkpoints` artifact (30-day retention). Download it with:

```sh
gh run download RUN_ID --name snap-checkpoints
```

Each lane/block has `block-NNN.csv` and `block-NNN.json`; the CSV contains
measurements, and the JSON records the expected/completed counts, last case, and
whether that block is complete. The `.log` file contains the run's combined
stdout/stderr. A failed block run remains resumable by passing its run ID on the
next dispatch.

Before this workflow exists on the default branch, GitHub only offers
`workflow_dispatch` once it is registered there. The first cloud run for this
change is therefore triggered by the feature-branch push whose commit message
starts with `[snap-full]`; it runs full block 0. Once the workflow is available
on the default branch, use the manual dispatch commands above to run later
blocks and restore prior-run artifacts.
