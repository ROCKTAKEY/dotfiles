#!/bin/sh
# Run as a regular user on an idle nagi with both Slurm daemons running.
set -eu
test -z "$(squeue -h)"
scratch=$(mktemp -d)
jobs=''
cleanup() {
    for job in $jobs; do scancel "$job" 2>/dev/null || true; done
    rm -rf "$scratch"
}
trap cleanup EXIT
submit() {
    last=$(sbatch --parsable --gres=gpu:1 --output="$scratch/%j.out" "$@")
    jobs="$jobs $last"
}
await_file() {
    for i in $(seq 1 "${2:-120}"); do
        test ! -e "$1" || return 0
        sleep 1
    done
    squeue >&2
    return 1
}
submit -p batch --requeue --wrap="touch '$scratch/batch.'\${SLURM_RESTART_COUNT:-0}; sleep 600"
batch=$last
await_file "$scratch/batch.0"
submit -p interactive --wrap="touch '$scratch/first'; while test ! -f '$scratch/release'; do sleep 1; done"
await_file "$scratch/first"
submit -p interactive --wrap="touch '$scratch/second'"
sleep 5
test "$(squeue -h -j "$last" -o %T)" = PENDING
test "$(squeue -h -j "$batch" -o %T)" = PENDING
touch "$scratch/release"
await_file "$scratch/second"
# A preempted job can have an eligibility delay of two minutes before
# the scheduler can start its next attempt.
await_file "$scratch/batch.1" 300
