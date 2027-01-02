#!/usr/bin/env bash
# Collect missing parser, evaluation, and CLI benchmark CSVs for main-branch
# commits starting at START_COMMIT.
#
# A commit is treated as complete only when all of these files exist in
# RESULTS_DIR:
#   results-evaluation-<short-hash>.csv
#   results-parser-<short-hash>.csv
#   results-evaluation_cli-<short-hash>.csv
#
# commits.txt is rewritten with the full hash of every incomplete commit.
# Parser and evaluation benches compile that commit, so those runs check it
# out. Haskell benches write CSVs under dhall/; those files are moved into
# RESULTS_DIR.
#
# CLI benches use the current main-branch harness and fixtures, plus a dhall
# executable for the target commit stored as EXE_DIR/dhall-<full-hash>. An
# existing non-empty executable is reused. If the executable is missing, that
# commit is checked out, the executable is built, and main is restored before
# the CLI benches run. The CLI CSV is written in the repository root and moved
# into RESULTS_DIR.
#
# The main branch is restored on exit, including after a failure.
set -euo pipefail

START_COMMIT=12d87a9f391600a76ccf54a41be1815042bbc838
ROOT=$(cd "$(dirname "$0")" && pwd)
RESULTS_DIR="${ROOT}/../dhall-local-benchmarks"
EXE_DIR="${ROOT}/../dhall-exe"
COMMITS_FILE="${ROOT}/commits.txt"
EVAL_SCRIPT="${ROOT}/run_evaluation_benchmarks.sh"
PARSER_SCRIPT="${ROOT}/run_parser_benchmarks.sh"
CLI_SCRIPT="${ROOT}/run_cli_evaluation_benchmarks.sh"

cd "${ROOT}"

if ! git rev-parse --verify --quiet "${START_COMMIT}^{commit}" >/dev/null; then
    echo "error: start commit not found: ${START_COMMIT}" >&2
    exit 1
fi

if ! git merge-base --is-ancestor "${START_COMMIT}" main; then
    echo "error: ${START_COMMIT} is not an ancestor of main" >&2
    exit 1
fi

if [[ ! -f "${EVAL_SCRIPT}" || ! -f "${PARSER_SCRIPT}" || ! -f "${CLI_SCRIPT}" ]]; then
    echo "error: benchmark scripts are missing from ${ROOT}" >&2
    exit 1
fi

mkdir -p "${RESULTS_DIR}" "${EXE_DIR}"
RESULTS_DIR=$(cd "${RESULTS_DIR}" && pwd)
EXE_DIR=$(cd "${EXE_DIR}" && pwd)

# Keep copies of the current Haskell bench scripts. Older commits may not
# contain the same runners, and historical copies use different flags.
SCRIPT_COPIES=$(mktemp -d "${TMPDIR:-/tmp}/missing-benchmarks.XXXXXX")
cp "${EVAL_SCRIPT}" "${PARSER_SCRIPT}" "${SCRIPT_COPIES}/"

restore_main() {
    local status=$?
    rm -rf "${SCRIPT_COPIES}"
    if ! git checkout main; then
        echo "error: failed to check out main" >&2
        if [[ ${status} -eq 0 ]]; then
            status=1
        fi
    fi
    exit "${status}"
}
trap restore_main EXIT

short_hash() {
    git rev-parse --short=8 "$1"
}

eval_csv() {
    echo "${RESULTS_DIR}/results-evaluation-$(short_hash "$1").csv"
}

parser_csv() {
    echo "${RESULTS_DIR}/results-parser-$(short_hash "$1").csv"
}

cli_csv() {
    echo "${RESULTS_DIR}/results-evaluation_cli-$(short_hash "$1").csv"
}

exe_path() {
    echo "${EXE_DIR}/dhall-$1"
}

move_csv() {
    local src=$1
    local dest=$2
    if [[ -f "${src}" ]]; then
        mv -f "${src}" "${dest}"
    fi
}

checkout_commit() {
    git checkout --detach "$1"
}

checkout_main() {
    git checkout main
}

# Build dhall for a commit that is already checked out.
build_dhall_exe() {
    local full=$1
    local target
    local built

    target=$(exe_path "${full}")
    echo "Building dhall executable for ${full}"
    stack build dhall
    built=$(stack exec -- which dhall)
    cp "${built}" "${target}"
    chmod +x "${target}"
}

: > "${COMMITS_FILE}"

# Oldest first, including START_COMMIT and the current tip of main.
while IFS= read -r commit; do
    if [[ -f "$(eval_csv "${commit}")" && -f "$(parser_csv "${commit}")" && -f "$(cli_csv "${commit}")" ]]; then
        continue
    fi
    printf '%s\n' "${commit}" >> "${COMMITS_FILE}"
done < <(git rev-list --reverse "${START_COMMIT}^..main")

missing_count=$(wc -l < "${COMMITS_FILE}" | tr -d ' ')
echo "Wrote ${missing_count} commit(s) to ${COMMITS_FILE}"

if [[ "${missing_count}" -eq 0 ]]; then
    echo "All commits already have parser, evaluation, and CLI results."
    exit 0
fi

while IFS= read -r commit; do
    [[ -z "${commit}" ]] && continue

    echo "=== ${commit} ==="

    short=$(short_hash "${commit}")
    eval_dest=$(eval_csv "${commit}")
    parser_dest=$(parser_csv "${commit}")
    cli_dest=$(cli_csv "${commit}")
    eval_src="${ROOT}/dhall/results-evaluation-${short}.csv"
    parser_src="${ROOT}/dhall/results-parser-${short}.csv"
    cli_src="${ROOT}/results-evaluation_cli-${short}.csv"
    dhall_exe=$(exe_path "${commit}")

    need_eval=0
    need_parser=0
    need_cli=0
    need_build=0
    if [[ ! -f "${eval_dest}" ]]; then
        need_eval=1
    fi
    if [[ ! -f "${parser_dest}" ]]; then
        need_parser=1
    fi
    if [[ ! -f "${cli_dest}" ]]; then
        need_cli=1
        if [[ ! -s "${dhall_exe}" ]]; then
            need_build=1
        fi
    fi

    if [[ "${need_eval}" -eq 1 || "${need_parser}" -eq 1 || "${need_build}" -eq 1 ]]; then
        checkout_commit "${commit}"

        if [[ "${need_eval}" -eq 1 ]]; then
            if [[ -f "${eval_src}" ]]; then
                echo "Moving existing evaluation CSV for ${short}"
                move_csv "${eval_src}" "${eval_dest}"
            else
                echo "Running evaluation benchmarks for ${short}"
                bash "${SCRIPT_COPIES}/run_evaluation_benchmarks.sh"
                move_csv "${eval_src}" "${eval_dest}"
            fi
            if [[ ! -f "${eval_dest}" ]]; then
                echo "error: evaluation CSV was not produced for ${commit}" >&2
                exit 1
            fi
        else
            echo "Evaluation results already present for ${short}"
        fi

        if [[ "${need_parser}" -eq 1 ]]; then
            if [[ -f "${parser_src}" ]]; then
                echo "Moving existing parser CSV for ${short}"
                move_csv "${parser_src}" "${parser_dest}"
            else
                echo "Running parser benchmarks for ${short}"
                bash "${SCRIPT_COPIES}/run_parser_benchmarks.sh"
                move_csv "${parser_src}" "${parser_dest}"
            fi
            if [[ ! -f "${parser_dest}" ]]; then
                echo "error: parser CSV was not produced for ${commit}" >&2
                exit 1
            fi
        else
            echo "Parser results already present for ${short}"
        fi

        if [[ "${need_build}" -eq 1 ]]; then
            build_dhall_exe "${commit}"
        fi

        checkout_main
    else
        echo "Evaluation results already present for ${short}"
        echo "Parser results already present for ${short}"
    fi

    if [[ "${need_cli}" -eq 1 ]]; then
        if [[ -f "${cli_src}" ]]; then
            echo "Moving existing CLI CSV for ${short}"
            move_csv "${cli_src}" "${cli_dest}"
        else
            if [[ ! -s "${dhall_exe}" ]]; then
                echo "error: dhall executable missing for ${commit}: ${dhall_exe}" >&2
                exit 1
            fi
            echo "Using existing executable ${dhall_exe}"
            echo "Running CLI benchmarks for ${short} on main"
            set +e
            DHALL="${dhall_exe}" bash "${CLI_SCRIPT}" --commit "${commit}"
            cli_status=$?
            set -e
            move_csv "${cli_src}" "${cli_dest}"
            if [[ ! -f "${cli_dest}" ]]; then
                echo "error: CLI CSV was not produced for ${commit}" >&2
                exit 1
            fi
            if [[ ${cli_status} -ne 0 ]]; then
                echo "warning: CLI benchmarks for ${short} reported failures; CSV was kept" >&2
            fi
        fi
    else
        echo "CLI results already present for ${short}"
    fi
done < "${COMMITS_FILE}"

echo "Finished collecting missing benchmark results."
