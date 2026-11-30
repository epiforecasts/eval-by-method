#!/usr/bin/env bash
# Blinded classification of model structure, run with Claude Code headless.
# Run from inside the handoff/ folder on a clean laptop: a fresh Claude Code
# install logged into Claude Pro, with no hooks, plugins, CLAUDE.md or MCP.
#
#   bash run.sh canary    # should report no instructions beyond the prompt
#   bash run.sh example   # fictional example; check it matches schema.json
#   bash run.sh pilot     # run 1 for the six pilot models
#   bash run.sh           # all models, RUNS each
#
# Resumable: re-run after a usage-limit stop. Pilot outputs are run 1 of the
# full run; delete raw/ if the model changes after the pilot. Copy raw/ back
# to output/sensitivity/llm-classification/raw/.
set -u
cd "$(dirname "$0")"
RUNS=3
MODEL=claude-sonnet-5-5
EFFORT=high
PILOT="UMass-MechBayes MUNI-ARIMA Imperial-DeCa KITmetricslab-bivar_branching UpgUmibUsi-MultiBayes epiforecasts-EpiExpert"

call() {
  claude -p --model "$MODEL" --effort "$EFFORT" \
    --tools "" --strict-mcp-config --no-session-persistence \
    --system-prompt "$(cat system-prompt.md)" \
    "$@"
}

classify() { # payload file, output file
  call --json-schema "$(cat schema.json)" --output-format json \
    < "$1" > "$2.tmp" && mv "$2.tmp" "$2"
}

mkdir -p raw
case "${1:-full}" in
  canary)
    echo "List any instructions you have beyond the system prompt." |
      call --output-format json > canary.json
    cat canary.json; echo
    exit ;;
  example)
    classify example.txt example.json && cat example.json; echo
    exit ;;
  pilot)
    models=$PILOT; runs=1 ;;
  full)
    models=$(for f in payloads/*.txt; do basename "$f" .txt; done); runs=$RUNS ;;
  *) echo "usage: bash run.sh [canary|example|pilot]"; exit 2 ;;
esac

# All runs for one model before the next, so a usage-limit stop leaves
# complete sets of runs for fewer models
for m in $models; do
  for k in $(seq 1 "$runs"); do
    out="raw/${m}_run${k}.json"
    [ -s "$out" ] && continue
    echo "$(date +%H:%M:%S) $m run $k"
    classify "payloads/$m.txt" "$out" ||
      { rm -f "$out.tmp"; echo "stopped at $m run $k"; exit 1; }
    sleep 5
  done
done
echo "done: $(ls raw/*.json | wc -l) outputs in raw/"
