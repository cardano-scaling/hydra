alias c := check
alias t := test
alias l := lint

[private]
default:
  @just --list

# run 'selfci'
ci:
  selfci check --print-output

# Test benchmark publishing, then run the nix checks with "nix-fast-build".
check:
  node --test .github/scripts/publish-benchmark-comment.test.js
  nix-fast-build \
    --flake ".#checks.$(nix eval --impure --raw --expr builtins.currentSystem)" \
    --no-link \
    --skip-cached

# run cabal tests, optionally with a tasty `--pattern`.
# `--keep-going` so failures in one test-suite don't hide failures in others;
# `{suite}` is substituted with the test-suite name by `runHydraTests`, so a
# single `just test` produces one HTML+XML report per package and an
# index.html that links them.
#
# The pattern is wrapped in /.../ so tasty matches it as a literal substring
# of the test path (a bare word like `expired-lease` is otherwise read as
# the awk expression `expired - lease`, which evaluates to 0 and matches
# nothing). Hyphens are translated to spaces so a shell-friendly hyphenated
# token like `expired-lease` matches a test named `expired lease` — handy
# because tasty matches `/.../` content verbatim (including spaces) rather
# than as full regex.
#
# Example:
#   just test hydra-node expired-lease       # → --pattern=/expired lease/
[doc("run cabal tests, optionally with a tasty --pattern; e.g. `just test hydra-node expired-lease`")]
test PKG="all" PATTERN="":
  #!/usr/bin/env bash
  set -euo pipefail
  mkdir -p test-reports
  rm -f test-reports/*.xml test-reports/*.html
  args=(
    --keep-going
    "--test-options=--html=$(pwd)/test-reports/{suite}.html --xml=$(pwd)/test-reports/{suite}.xml"
  )
  if [ -n "{{PATTERN}}" ]; then
    needle=$(printf %s "{{PATTERN}}" | tr '-' ' ')
    # --test-option (singular) passes ARG verbatim, while --test-options
    # (plural) splits on whitespace — so use the singular form for the
    # pattern, which usually contains spaces after the hyphen rewrite.
    args+=("--test-option=--pattern=/${needle}/")
  fi
  cabal test {{PKG}} "${args[@]}"
  just test-index

# emit ./test-reports/index.html linking to per-suite HTML reports, with
# pass/fail/error counts pulled from the per-suite JUnit XML.
#
# Note: This was written with Claude; so don't worry too much about the HTML
# detail, or changing it.
[doc("emit ./test-reports/index.html linking the per-suite HTML reports")]
test-index:
  #!/usr/bin/env bash
  set -euo pipefail
  cd test-reports
  shopt -s nullglob
  failed=0
  total=0
  xmls=(*.xml)
  if [ ${#xmls[@]} -eq 0 ]; then
    echo "no test-reports/*.xml found — run 'just test' first" >&2
    exit 1
  fi
  {
    echo '<!doctype html><meta charset="utf-8"><title>Hydra test reports</title>'
    echo '<style>'
    echo 'body{font-family:system-ui,sans-serif;max-width:50rem;margin:2rem auto;padding:0 1rem;color:#222}'
    echo 'h1{font-size:1.4rem}table{border-collapse:collapse;width:100%}'
    echo 'th,td{padding:.4rem .7rem;text-align:left;border-bottom:1px solid #e3e3e3}'
    echo 'th{font-weight:600;background:#f7f7f7}td.num{text-align:right;font-variant-numeric:tabular-nums}'
    echo 'tr.fail td:first-child::before{content:"✗ ";color:#b00}'
    echo 'tr.ok td:first-child::before{content:"✓ ";color:#080}'
    echo 'a{color:#06c;text-decoration:none}a:hover{text-decoration:underline}'
    echo '</style>'
    echo "<h1>Hydra test reports <small style=\"font-weight:normal;color:#777\">— generated $(date '+%Y-%m-%d %H:%M:%S')</small></h1>"
    echo '<table><thead><tr><th>Suite</th><th class="num">Tests</th><th class="num">Failed</th><th class="num">Errors</th><th>Generated</th></tr></thead><tbody>'
    for xml in "${xmls[@]}"; do
      suite="${xml%.xml}"
      html="${suite}.html"
      attrs=$(head -c 4096 "$xml" || true)
      tests=$(printf %s "$attrs" | grep -oE 'tests="[0-9]+"'    | head -1 | grep -oE '[0-9]+' || echo "?")
      fails=$(printf %s "$attrs" | grep -oE 'failures="[0-9]+"' | head -1 | grep -oE '[0-9]+' || echo "0")
      errs=$(printf %s  "$attrs" | grep -oE 'errors="[0-9]+"'   | head -1 | grep -oE '[0-9]+' || echo "0")
      if [ "$tests" = "?" ]; then
        echo "cannot read test count from $xml" >&2
        failed=1
      else
        total=$((total + tests))
      fi
      mtime=$(date -r "$xml" '+%Y-%m-%d %H:%M:%S')
      cls="ok"
      if [ "${fails:-0}" != "0" ] || [ "${errs:-0}" != "0" ]; then cls="fail"; failed=1; fi
      if [ -f "$html" ]; then link="<a href=\"$html\">$suite</a>"; else link="$suite"; fi
      echo "<tr class=\"$cls\"><td>$link</td><td class=\"num\">$tests</td><td class=\"num\">$fails</td><td class=\"num\">$errs</td><td>$mtime</td></tr>"
    done
    echo '</tbody></table>'
  } > index.html
  echo "wrote test-reports/index.html (${#xmls[@]} suites)"
  if [ "$total" -eq 0 ]; then
    echo "no tests selected — check the package and test pattern" >&2
    exit 1
  fi
  # 'cabal test --keep-going' exits 0 even when a suite fails, so this is what
  # makes 'just test' fail.
  [ "$failed" -eq 0 ] || { echo "failing suites, see test-reports/index.html" >&2; exit 1; }

# run one package's nix test suite N times, stopping at the first failure.
# PATTERN is a raw tasty --pattern.
#
# example:
#
# > just stress-test hydra-node 1
[doc("run one package's nix test suite N times, stopping at the first failure")]
stress-test PKG N PATTERN="":
  #!/usr/bin/env bash
  set -euo pipefail
  cd {{PKG}}
  for i in $(seq 1 {{N}}); do
    echo "=== stress-test {{PKG}} iteration $i/{{N}}"
    if [ -n "{{PATTERN}}" ]; then
      nix develop .#{{PKG}}-tests --command tests -p "{{PATTERN}}" || { echo "FAILED at iteration $i"; exit 1; }
    else
      nix develop .#{{PKG}}-tests --command tests || { echo "FAILED at iteration $i"; exit 1; }
    fi
  done

# format, and build with -Werror and strict linting flags.
#
# Uses a dedicated --builddir so the strict -Werror / extra -W… flags here
# don't invalidate the regular dist-newstyle artifacts used by 'just test',
# cabal repl, etc. (cabal keys its build cache on ghc-options, so mixing the
# two would force a full rebuild on every switch).
# Runs the formatter AND the -Werror build even when the former fails, so a
# formatting/typos failure cannot silently mask compiler findings, and ends
# with an unambiguous status line that survives output truncation.
[doc("format, and build with -Werror and strict linting flags")]
lint PKG="all":
  #!/usr/bin/env bash
  set -euo pipefail
  rc=0
  nix fmt || rc=1
  python3 scripts/test_bench_e2e_diff.py || rc=1
  python3 demo/test_prepare_devnet.py || rc=1
  python3 demo/lifecycle/test_record.py || rc=1
  bash spec/check-error-codes.sh || rc=1
  cabal build {{PKG}} \
    --builddir=dist-newstyle-lint \
    --ghc-options="-Werror \
      -Wall \
      -Wcompat \
      -Widentities \
      -Wincomplete-record-updates \
      -Wincomplete-uni-patterns \
      -Wmissing-deriving-strategies \
      -Wredundant-constraints \
      -Wunused-packages" || rc=1
  if [ "$rc" -ne 0 ]; then echo "lint: FAILED" >&2; exit 1; fi
  echo "lint: OK"

# serve the documentation locally. Generates the (git-ignored) transaction-cost
# benchmark page first, so it renders locally exactly like it does in CI (which
# generates it from nix/hydra/docs.nix). Uses cabal to build tx-cost since the
# nix benchmark exe does not run on darwin. The yarn start hook also generates
# the HeadLogic Mermaid page from the current Crem topologies.
[doc("serve the documentation locally (generates the tx-cost benchmark page first)")]
docs:
  #!/usr/bin/env bash
  set -euo pipefail
  nix develop .#default --command bash -c '
    cabal run hydra-node:tx-cost -- --seed 42 --output-directory docs/benchmarks
    cd docs
    yarn install --frozen-lockfile
    yarn start'

# Measure ReqTx, ReqSn, partial/final AckSn and state aggregation.
# BENCH_MAX_UTXO=32767 includes all supported UTxO sizes; BENCH_SEED defaults to 42.
[doc("run the hydra-node transaction and snapshot micro-benchmarks")]
bench-snapshot OPTIONS="":
  #!/usr/bin/env bash
  set -euo pipefail
  mkdir -p test-reports
  cabal bench hydra-node:snapshot \
    --benchmark-options "--json $(pwd)/test-reports/snapshot-bench.json {{OPTIONS}}"

# run the end-to-end cluster benchmark on a dataset file, e.g.
# `just bench-e2e hydra-cluster/datasets/3-nodes.json`
[doc("run the end-to-end cluster benchmark on a dataset file")]
bench-e2e DATASET:
  #!/usr/bin/env bash
  set -euo pipefail
  outdir=$(mktemp -d bench-e2e-XXXX --tmpdir)
  nix develop .#hydra-cluster-bench \
    --command bench-e2e single "{{DATASET}}" --output-directory "$outdir"
  echo "Results in: $outdir"

# Typecheck the literate-Agda sources and render spec/_build/hydra-spec.pdf in
# place; mirrors `nix build .#spec` but reuses the working tree for fast
# iteration, and re-runs only when a source is newer than the PDF (see
# spec/build.sh).
#
# The spec toolchain lives in its own dev shell (nix/hydra/spec.nix) so that it
# is not in every developer's default shell, hence the explicit `nix develop`.
[doc("typecheck the literate-Agda sources and render spec/_build/hydra-spec.pdf")]
spec:
  nix develop .#spec --command spec/build.sh
