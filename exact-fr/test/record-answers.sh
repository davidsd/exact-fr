#!/bin/bash
# record-answers.sh PROGRAM [SDPB-ENVIRONMENT]: run the program exact-fr-record, which is built with
# --flag exact-fr:development, and keep the solutions of the solvers in test-fixtures/library. The tests'
# stand-ins for the solvers find them there. The certificates are kept too, without their provenance: the
# tests of the library compare theirs with them.
set -euo pipefail
program=$(realpath "$1")
fixtures=$(realpath "$(dirname "$0")/../../test-fixtures")/library
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
"$program" "$work" "${@:2}"
rm -rf "$fixtures"
rsync -a --prune-empty-dirs --include='*/' --include='lp-*.sol' --include='out.txt' --include='x.txt' \
  --include='Y_matrix_*.txt' --include='problem.qsdp' --include='certificate.qcert' --exclude='*' "$work/" "$fixtures/"
sed -i '/^provenance|/d' "$fixtures"/*/certificate.qcert
