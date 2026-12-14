#!/usr/bin/env bash
# The quickstart demo script (shipped in the `quickstart` demo archive and shown in the
# documentation), run unchanged on a cut-down copy of the demo data: chromosome I of the yeast
# genome and the demo reads that map to it.
set -e
"$NGLESS_BIN" --quiet -t temp quickstart.ngl
mv gene-counts.tsv output.gene-counts.tsv
