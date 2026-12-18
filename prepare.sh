#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
which Rscript >/dev/null || { echo "Activate your R environment (e.g. conda activate Rnew) first."; exit 1; }
case "${1:-all}" in
  cmaq) apps=(cmaq_maps);;
  emep) apps=(emep_emissions);;
  naei) apps=(naei_emission_maps);;
  all) apps=(cmaq_maps emep_emissions naei_emission_maps);;
  *) echo "Usage: bash prepare.sh [all|cmaq|emep|naei]"; exit 2;;
esac
for app in "${apps[@]}"; do
  Rscript "s03.prepare/prepare_${app}_projection.R"
done
