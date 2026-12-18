#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
case "${1:-all}" in
 cmaq) apps=(cmaq_maps);;
 emep) apps=(emep_emissions);;
 naei) apps=(naei_emission_maps);;
 main) apps=(main);;
 all) apps=(cmaq_maps emep_emissions naei_emission_maps main);;
 *) echo "Usage: bash deploy.sh [all|cmaq|emep|naei|main]"; exit 2;;
esac
for app in "${apps[@]}"; do
  (cd "shinyapp_${app}_projection" && Rscript deploy.R)
done
