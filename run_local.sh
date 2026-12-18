#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
case "${1:-cmaq}" in
 cmaq) app=shinyapp_cmaq_maps_projection; default_port=3838;;
 emep) app=shinyapp_emep_emissions_projection; default_port=3839;;
 naei) app=shinyapp_naei_emission_maps_projection; default_port=3840;;
 main) app=shinyapp_main_projection; default_port=3841;;
 *) echo "Usage: bash run_local.sh [cmaq|emep|naei|main] [port]"; exit 2;;
esac
export CMAQ_APP_DIR="$app" CMAQ_APP_PORT="${2:-$default_port}"
Rscript -e 'shiny::runApp(Sys.getenv("CMAQ_APP_DIR"),host="127.0.0.1",port=as.integer(Sys.getenv("CMAQ_APP_PORT")),launch.browser=FALSE)'
