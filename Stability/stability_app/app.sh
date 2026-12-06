#!/usr/bin/env bash
# -----------------------------------------------------------------------------
# Domino App launcher for the Stability App.
# Domino publishes Shiny apps by running this script and proxies them on
# host 0.0.0.0, port 8888. This script locates its own folder so the app runs
# correctly regardless of the working directory it is invoked from.
# -----------------------------------------------------------------------------
set -e

APP_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

R --no-save --slave <<EOF
shiny::runApp(
  appDir = "${APP_DIR}",
  port = 8888,
  host = "0.0.0.0",
  launch.browser = FALSE
)
EOF
