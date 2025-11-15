#!/usr/bin/env bash
set -e

echo "Configuring R environment..."

# Install renv if you want reproducibility
R -e "if(!require(renv)) install.packages('renv')"

echo "Done!"