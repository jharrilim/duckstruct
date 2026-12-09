#!/bin/sh
# Renders brand/og-image.html to site/public/og.png (1200×630) with headless Chrome.
# Needs Google Chrome and site/node_modules (for the Space Grotesk font).
set -e
cd "$(dirname "$0")"
CHROME="${CHROME:-/Applications/Google Chrome.app/Contents/MacOS/Google Chrome}"
"$CHROME" --headless --disable-gpu --hide-scrollbars --allow-file-access-from-files \
  --force-device-scale-factor=1 --window-size=1200,630 \
  --virtual-time-budget=3000 \
  --screenshot="$PWD/../site/public/og.png" "file://$PWD/og-image.html"
