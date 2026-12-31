#!/usr/bin/env bash
set -euo pipefail

url="${1:-}"
if [[ ! "$url" =~ ^https://[^[:space:]\'\"]+$ ]]; then
  echo "Usage: bash setup.sh https://YOUR-NAME.github.io/ma-economy-display/"
  exit 1
fi
if [[ "$EUID" -eq 0 ]]; then
  echo "Run this without sudo. It asks for permission when it needs to."
  exit 1
fi

sudo apt-get update
sudo apt-get install -y curl
if ! command -v chromium >/dev/null && ! command -v chromium-browser >/dev/null; then
  sudo apt-get install -y chromium || sudo apt-get install -y chromium-browser
fi

mkdir -p "$HOME/.config/labwc" "$HOME/.config/ma-display"
printf '%s\n' "$url" > "$HOME/.config/ma-display/url"

cat > "$HOME/.config/ma-display/kiosk.sh" <<'SCRIPT'
#!/usr/bin/env bash
url="$(cat "$HOME/.config/ma-display/url")"
browser="$(command -v chromium || command -v chromium-browser)"
for _ in $(seq 1 30); do
  curl -fsS --max-time 5 -o /dev/null "$url" && break
  sleep 2
done
while true; do
  "$browser" --kiosk --noerrdialogs --disable-infobars --no-first-run \
    --disable-session-crashed-bubble --disable-features=Translate \
    --password-store=basic --user-data-dir="$HOME/.config/ma-display/browser" "$url"
  sleep 5
done
SCRIPT
chmod +x "$HOME/.config/ma-display/kiosk.sh"

autostart="$HOME/.config/labwc/autostart"
touch "$autostart"
if ! grep -q "ma-display/kiosk.sh" "$autostart"; then
  printf '%s\n' '"$HOME/.config/ma-display/kiosk.sh" &' >> "$autostart"
fi

sudo raspi-config nonint do_boot_behaviour B4
sudo raspi-config nonint do_blanking 1

echo "Done. Restart with: sudo reboot"
