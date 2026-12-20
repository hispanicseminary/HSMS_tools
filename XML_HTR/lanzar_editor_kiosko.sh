 #!/usr/bin/env bash
# Lanzador en modo Kiosko para Linux — Editor PAGE-XML HTR

APP_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

HTML_FILE="$(ls -1 "$APP_DIR"/editor_page_xml_htr*.html 2>/dev/null | sort -V | tail -n 1)"

if [ -z "$HTML_FILE" ]; then
  echo "[ERROR] No se encontró ningún archivo editor_page_xml_htr*.html en: $APP_DIR" >&2
  exit 1
fi

if command -v python3 >/dev/null 2>&1; then
  ENCODED_PATH="$(python3 -c 'import urllib.parse, sys; print(urllib.parse.quote(sys.argv[1]))' "$HTML_FILE")"
else
  ENCODED_PATH="${HTML_FILE// /%20}"
fi
FILE_URL="file://${ENCODED_PATH}"

# Buscar ejecutable de Chrome, Chromium o Edge
BROWSER=""
for candidate in google-chrome google-chrome-stable chromium chromium-browser microsoft-edge microsoft-edge-stable; do
  if command -v "$candidate" >/dev/null 2>&1; then
    BROWSER="$candidate"
    break
  fi
done

if [ -z "$BROWSER" ]; then
  echo "[ERROR] Instala Google Chrome, Chromium o Microsoft Edge para ejecutar el modo kiosko." >&2
  exit 1
fi

PROFILE_DIR="${XDG_CONFIG_HOME:-$HOME/.config}/htr_editor_kiosk_profile"

# Lanzar en modo Kiosko (para salir: Alt + F4)
nohup "$BROWSER" \
  --user-data-dir="$PROFILE_DIR" \
  --no-first-run \
  --no-default-browser-check \
  --kiosk "$FILE_URL" >/dev/null 2>&1 &

# Alternativa Modo App a pantalla completa:
# nohup "$BROWSER" --user-data-dir="$PROFILE_DIR" --no-first-run --app="$FILE_URL" --start-fullscreen >/dev/null 2>&1 &

exit 0