#!/bin/bash
# Lanzador en modo Kiosko para macOS — Editor PAGE-XML HTR

APP_DIR="$(cd "$(dirname "$0")" && pwd)"

# Buscar el archivo HTML más reciente del editor en la misma carpeta
HTML_FILE="$(ls -1 "$APP_DIR"/editor_page_xml_htr*.html 2>/dev/null | sort -V | tail -n 1)"

if [ -z "$HTML_FILE" ]; then
  osascript -e 'display alert "Archivo no encontrado" message "Coloca este lanzador en la misma carpeta que editor_page_xml_htr.html" as critical'
  exit 1
fi

# Codificar espacios si la ruta los tuviera
ENCODED_PATH="$(python3 -c 'import urllib.parse, sys; print(urllib.parse.quote(sys.argv[1]))' "$HTML_FILE")"
FILE_URL="file://${ENCODED_PATH}"

# Detectar Google Chrome, Chromium o Microsoft Edge
if [ -x "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome" ]; then
  BROWSER="/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
elif [ -x "/Applications/Chromium.app/Contents/MacOS/Chromium" ]; then
  BROWSER="/Applications/Chromium.app/Contents/MacOS/Chromium"
elif [ -x "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge" ]; then
  BROWSER="/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge"
else
  osascript -e 'display alert "Navegador no encontrado" message "Instala Google Chrome, Chromium o Microsoft Edge para usar el modo kiosko con auto-guardado." as critical'
  exit 1
fi

PROFILE_DIR="$HOME/Library/Application Support/HTR_Editor_Kiosk_Profile"

# Lanzar en modo Kiosko (para salir: Cmd + Q)
"$BROWSER" \
  --user-data-dir="$PROFILE_DIR" \
  --no-first-run \
  --no-default-browser-check \
  --kiosk "$FILE_URL" >/dev/null 2>&1 &

# Alternativa Modo App a pantalla completa:
# "$BROWSER" --user-data-dir="$PROFILE_DIR" --no-first-run --app="$FILE_URL" --start-fullscreen >/dev/null 2>&1 &

exit 0