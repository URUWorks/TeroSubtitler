#!/bin/bash
# Arma "Tero Subtitler.app" en el Escritorio a partir de los archivos de esta carpeta:
#   Languages/     idiomas, van a Contents/Resources/Languages
#   Dictionaries/ OCR/ CustomFormat/   copias de bin, van a Contents/Resources/
#   tero.app       plantilla del bundle (Info.plist, icono, recursos)
#   tero-intel     binario x86_64
#   tero-silicon   binario arm64 (se unen con lipo en un binario universal)
#   frameworks/    dylibs que van a Contents/Frameworks
set -euo pipefail

FRAMEWORKS_DIR="frameworks"
HERE="$(cd "$(dirname "$0")" && pwd)"
SRC_APP="$HERE/tero.app"
DEST_APP="$HOME/Desktop/Tero Subtitler.app"

# Modo nightly: NIGHTLY=1 en el entorno (CI) o un archivo vacío llamado NIGHTLY en esta
# carpeta (doble clic). Cambia nombre, bundle id e icono para que se distinga del estable
# y pueda instalarse al lado.
NIGHTLY="${NIGHTLY:-0}"
[ -f "$HERE/NIGHTLY" ] && NIGHTLY=1
if [ "$NIGHTLY" = "1" ]; then
  DEST_APP="$HOME/Desktop/Tero Subtitler Nightly.app"
fi

die() { echo "ERROR: $*" >&2; echo; read -n 1 -s -r -p "Presioná una tecla para cerrar..."; exit 1; }

[ -d "$SRC_APP" ] || die "No encuentro tero.app en $HERE"
[ -d "$HERE/$FRAMEWORKS_DIR" ] || die "No encuentro la carpeta $FRAMEWORKS_DIR en $HERE"
[ -d "$HERE/Languages" ] || die "No encuentro la carpeta Languages en $HERE"
for d in Dictionaries OCR CustomFormat; do
  [ -d "$HERE/$d" ] || die "No encuentro la carpeta $d en $HERE"
done
[ -f "$HERE/tero-intel" ]   || die "No encuentro el binario tero-intel en $HERE"
[ -f "$HERE/tero-silicon" ] || die "No encuentro el binario tero-silicon en $HERE"
lipo "$HERE/tero-intel"   -verify_arch x86_64 2>/dev/null || die "tero-intel no es un binario x86_64"
lipo "$HERE/tero-silicon" -verify_arch arm64  2>/dev/null || die "tero-silicon no es un binario arm64"

# Nombre del ejecutable según el Info.plist del bundle (Lazarus usa "tero")
EXE="$(/usr/libexec/PlistBuddy -c 'Print :CFBundleExecutable' "$SRC_APP/Contents/Info.plist" 2>/dev/null || echo tero)"

echo "==> Copiando tero.app a \"$DEST_APP\""
rm -rf "$DEST_APP"
ditto "$SRC_APP" "$DEST_APP"

echo "==> Uniendo tero-intel + tero-silicon en Contents/MacOS/$EXE"
mkdir -p "$DEST_APP/Contents/MacOS"
# Lazarus deja Contents/MacOS/tero como enlace simbólico al binario: se reemplaza por el archivo real
rm -f "$DEST_APP/Contents/MacOS/$EXE"
lipo -create "$HERE/tero-intel" "$HERE/tero-silicon" -output "$DEST_APP/Contents/MacOS/$EXE"
chmod +x "$DEST_APP/Contents/MacOS/$EXE"
echo "    arquitecturas: $(lipo -archs "$DEST_APP/Contents/MacOS/$EXE")"

echo "==> Copiando $FRAMEWORKS_DIR a Contents/Frameworks"
rm -rf "$DEST_APP/Contents/Frameworks"
ditto "$HERE/$FRAMEWORKS_DIR" "$DEST_APP/Contents/Frameworks"
find "$DEST_APP/Contents/Frameworks" -name '.DS_Store' -delete

# En macOS Tero busca los idiomas en Contents/Resources/Languages (LanguageFolder en procConfig.pas)
echo "==> Copiando Languages a Contents/Resources/Languages"
mkdir -p "$DEST_APP/Contents/Resources"
rm -rf "$DEST_APP/Contents/Resources/Languages"
ditto "$HERE/Languages" "$DEST_APP/Contents/Resources/Languages"
find "$DEST_APP/Contents/Resources/Languages" -name '.DS_Store' -delete

# Diccionarios, OCR y formatos personalizados también desde bin: las copias de la
# plantilla tero.app no están al día (faltaba en_GB)
for d in Dictionaries OCR CustomFormat; do
  echo "==> Copiando $d a Contents/Resources/$d"
  rm -rf "$DEST_APP/Contents/Resources/$d"
  ditto "$HERE/$d" "$DEST_APP/Contents/Resources/$d"
  find "$DEST_APP/Contents/Resources/$d" -name '.DS_Store' -delete
done

if [ "$NIGHTLY" = "1" ]; then
  echo "==> Modo nightly: nombre, bundle id e icono"
  [ -f "$HERE/tero-nightly.icns" ] || die "No encuentro tero-nightly.icns en $HERE"
  PLIST="$DEST_APP/Contents/Info.plist"
  # plutil -replace crea la clave si no existe
  plutil -replace CFBundleName        -string "Tero Nightly"               "$PLIST"
  plutil -replace CFBundleDisplayName -string "Tero Subtitler Nightly"     "$PLIST"
  plutil -replace CFBundleIdentifier  -string "com.uruworks.tero.nightly"  "$PLIST"
  # Se mantiene el nombre tero.icns, así CFBundleIconFile no cambia
  cp "$HERE/tero-nightly.icns" "$DEST_APP/Contents/Resources/tero.icns"
  touch "$DEST_APP"
fi

echo "==> Quitando cuarentena y firmando ad-hoc"
xattr -cr "$DEST_APP"
codesign --force --deep --sign - "$DEST_APP" || die "Falló codesign"

echo
echo "Listo: $DEST_APP"
read -n 1 -s -r -p "Presioná una tecla para cerrar..."
echo
