#!/bin/bash
# Code signing and notarization of the macOS bundles and installer.
#
#   sign.sh app <Tero Subtitler.app>   sign the bundle, nested code first (inside-out)
#   sign.sh notarize-app <app>         notarize the bundle (as a zip) and staple the ticket to it
#   sign.sh notarize <file.pkg>        notarize an installer and staple the ticket to it
#
# Without MACOS_SIGN_ID in the environment the bundle is signed ad-hoc, as before, and
# notarization is skipped. The release workflows set these from the repository secrets:
#   MACOS_SIGN_ID      "Developer ID Application: <name> (<team id>)"
#   MACOS_KEYCHAIN     keychain with the certificates
#   NOTARY_KEY         path of the App Store Connect API key (.p8)
#   NOTARY_KEY_ID      its key id
#   NOTARY_ISSUER      its issuer id
set -euo pipefail

HERE="$(cd "$(dirname "$0")" && pwd)"
ENTITLEMENTS="$HERE/tero.entitlements"

signing() { [[ -n "${MACOS_SIGN_ID:-}" ]]; }
notarizing() { signing && [[ -n "${NOTARY_KEY:-}" && -n "${NOTARY_KEY_ID:-}" && -n "${NOTARY_ISSUER:-}" ]]; }

sign_app() {
  local app="$1" exe f
  [[ -d "$app/Contents" ]] || { echo "not a bundle: $app" >&2; exit 1; }
  if ! signing; then
    codesign --force --deep --sign - "$app"
    return
  fi
  local opts=(--force --timestamp --options runtime --sign "$MACOS_SIGN_ID")
  [[ -n "${MACOS_KEYCHAIN:-}" ]] && opts+=(--keychain "$MACOS_KEYCHAIN")
  exe="$(/usr/libexec/PlistBuddy -c 'Print :CFBundleExecutable' "$app/Contents/Info.plist")"
  # a ticket stapled before belongs to the previous signature
  rm -f "$app/Contents/CodeResources"
  # every Mach-O file but the main executable (dylibs in Frameworks), deepest first
  while IFS= read -r -d '' f; do
    [[ "$f" == "$app/Contents/MacOS/$exe" ]] && continue
    if file -b "$f" | grep -q 'Mach-O'; then
      codesign "${opts[@]}" "$f"
    fi
  done < <(find "$app/Contents" -type f -print0 | sort -rz)
  # the bundle last: it signs the main executable with the hardened runtime entitlements
  codesign "${opts[@]}" --entitlements "$ENTITLEMENTS" "$app"
  codesign --verify --strict --deep --verbose=2 "$app"
  codesign --display --entitlements - "$app" 2>/dev/null || true
}

submit() {  # $1 = .zip, .pkg or .dmg
  local out id status
  out="$(mktemp)"
  echo "notarizing $(basename "$1")..."
  xcrun notarytool submit "$1" --key "$NOTARY_KEY" --key-id "$NOTARY_KEY_ID" --issuer "$NOTARY_ISSUER" \
    --wait --timeout 1h --output-format json > "$out" || true
  cat "$out"; echo
  id="$(plutil -extract id raw -o - "$out" 2>/dev/null || true)"
  status="$(plutil -extract status raw -o - "$out" 2>/dev/null || true)"
  if [[ "$status" != "Accepted" ]]; then
    # the log says which file and why (unsigned dylib, no hardened runtime, no timestamp...)
    [[ -n "$id" ]] && xcrun notarytool log "$id" --key "$NOTARY_KEY" --key-id "$NOTARY_KEY_ID" --issuer "$NOTARY_ISSUER" || true
    echo "notarization failed: ${status:-no answer}" >&2
    exit 1
  fi
}

staple() {
  xcrun stapler staple "$1"
  xcrun stapler validate "$1"
}

case "${1:-}" in
  app)
    sign_app "$2" ;;
  notarize-app)
    notarizing || { echo "notarization skipped (no Developer ID or notary key)"; exit 0; }
    zip="$(mktemp -d)/$(basename "$2" .app).zip"
    ditto -c -k --keepParent "$2" "$zip"
    submit "$zip"
    rm -f "$zip"
    staple "$2"
    spctl --assess --type execute --verbose=2 "$2" ;;
  notarize)
    notarizing || { echo "notarization skipped (no Developer ID or notary key)"; exit 0; }
    submit "$2"
    staple "$2" ;;
  *)
    echo "usage: $0 app|notarize-app|notarize <path>" >&2
    exit 2 ;;
esac
