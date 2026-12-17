# MSIX package (Microsoft Store)

`release.yml` (job `msix`) builds it from the win64 zip, and the winarm64 one when it
passed its test:

- `AppxManifest.xml`: the manifest, with `__IDENTITY_NAME__`, `__PUBLISHER__`,
  `__PUBLISHER_DISPLAY_NAME__`, `__VERSION__` and `__ARCH__` replaced by the workflow.
- `Assets/`: tiles and logos (made from `src/tero.icns`) and the file type icons (from
  `images/icons`).

Artifact `msix`: one `.msix` per architecture, a `.msixbundle` with both and the
`.msixupload` for Partner Center. They aren't signed: the Store signs them.

## Once, in Partner Center

1. Reserve the name "Tero Subtitler".
2. Product management > Product identity: copy `Package/Identity/Name`,
   `Package/Identity/Publisher` and `Package/Properties/PublisherDisplayName` to the
   repository variables (Settings > Secrets and variables > Actions > Variables)
   `MSSTORE_IDENTITY_NAME`, `MSSTORE_PUBLISHER` and `MSSTORE_PUBLISHER_DISPLAY_NAME`.
   Without them the package is built with a test identity that the Store rejects.
3. Run Release and upload the `.msixupload` of the `msix` artifact in the first
   submission, by hand, with the listing, screenshots, age rating and privacy policy.
4. `runFullTrust` (restricted capability), the reason asked in the submission, e.g.:
   "Tero Subtitler is a classic Win32 desktop application (Lazarus/Free Pascal) packaged
   with MSIX. It needs full trust to run its own executable, load libmpv for video
   playback and run the external tools the user chooses (FFmpeg, yt-dlp, Whisper,
   Tesseract) on the user's own files."

## Next versions (msstore CLI)

Job `msstore`, off until the variable `MSSTORE_SUBMIT` is `true`. It needs:

- Variable `MSSTORE_PRODUCT_ID`: the Store ID (Product identity, e.g. `9NXXXXXXXXXX`).
- A Microsoft Entra (Azure AD) app added in Partner Center > Account settings > User
  management > Microsoft Entra applications (Manager role), and the secrets
  `MSSTORE_TENANT_ID`, `MSSTORE_SELLER_ID`, `MSSTORE_CLIENT_ID` and
  `MSSTORE_CLIENT_SECRET`.

With "draft" checked in Release the submission is left uncommitted in Partner Center.

## Version

The Store needs the last number in 0, so the version of `tero.lpi` `a.b.c.d` becomes
`a.b.(c*100+d).0` (1.0.2.4 is 1.0.204.0). The build number must be under 100.

## User files when packaged

The program folder (`C:\Program Files\WindowsApps\...`) is read-only. When Tero runs
from the package (`IsPackagedApp` in `procConfig.pas`; `TERO_PACKAGED=1` does the same
to test it without the package) everything it wrote next to `tero.exe` goes to
`%LOCALAPPDATA%\tero\`: settings, recent files, current work, styles, actors, names,
shortcut presets, backups, projects, translation memories, terminology, waveforms, shot
changes, screenshots, FFmpeg, yt-dlp and Deno, Whisper (engines and models),
PySceneDetect, Tesseract and tessdata. A Tero installed with the installer does the
same (`UserFilesOutsideApp`): its folder in Program Files is only writable by admins.
Only the portable zip keeps them next to `tero.exe`.

The first start copies the user files of a Tero installed with the installer (or a copy
in Program Files with its `tero.cfg`); see `MigrateToUserFolders`. The tools and
the Whisper models aren't copied (they can be GBs).

Also when packaged: Settings has no "File types" page (the manifest has them) and
"Check for updates" is hidden (the Store updates it).
