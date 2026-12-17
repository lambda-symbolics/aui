# Stage a Unix release

Build AUI against the exact Autolith release checkout. Prepare the dependencies
of that checkout before staging. Keep the AUI source pin in the Autolith release
configuration, and pass Autolith as a build input:

```sh
AUI_AUTOLITH_ROOT=/build/autolith \
AUI_LIGHTFAST_ROOT=/build/lightfast \
AUI_LIGHTFAST_REF=683a2db3c34599cadd3e54b2f713cfb47dc08ddd \
script/stage /build/release
```

Use a clean Lightfast checkout at the full commit in `AUI_LIGHTFAST_REF`.
`AUTOLITH_SBCL` selects the build runtime. `AUTOLITH_PROJECT_SETUP` can select
a separate dependency setup for the AUI build. Do not load AUI dependencies in
the server image or add them to the server dependency setup.

`script/stage` builds the bridge and saved executable, then copies these files:

| Path relative to the release | Contents |
|---|---|
| `bin/aui` | Unix launcher |
| `libexec/aui/aui` | Saved SBCL executable |
| `lib/aui/liblightfast.so` or `.dylib` | Native bridge |
| `share/aui/assets/` | Fonts, font license, mascot and icon |
| `share/aui/LICENSE.lisp` | AUI license |
| `share/aui/BUILD` | Format version, source commits, SBCL version and native target |
| `share/aui/manifest` | Sorted paths of files staged by AUI |

The Autolith packager supplies `bin/autolith`, `libexec/autolith/`, the native
Colorlisp library and the platform-native library closure. Put the Colorlisp
library in `lib/aui/` or the existing shared `lib/` directory. Put GUI-only
libraries in `lib/aui/`. Set relative ELF loader paths or Mach-O install names
for those libraries, and include their licenses. The AUI manifest covers the
files copied by `script/stage`. Record additional native files in the release
manifest.

The launcher follows symlinks and sets `AUI_RELEASE_ROOT` to the physical release
directory. It sets `LIGHTFAST_LIBRARY` to the staged bridge and starts the saved
executable. AUI reads fonts and images from `share/aui/assets/` and starts the
sibling `bin/autolith`. It loads Colorlisp from the release unless
`COLORLISP_NATIVE_LIBRARY` is set. Move the whole release together.
The saved image includes the query text for every registered Colorlisp language.
Native libraries are loaded afresh at startup.

Qualify each OS, architecture and libc with its own native build. Check `--help`
and `--version` without a display first. Then run the staged demonstration,
font and mascot loading, native highlighting and a framed live client from a
moved prefix with the build checkouts unavailable. Run with private XDG roots.
Keep screenshots outside the release. AUI staging currently targets Linux and
macOS.

Prepare the resource probe while the build checkouts are available:

```sh
export AUI_STAGE_PROBE=/build/aui-stage-probe
script/lisp --eval '(asdf:load-system :aui)' --load script/check-stage.lisp
```

After the packager has added the native closure and Autolith, run
`script/check-stage RELEASE SCREENSHOT-DIRECTORY` under a display. Keep
`AUI_STAGE_PROBE` set. The check uses private application directories. Move the
release and hide the build checkouts before you run it. On Linux, you can use
Xvfb for the display and a mount namespace to hide the checkouts. The probe
checks cold native highlighting for C, Rust and JSON, plus fonts, the mascot
and the sibling launcher path. Inspect the screenshots and native library
loading as part of qualification.
