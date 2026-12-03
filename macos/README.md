# Matterhorn (custom build) for macOS

Built by GitHub Actions (`.github/workflows/build-macos.yml`) for macOS 13 Ventura
or later, Intel (`x86_64`) and Apple Silicon (`arm64`).

## Install

```sh
tar xzf matterhorn-macos-<arch>.tar.gz
cd matterhorn-macos-<arch>
xattr -d com.apple.quarantine matterhorn 2>/dev/null || true   # unsigned binary
mkdir -p ~/.local/bin ~/.config/matterhorn
cp matterhorn ~/.local/bin/
cp theme.ini char_widths.txt ~/.config/matterhorn/
```

`~/.config/matterhorn/config.ini`:

```ini
[mattermost]
host = <your Mattermost host>
user = <your login>
urlOpenCommand = open
enableMouseMode = True
threadOrientation = right
theme = builtin:light
themeCustomizationFile = theme.ini
```

Run `COLORTERM=truecolor matterhorn` in iTerm2 or Ghostty (both support 24-bit colour).
`Alt+V` (Option must send Esc+ in the terminal settings) or `/paste` attaches the
clipboard image or the file copied in Finder.
