#!/bin/sh
set -eu

REPO="${FLOWSHOT_REPO:-itsfaqih/flowshot}"
INSTALL_DIR="${FLOWSHOT_INSTALL_DIR:-$HOME/.local/bin}"
VERSION="${FLOWSHOT_VERSION:-latest}"
RELEASE_BASE_URL="${FLOWSHOT_RELEASE_BASE_URL:-}"

MCP_REQUESTED=0
MCP_TARGETS=""
MCP_EXPLICIT=0
MCP_CONFIGURED=0
FROM_SOURCE=0
BIN_PATH=""
STAGE=""

usage() {
	cat <<'EOF'
Install the flowshot CLI and optionally register its MCP server.

Usage:
  install.sh [options]

Options:
  --dir <path>          Install directory (default: $FLOWSHOT_INSTALL_DIR or ~/.local/bin)
  --version <tag>       Release tag to install, e.g. v0.3.0 (default: latest)
  --mcp [targets]       Register the flowshot MCP server for one or more clients
                        Targets: auto, claude, codex, cursor, claude-desktop,
                        windsurf, all (default: auto)
  --from-source         Build from source with Lean 4 (requires git and elan/lake)
  -h, --help            Show this help message

Environment:
  FLOWSHOT_REPO             GitHub repository (default: itsfaqih/flowshot)
  FLOWSHOT_INSTALL_DIR      Install directory (default: ~/.local/bin)
  FLOWSHOT_VERSION          Release tag (default: latest)
  FLOWSHOT_RELEASE_BASE_URL Override the release asset base URL
EOF
}

die() {
	printf 'error: %s\n' "$1" >&2
	exit 1
}

warn() {
	printf 'warning: %s\n' "$1" >&2
}

cleanup() {
	if [ -n "$STAGE" ] && [ -d "$STAGE" ]; then
		rm -rf -- "$STAGE"
	fi
}

trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

while [ $# -gt 0 ]; do
	case "$1" in
	--dir)
		[ $# -ge 2 ] || die "--dir requires a path"
		INSTALL_DIR=$2
		shift 2
		;;
	--dir=*)
		INSTALL_DIR=${1#*=}
		shift
		;;
	--version)
		[ $# -ge 2 ] || die "--version requires a tag"
		VERSION=$2
		shift 2
		;;
	--version=*)
		VERSION=${1#*=}
		shift
		;;
	--mcp)
		MCP_REQUESTED=1
		if [ $# -ge 2 ] && [ "${2#-}" = "$2" ]; then
			MCP_TARGETS=$2
			shift 2
		else
			MCP_TARGETS=auto
			shift
		fi
		;;
	--mcp=*)
		MCP_REQUESTED=1
		MCP_TARGETS=${1#*=}
		[ -n "$MCP_TARGETS" ] || MCP_TARGETS=auto
		shift
		;;
	--from-source)
		FROM_SOURCE=1
		shift
		;;
	-h | --help)
		usage
		exit 0
		;;
	*)
		printf 'error: unknown option: %s\n' "$1" >&2
		usage >&2
		exit 2
		;;
	esac
done

if [ "$VERSION" != "latest" ]; then
	case "$VERSION" in
	v*) ;;
	*) VERSION="v$VERSION" ;;
	esac
fi

detect_os() {
	case "$(uname -s)" in
	Darwin) printf 'darwin\n' ;;
	Linux) printf 'linux\n' ;;
	*) return 1 ;;
	esac
}

detect_arch() {
	case "$(uname -m)" in
	arm64 | aarch64) printf 'arm64\n' ;;
	x86_64 | amd64) printf 'x86_64\n' ;;
	*) return 1 ;;
	esac
}

install_binary() {
	src=$1
	mkdir -p "$INSTALL_DIR"
	INSTALL_DIR=$(cd "$INSTALL_DIR" && pwd)
	BIN_PATH="${INSTALL_DIR}/flowshot"
	case "$BIN_PATH" in
	*"
"*) die "install path must not contain newlines: $BIN_PATH" ;;
	esac
	tmp_bin="${INSTALL_DIR}/.flowshot.tmp.$$"
	cp "$src" "$tmp_bin"
	chmod 755 "$tmp_bin"
	mv -f "$tmp_bin" "$INSTALL_DIR/flowshot"
	"$BIN_PATH" version >/dev/null
}

install_from_release() {
	os=$(detect_os) || die "unsupported operating system: $(uname -s). Try --from-source instead."
	arch=$(detect_arch) || die "unsupported architecture: $(uname -m). Try --from-source instead."
	asset="flowshot-${os}-${arch}.tar.gz"

	if [ -n "$RELEASE_BASE_URL" ]; then
		base_url=${RELEASE_BASE_URL%/}
	elif [ "$VERSION" = "latest" ]; then
		base_url="https://github.com/${REPO}/releases/latest/download"
	else
		base_url="https://github.com/${REPO}/releases/download/${VERSION}"
	fi

	STAGE=$(mktemp -d)
	curl -fsSL "${base_url}/${asset}" -o "${STAGE}/${asset}"
	curl -fsSL "${base_url}/SHA256SUMS.txt" -o "${STAGE}/SHA256SUMS.txt"

	expected=$(awk -v f="$asset" '$2 == f || $2 == "*" f { print $1; exit }' "${STAGE}/SHA256SUMS.txt" | tr '[:upper:]' '[:lower:]')
	[ -n "$expected" ] || die "missing checksum for ${asset} in SHA256SUMS.txt"

	if command -v sha256sum >/dev/null 2>&1; then
		actual=$(sha256sum "${STAGE}/${asset}" | awk '{ print $1 }' | tr '[:upper:]' '[:lower:]')
	elif command -v shasum >/dev/null 2>&1; then
		actual=$(shasum -a 256 "${STAGE}/${asset}" | awk '{ print $1 }' | tr '[:upper:]' '[:lower:]')
	else
		die "sha256sum or shasum is required to verify the download"
	fi

	if [ "$expected" != "$actual" ]; then
		printf 'error: checksum mismatch for %s\n' "$asset" >&2
		printf '  expected: %s\n' "$expected" >&2
		printf '  actual:   %s\n' "$actual" >&2
		exit 1
	fi

	mkdir -p "${STAGE}/extract"
	tar -xzf "${STAGE}/${asset}" -C "${STAGE}/extract"
	[ -f "${STAGE}/extract/flowshot" ] || die "release archive ${asset} did not contain flowshot"
	install_binary "${STAGE}/extract/flowshot"
}

install_from_source() {
	command -v git >/dev/null 2>&1 || die "git is required for --from-source"
	STAGE=$(mktemp -d)
	repo_url="https://github.com/${REPO}.git"
	if [ "$VERSION" = "latest" ]; then
		git clone --depth 1 "$repo_url" "${STAGE}/src" </dev/null
	else
		git clone --depth 1 --branch "$VERSION" "$repo_url" "${STAGE}/src" </dev/null
	fi

	toolchain=$(cat "${STAGE}/src/lean/lean-toolchain")
	if ! command -v lake >/dev/null 2>&1; then
		curl -fsSL https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh -o "${STAGE}/elan-init.sh"
		sh "${STAGE}/elan-init.sh" -y --default-toolchain "$toolchain" </dev/null
		PATH="${HOME}/.elan/bin:${PATH}"
		export PATH
	fi

	(cd "${STAGE}/src/lean" && lake build </dev/null)
	install_binary "${STAGE}/src/lean/.lake/build/bin/flowshot"
}

claude_desktop_dir() {
	if [ "$(uname -s)" = "Darwin" ]; then
		printf '%s/Library/Application Support/Claude\n' "$HOME"
	else
		printf '%s/Claude\n' "${XDG_CONFIG_HOME:-$HOME/.config}"
	fi
}

merge_json() {
	cfg=$1
	tmp="${cfg}.tmp.$$"
	if command -v python3 >/dev/null 2>&1; then
		if ! FLOWSHOT_MCP_CMD="$BIN_PATH" python3 - "$cfg" "$tmp" <<'PY'
import json
import os
import sys

src, dst = sys.argv[1], sys.argv[2]
data = {}
if os.path.exists(src):
    with open(src, "r", encoding="utf-8") as handle:
        raw = handle.read().strip()
    if raw:
        data = json.loads(raw)
if not isinstance(data, dict):
    raise SystemExit("expected a JSON object at the top level")
servers = data.get("mcpServers")
if not isinstance(servers, dict):
    servers = {}
    data["mcpServers"] = servers
servers["flowshot"] = {"command": os.environ["FLOWSHOT_MCP_CMD"], "args": ["mcp"]}
with open(dst, "w", encoding="utf-8") as handle:
    json.dump(data, handle, indent=2)
    handle.write("\n")
PY
		then
			rm -f -- "$tmp"
			return 1
		fi
	elif command -v node >/dev/null 2>&1; then
		if ! FLOWSHOT_MCP_CMD="$BIN_PATH" node - "$cfg" "$tmp" <<'JS'
const fs = require("node:fs");

const src = process.argv[2];
const dst = process.argv[3];
let data = {};

if (fs.existsSync(src)) {
  const raw = fs.readFileSync(src, "utf8").trim();

  if (raw.length > 0) {
    data = JSON.parse(raw);
  }
}

if (data === null || Array.isArray(data) || typeof data !== "object") {
  throw new Error("expected a JSON object at the top level");
}

const existing = data.mcpServers;

if (existing === null || Array.isArray(existing) || typeof existing !== "object") {
  data.mcpServers = {};
}

data.mcpServers.flowshot = { command: process.env.FLOWSHOT_MCP_CMD, args: ["mcp"] };
fs.writeFileSync(dst, `${JSON.stringify(data, null, 2)}\n`);
JS
		then
			rm -f -- "$tmp"
			return 1
		fi
	else
		return 1
	fi
	if [ -e "$cfg" ] || [ -L "$cfg" ]; then
		cat "$tmp" >"$cfg"
		rm -f -- "$tmp"
	else
		mv -f "$tmp" "$cfg"
	fi
}

register_claude() {
	if command -v claude >/dev/null 2>&1; then
		claude mcp remove flowshot -s user </dev/null >/dev/null 2>&1 || true
		if claude mcp add --transport stdio --scope user flowshot -- "$BIN_PATH" mcp </dev/null >/dev/null 2>&1; then
			printf 'Configured Claude Code MCP server (user scope)\n'
			MCP_CONFIGURED=$((MCP_CONFIGURED + 1))
		else
			warn "claude mcp add failed; register manually:"
			printf '  claude mcp add --transport stdio --scope user flowshot -- "%s" mcp\n' "$BIN_PATH" >&2
		fi
	else
		warn "claude CLI not found; skipping Claude Code MCP registration"
		printf '  Install Claude Code, then run: claude mcp add --transport stdio --scope user flowshot -- "%s" mcp\n' "$BIN_PATH" >&2
	fi
}

register_codex() {
	codex_dir="${HOME}/.codex"
	cfg="${codex_dir}/config.toml"
	mkdir -p "$codex_dir"
	cfg_existed=0
	if [ -e "$cfg" ] || [ -L "$cfg" ]; then
		cfg_existed=1
	else
		: >"$cfg"
	fi
	tmp="${cfg}.tmp.$$"
	FLOWSHOT_MCP_CMD="$BIN_PATH" awk '
    BEGIN {
      in_flow = 0
      found = 0
      last_blank = 1
      cmd = ENVIRON["FLOWSHOT_MCP_CMD"]
      gsub(/\\/, "\\\\", cmd)
      gsub(/"/, "\\\"", cmd)
    }
    {
      if (in_flow) {
        if ($0 ~ /^[[:space:]]*\[/) {
          in_flow = 0
        } else {
          next
        }
      }
      if ($0 ~ /^[[:space:]]*\[[[:space:]]*mcp_servers\.flowshot[[:space:]]*\][[:space:]]*(#.*)?$/) {
        if (!found) {
          print "[mcp_servers.flowshot]"
          print "command = \"" cmd "\""
          print "args = [\"mcp\"]"
          found = 1
        }
        in_flow = 1
        last_blank = 0
        next
      }
      print
      last_blank = ($0 ~ /^[[:space:]]*$/)
    }
    END {
      if (!found) {
        if (!last_blank) {
          print ""
        }
        print "[mcp_servers.flowshot]"
        print "command = \"" cmd "\""
        print "args = [\"mcp\"]"
      }
    }
  ' "$cfg" >"$tmp"
	if [ "$cfg_existed" -eq 1 ]; then
		cat "$tmp" >"$cfg"
		rm -f -- "$tmp"
	else
		mv -f "$tmp" "$cfg"
	fi
	printf 'Configured Codex MCP server: %s\n' "$cfg"
	MCP_CONFIGURED=$((MCP_CONFIGURED + 1))
}

register_json() {
	label=$1
	cfg=$2
	mkdir -p "$(dirname "$cfg")"
	if merge_json "$cfg"; then
		printf 'Configured %s MCP server: %s\n' "$label" "$cfg"
		MCP_CONFIGURED=$((MCP_CONFIGURED + 1))
	else
		warn "could not update ${cfg} (need python3 or node); add the flowshot MCP server manually"
	fi
}

configure_mcp_target() {
	target=$1
	case "$target" in
	claude) register_claude ;;
	codex) register_codex ;;
	cursor) register_json "Cursor" "${HOME}/.cursor/mcp.json" ;;
	claude-desktop) register_json "Claude Desktop" "$(claude_desktop_dir)/claude_desktop_config.json" ;;
	windsurf) register_json "Windsurf" "${HOME}/.codeium/windsurf/mcp_config.json" ;;
	*)
		printf 'error: unknown --mcp target: %s\n' "$target" >&2
		exit 2
		;;
	esac
}

configure_mcp_auto() {
	if command -v claude >/dev/null 2>&1; then
		register_claude
	fi
	if [ -d "${HOME}/.codex" ]; then
		register_codex
	fi
	if [ -d "${HOME}/.cursor" ]; then
		register_json "Cursor" "${HOME}/.cursor/mcp.json"
	fi
	cd_dir=$(claude_desktop_dir)
	if [ -d "$cd_dir" ]; then
		register_json "Claude Desktop" "${cd_dir}/claude_desktop_config.json"
	fi
	if [ -d "${HOME}/.codeium/windsurf" ]; then
		register_json "Windsurf" "${HOME}/.codeium/windsurf/mcp_config.json"
	fi
}

configure_mcp() {
	old_ifs=$IFS
	IFS=','
	for target in $MCP_TARGETS; do
		[ -n "$target" ] || continue
		case "$target" in
		auto)
			configure_mcp_auto
			;;
		all)
			MCP_EXPLICIT=1
			configure_mcp_target claude
			configure_mcp_target codex
			configure_mcp_target cursor
			configure_mcp_target claude-desktop
			configure_mcp_target windsurf
			;;
		*)
			MCP_EXPLICIT=1
			configure_mcp_target "$target"
			;;
		esac
	done
	IFS=$old_ifs
}

find_browser_binary() {
	browser_path=""
	if [ -n "${FLOWSHOT_CHROME_BIN:-}" ] && [ -f "${FLOWSHOT_CHROME_BIN}" ]; then
		browser_path=$FLOWSHOT_CHROME_BIN
		return 0
	fi
	if [ -n "${CHROME_PATH:-}" ] && [ -f "${CHROME_PATH}" ]; then
		browser_path=$CHROME_PATH
		return 0
	fi
	if [ "$(uname -s)" = "Darwin" ]; then
		for app_root in /Applications "${HOME}/Applications"; do
			for app_rel in \
				"Google Chrome.app/Contents/MacOS/Google Chrome" \
				"Google Chrome Canary.app/Contents/MacOS/Google Chrome Canary" \
				"Chromium.app/Contents/MacOS/Chromium" \
				"Brave Browser.app/Contents/MacOS/Brave Browser" \
				"Microsoft Edge.app/Contents/MacOS/Microsoft Edge" \
				"Arc.app/Contents/MacOS/Arc"; do
				if [ -f "${app_root}/${app_rel}" ]; then
					browser_path="${app_root}/${app_rel}"
					return 0
				fi
			done
		done
	fi
	for name in \
		google-chrome \
		google-chrome-stable \
		chromium \
		chromium-browser \
		brave-browser \
		microsoft-edge \
		microsoft-edge-stable; do
		if command -v "$name" >/dev/null 2>&1; then
			browser_path=$(command -v "$name")
			return 0
		fi
	done
	return 1
}

report_system_deps() {
	os_name=$(uname -s)
	printf '\nDependency readiness:\n'
	printf '  Core CLI, MCP server, and static Codeflow analysis: ready (zero external dependencies)\n'
	if find_browser_binary; then
		printf '  [OK] chromium-browser (%s)\n' "$browser_path"
	else
		printf '  [MISSING] chromium-browser — required for Web & Electron exploration and recording\n'
		if [ "$os_name" = "Darwin" ]; then
			printf '      install: brew install --cask chromium (or brew install --cask google-chrome)\n'
		else
			printf '      install: sudo apt-get update && sudo apt-get install -y chromium\n'
		fi
		printf '      or set FLOWSHOT_CHROME_BIN=/path/to/chrome, or attach with --cdp <ws-url>\n'
	fi
	if ffmpeg_path=$(command -v ffmpeg 2>/dev/null) && [ -n "$ffmpeg_path" ]; then
		printf '  [OK] ffmpeg (%s)\n' "$ffmpeg_path"
	else
		printf '  [OPTIONAL] ffmpeg — only needed for MP4 clips and slow-mo; filmstrips still work via built-in CDP canvas\n'
		if [ "$os_name" = "Darwin" ]; then
			printf '      install: brew install ffmpeg\n'
		else
			printf '      install: sudo apt-get update && sudo apt-get install -y ffmpeg\n'
		fi
	fi
}

if [ "$FROM_SOURCE" -eq 1 ]; then
	install_from_source
else
	install_from_release
fi

if [ "$MCP_REQUESTED" -eq 1 ]; then
	configure_mcp
	if [ "$MCP_EXPLICIT" -eq 1 ] && [ "$MCP_CONFIGURED" -eq 0 ]; then
		die "no MCP clients were configured"
	fi
fi

printf '\nflowshot installed: %s\n' "$BIN_PATH"
"$BIN_PATH" version

case ":${PATH}:" in
*":${INSTALL_DIR}:"*) ;;
*)
	printf '\n%s is not on your PATH. Add it with:\n' "$INSTALL_DIR"
	printf "  export PATH=\"%s:\$PATH\"\n" "$INSTALL_DIR"
	;;
esac

if doctor_out=$("$BIN_PATH" doctor 2>/dev/null); then
	printf '\n%s\n' "$doctor_out"
else
	report_system_deps
fi

if [ "$MCP_REQUESTED" -eq 0 ]; then
	printf '\nRegister the flowshot MCP server automatically:\n'
	printf '  curl -fsSL https://raw.githubusercontent.com/%s/main/install.sh | sh -s -- --mcp\n' "$REPO"
	printf '\nOr add this stdio MCP server to your client:\n'
	printf '  command: %s\n' "$BIN_PATH"
	printf '  args: ["mcp"]\n'
fi
