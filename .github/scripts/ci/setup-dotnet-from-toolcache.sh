#!/usr/bin/env bash
# self-hosted: actions/setup-dotnet を使わず toolcache の SDK を PATH に載せる。
#
# 背景:
#   setup-dotnet@v5 は setup-node と違い RUNNER_TOOL_CACHE を見ない。
#   毎回 install-dotnet.sh で /usr/share/dotnet に SDK(~230MB) を DL し、
#   冷えたコンテナや並列 job で Setup .NET が ~55s になる。
#   本スクリプトが埋めた
#     $RUNNER_TOOL_CACHE/dotnet/<ver>/x64/{dotnet,.complete}
#   を直接使うと Setup は 1 秒未満。
#
# 環境変数:
#   RUNNER_TOOL_CACHE  既定 /opt/hostedtoolcache
#   DOTNET_CHANNEL     既定 11.0。DOTNET_VERSION を空にしたときだけ使う（11.0.* を新しい順で採用）
#   DOTNET_VERSION     既定 11.0.101。その版だけを使う
#
# toolcache にその版が無ければ、ここで 1 回だけ入れる。
# channel を見るだけだと、古いパッチ版が 1 つ入っていればそれを使い続け、セキュリティ修正の版に上がらない。
set -euo pipefail

TC="${RUNNER_TOOL_CACHE:-/opt/hostedtoolcache}"
CHANNEL="${DOTNET_CHANNEL:-11.0}"
PIN="${DOTNET_VERSION-11.0.101}"

resolve_root() {
  local root=""
  if [[ -n "$PIN" ]]; then
    if [[ -x "$TC/dotnet/$PIN/x64/dotnet" && -f "$TC/dotnet/$PIN/x64.complete" ]]; then
      echo "$TC/dotnet/$PIN/x64"
      return 0
    fi
    return 1
  fi
  # ${CHANNEL}.* の最新 complete を採用
  local complete
  complete="$(
    find "$TC/dotnet" -path "*/${CHANNEL}.*/x64.complete" -type f 2>/dev/null \
      | sort -V \
      | tail -1 \
      || true
  )"
  if [[ -n "$complete" ]]; then
    root="${complete%.complete}"
    if [[ -x "$root/dotnet" ]]; then
      echo "$root"
      return 0
    fi
  fi
  return 1
}

# toolcache が root-only (700) のまま残っている場合があるので読めるようにする
fix_perms() {
  local d="$TC/dotnet"
  [[ -d "$d" ]] || return 0
  # ディレクトリ実行ビット + ファイル読み取り（共有 volume・複数 runner 向け）
  chmod -R a+rX "$d" 2>/dev/null || true
}

# runner を 2 台並べているので、同時に入れに来ることがある。
# 呼ぶ側で flock を取ってから呼ぶ（mv の後・.complete の前に、もう片方が rm -rf "$dest" できてしまう）。
install_channel() {
  local tmp install_sh version dest
  tmp="$(mktemp -d)"
  install_sh="$(mktemp)"
  curl -fsSL https://dot.net/v1/dotnet-install.sh -o "$install_sh"
  if [[ -n "$PIN" ]]; then
    echo "toolcache に ${PIN} が無いので入れる"
    bash "$install_sh" --version "$PIN" --install-dir "$tmp" >&2
  else
    echo "toolcache に ${CHANNEL}.* が無いので入れる"
    bash "$install_sh" --channel "$CHANNEL" --install-dir "$tmp" >&2
  fi
  version="$(DOTNET_SYSTEM_GLOBALIZATION_INVARIANT=1 "$tmp/dotnet" --version)"
  dest="$TC/dotnet/$version/x64"
  mkdir -p "$(dirname "$dest")"
  if [[ -f "${dest}.complete" ]]; then
    rm -rf "$tmp"
  else
    rm -rf "$dest"
    mv "$tmp" "$dest"
    : >"${dest}.complete"
  fi
  rm -f "$install_sh"
}

fix_perms

ROOT=""
if ! ROOT="$(resolve_root)"; then
  mkdir -p "$TC/dotnet"
  (
    flock 9
    # 待っている間に、もう片方が入れ終えていることがある
    resolve_root >/dev/null || install_channel
  ) 9>"$TC/dotnet/.install.lock" || true
  fix_perms
fi
if ! ROOT="$(resolve_root)"; then
  echo "::error::.NET SDK not found in toolcache ($TC/dotnet/${PIN:-${CHANNEL}.*})."
  echo "Expected: $TC/dotnet/<version>/x64/dotnet + x64.complete"
  find "$TC/dotnet" -maxdepth 3 2>/dev/null || true
  exit 1
fi

echo "Using .NET from toolcache: $ROOT"
echo "$ROOT" >>"$GITHUB_PATH"
{
  echo "DOTNET_ROOT=$ROOT"
  echo "DOTNET_NOLOGO=1"
  echo "DOTNET_CLI_TELEMETRY_OPTOUT=1"
  echo "DOTNET_SKIP_FIRST_TIME_EXPERIENCE=1"
} >>"$GITHUB_ENV"

export PATH="$ROOT:$PATH"
export DOTNET_ROOT="$ROOT"
export DOTNET_NOLOGO=1
# 検証: runner image に ICU がある想定。無い最小 image では invariant で version だけ確認。
if ! "$ROOT/dotnet" --version; then
  echo "warn: dotnet --version failed (ICU missing?); retry with invariant"
  DOTNET_SYSTEM_GLOBALIZATION_INVARIANT=1 "$ROOT/dotnet" --version
fi
"$ROOT/dotnet" --list-sdks || true
