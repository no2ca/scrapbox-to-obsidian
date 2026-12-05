#!/usr/bin/env bash
# S3 にある最新の Scrapbox バックアップを取得して Obsidian 用 Markdown に変換し、
# Windows 側の Downloads フォルダに置く (WSL 用)。
#
# 使い方: BACKUP_PREFIX=s3://BUCKET/PATH scripts/fetch-latest.sh PROJECT
#   PROJECT        Scrapbox のプロジェクト名
#
# 環境変数:
#   BACKUP_PREFIX  バックアップの置き場所 (必須。例: s3://my-bucket/backups)
#   DEST_DIR       出力先の親ディレクトリ (既定: Windows の Downloads)
#
# 出力先: $DEST_DIR/<PROJECT>-<日付>/  (同じ日付のフォルダがあれば置き換える)
set -euo pipefail

repo_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

die() {
  echo "error: $*" >&2
  exit 1
}

[[ $# -eq 1 ]] || die "使い方: BACKUP_PREFIX=s3://BUCKET/PATH $0 PROJECT"
PROJECT="$1"
[[ -n "${BACKUP_PREFIX:-}" ]] || die "BACKUP_PREFIX を指定してください (例: s3://my-bucket/backups)"
BACKUP_PREFIX="${BACKUP_PREFIX%/}"

for cmd in aws cabal gunzip; do
  command -v "$cmd" >/dev/null || die "$cmd が見つかりません"
done

# 出力先 (Windows の Downloads。OneDrive などに移動されていてもシェルの既定フォルダを使う)
if [[ -n "${DEST_DIR:-}" ]]; then
  dest_root="$DEST_DIR"
else
  command -v powershell.exe >/dev/null || die "powershell.exe が見つかりません (DEST_DIR を指定してください)"
  win_downloads="$(powershell.exe -NoProfile -Command \
    '(New-Object -ComObject Shell.Application).NameSpace("shell:Downloads").Self.Path' | tr -d '\r')"
  [[ -n "$win_downloads" ]] || die "Windows の Downloads フォルダを取得できませんでした"
  dest_root="$(wslpath "$win_downloads")"
fi
[[ -d "$dest_root" ]] || die "出力先がありません: $dest_root"

# 最新のバックアップを探す (キーは <PROJECT>/<年>/<日付>.json.gz)
echo "==> 最新のバックアップを検索: $BACKUP_PREFIX/$PROJECT/"
latest_key="$(aws s3 ls --recursive "$BACKUP_PREFIX/$PROJECT/" \
  | awk '{print $NF}' | grep '\.json\.gz$' | sort | tail -n 1 || true)"
[[ -n "$latest_key" ]] || die "バックアップが見つかりません: $BACKUP_PREFIX/$PROJECT/"
bucket="${BACKUP_PREFIX#s3://}"
bucket="${bucket%%/*}"
date="$(basename "$latest_key" .json.gz)"
echo "    s3://$bucket/$latest_key"

tmp="$(mktemp -d)"
out="$dest_root/$PROJECT-$date"
partial="$out.partial"
trap 'rm -rf "$tmp" "$partial"' EXIT

echo "==> ダウンロード"
aws s3 cp --only-show-errors "s3://$bucket/$latest_key" "$tmp/backup.json.gz"
gunzip "$tmp/backup.json.gz"

echo "==> ビルド"
(cd "$repo_dir" && cabal build -v0 exe:scrapbox-to-obsidian)
bin="$(cd "$repo_dir" && cabal list-bin scrapbox-to-obsidian)"

# 途中で失敗しても中途半端なフォルダが残らないよう、別名で作ってから置き換える
echo "==> 変換"
rm -rf "$partial"
"$bin" -o "$partial" "$tmp/backup.json" "$PROJECT"
rm -rf "$out"
mv "$partial" "$out"

echo "==> 完了: $out"
if command -v wslpath >/dev/null; then
  echo "    ($(wslpath -w "$out"))"
fi
