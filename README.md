# scrapbox-to-obsidian

Scrapbox のエクスポート JSON を Obsidian 用の Markdown ファイル群に変換するツール。
[blu3mo/ScrapboxToObsidian](https://github.com/blu3mo/ScrapboxToObsidian) の Haskell 移植。

## 使い方

```bash
cabal run scrapbox-to-obsidian -- [-o OUTDIR] SCRAPBOX_EXPORTED_FILE.json [PROJECT_NAME]
```

- `./obsidianPages/` にページごとの `.md` が出力される (`-o DIR` / `--output DIR` で変更可)
- `PROJECT_NAME` はアイコン画像の取得元として使われる。省略するとエクスポートに記録されたプロジェクト名を使う
- ファイルの更新日時はページの `updated` に設定される
- ページタイトルはファイル名に使えるよう変換される (下記)
- 変換後に同じファイル名になるページがあると警告を出す (大文字小文字の違いも同じとみなす)
- 書き込めないページ (ファイル名が長すぎるなど) があっても残りは変換し、最後に終了コード 1 で終わる

テスト:

```bash
cabal test
```

### S3 の最新バックアップを変換して Windows の Downloads に置く (WSL)

```bash
BACKUP_PREFIX=s3://my-bucket/backups scripts/fetch-latest.sh PROJECT
```

`$BACKUP_PREFIX/<PROJECT>/` 以下 (`<年>/<日付>.json.gz` の形で置かれたもの) から日付が最新のバックアップを取得・変換し、
`Downloads\<PROJECT>-<日付>\` に出力する。
同じ日付のフォルダがあれば置き換える。
出力先は `DEST_DIR` 環境変数で変更できる。

## ファイル名の変換

Obsidian (と Windows) でファイル名やリンク先に使えない文字を置き換える。

| 元の文字 | 変換後 |
| -- | -- |
| `/` | `-` |
| `\` `:` `*` `?` `"` `<` `>` `\|` | 全角 (`＼` `：` `＊` `？` `＂` `＜` `＞` `｜`) |
| `#` `^` `[` `]` | 全角 (`＃` `＾` `［` `］`) |
| 先頭の `.` | `＿` (隠しファイルになるのを防ぐ) |
| 空のタイトル | `＿` |

リンクはファイル名に合わせ、元のタイトルを表示名として残す。
例: `[x: y]` → `[[x： y|x: y]]`

## 構成

| モジュール | 役割 |
| -- | -- |
| `Scrapbox.Export` | エクスポート JSON の読み込み |
| `Scrapbox.Matcher` | 正規表現代わりの小さなバックトラッキング・マッチャー |
| `Scrapbox.Parser` | Scrapbox 記法のパーサー (`@progfay/scrapbox-parser` 相当) |
| `Scrapbox.Url` | Scrapbox のページ・アイコンの URL 組み立て |
| `Obsidian.FileName` | タイトル → ファイル名の変換と衝突の検出 |
| `Obsidian.Render` | 構文木 → Markdown (`convert.js` 相当) |
| `app/Cli.hs` | コマンドライン引数の解析 |
| `app/Main.hs` | ファイル出力 |

## 元実装との違い

- メタデータ付きエクスポート (`lines` が `{"text": ...}` の配列) にも対応
- インデントされた行の `[* 太字]` を `**太字**` に変換 (元実装はバグで変換されない)
- `[- 打ち消し]` を `~~打ち消し~~` に変換
- `[**** 見出し]` 以上も `#` 見出しにする
- ファイル名に使えない文字を含むタイトルを変換し、リンクも揃える (元実装は `/` のみ置換し、リンクはそのまま)
- 説明文のない URL は `[url](url)` ではなく URL をそのまま出力する (URL 中の `[ ]` でリンクが壊れるため)
- 装飾がインラインコードを包んでいる場合は装飾を優先する (``[~ 答え: `x`]`` → ``~~答え: `x`~~``)
- テーブルの前後に空行を入れ、セル内の `|` をエスケープする
- コードブロックの言語: 対応表に Python・Haskell・Rust・Bash を追加し、表にない拡張子はそのまま使う (`code:x.go` → `go`)
- 先頭のタイトル由来の空行を出力しない
- 引用 `> text` の空白が二重にならない
- 他プロジェクトへのリンク `[/project/title]` やアイコンの URL をエンコードする (空白を含むタイトルでリンクが壊れないように)
- コードブロックの中身に ```` ``` ```` があれば、より長いフェンスで囲む
