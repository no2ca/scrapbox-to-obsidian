# scrapbox-to-obsidian

Scrapbox のエクスポート JSON を Obsidian 用の Markdown ファイル群に変換するツール。
[blu3mo/ScrapboxToObsidian](https://github.com/blu3mo/ScrapboxToObsidian) の Haskell 移植。

## 使い方

```bash
cabal run scrapbox-to-obsidian -- SCRAPBOX_EXPORTED_FILE.json PROJECT_NAME
```

- `./obsidianPages/` にページごとの `.md` が出力される (`-o DIR` で変更可)
- `PROJECT_NAME` はアイコン画像の取得元として使われる
- ファイルの更新日時はページの `updated` に設定される
- ページタイトル中の `/` は `-` に置換される

## 構成

| モジュール | 役割 |
| -- | -- |
| `Scrapbox.Matcher` | 正規表現代わりの小さなバックトラッキング・マッチャー |
| `Scrapbox.Parser` | Scrapbox 記法のパーサー (`@progfay/scrapbox-parser` 相当) |
| `Obsidian.Render` | 構文木 → Markdown (`convert.js` 相当) |
| `app/Main.hs` | CLI・JSON 読み込み・ファイル出力 |

## 元実装との違い

- メタデータ付きエクスポート (`lines` が `{"text": ...}` の配列) にも対応
- インデントされた行の `[* 太字]` を `**太字**` に変換 (元実装はバグで変換されない)
- `[- 打ち消し]` を `~~打ち消し~~` に変換
- `[**** 見出し]` 以上も `#` 見出しにする
- 相対リンク `[a/b]` を `[[a-b]]` にしてファイル名と揃える
- テーブルの前後に空行を入れ、セル内の `|` をエスケープする
- コードブロックの言語が対応表にない場合は拡張子をそのまま使う (`code:main.rs` → `rust`, `code:x.go` → `go`)
- 先頭のタイトル由来の空行を出力しない
- 引用 `> text` の空白が二重にならない
