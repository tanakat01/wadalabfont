# 和田研フォントキット

| ディレクトリ | 内容 |
| --- | --- |
| `lisp/` | UtiLisp による部品合成、書体別の肉付け、PostScript 出力、スケルトン編集のコードと例 |
| `primdata/` | 漢字の部品、かな、記号などのスケルトンデータ |
| `jointdata/` | 漢字の組み合わせデータ |
| `psfiles/` | 開発時の PostScript ファイル |
| `java/`、`jis2prim/` | Java と C++ による開発途中の試作ソース |

[データ構造](https://tanakat01.github.io/wadalabfont/data.html)に、スケルトンと部品の組み合わせの表現をまとめています。

Lisp ソースとデータには EUC-JP のファイルがあります。UtiLisp に読み込ませる際は元のバイト列を保ってください。

## 1文字分のアウトラインを生成する

[UtiLisp/C のネイティブ版](https://github.com/tanakat01/utilispc)をビルドし、`kit/lisp/` をカレントディレクトリにして次を実行します。`utilisp` にはビルドした実行ファイルのパスを指定してください。

```sh
printf '%s\n' '(exfile "load.l")' "(print (skelton2type1 '亜 'mincho-patch))" |
    iconv -f UTF-8 -t EUC-JP > /tmp/wadalab-sample.l
utilisp -n /tmp/wadalab-sample.l
```

明朝体の「亜」が Type 1 CharString の16進列として出力されます。

旧 Wiki で案内していた一括生成用の `build/` は今回の資料には含まれていません。当時のスケルトンエディタには ULX/X11 が必要です。`jis2prim/` の実験で使われた外部の入力フォント `jiskan24.bdf` は別途用意してください。

配布済みアウトラインから Type 1 PFA を作る手順は、同梱の [tools/README.md](../tools/README.md) にあります。
