# 和田研フォントキット・和田研フォント

東京大学和田研究室漢字分科会が1990年から1992年にかけて開発した、漢字の部品を組み合わせ、書体ごとに肉付けして字形を生成するフォントキットと、そこから作られたフォントの配布資料です。

**[配布サイトでダウンロード](https://tanakat01.github.io/wadalabfont/)** · **[配布条件と出典](LICENSE.md)**

| ディレクトリ | 内容 |
| --- | --- |
| [`kit/`](kit/) | UtiLisp のソース、部品のスケルトンと組み合わせデータ、開発資料 |
| [`fonts/`](fonts/) | 旧配布版の区別 PostScript アーカイブ7点、BDF ビットマップフォント2点、日英の説明 |
| [`tools/`](tools/) | Type 1 PFA、Metafont、BDF などへの変換ツールと当時の利用資料 |
| [`docs/`](docs/) | GitHub Pages 用の静的 HTML と CSS |

フォントの形式とファイルの対応は[配布サイト](https://tanakat01.github.io/wadalabfont/#fonts)にあります。キットで字形データを扱うには、[キットの README](kit/README.md)と[データ構造](docs/data.html)を参照してください。

## 配布ページをローカルで確認する

`main` への push で [GitHub Actions](.github/workflows/pages.yml) が配布ページを更新します。コミット済みの内容から同じ配布ページを組み立てるには、リポジトリのルートで次を実行します。

```sh
preview=$(mktemp -d)
sh scripts/build-pages.sh "$preview/site"
python3 -m http.server 8000 --bind 127.0.0.1 --directory "$preview/site"
```

[ローカルの配布ページ](http://127.0.0.1:8000/)を開いてください。
