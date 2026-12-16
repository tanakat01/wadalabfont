# フォント変換ツール

`wftopfa.c` は配布アーカイブ内の区別 PostScript を Type 1 PFA に変換します。リポジトリのルートでの実行例です。

```sh
cc -O2 tools/wftopfa.c -o /tmp/wftopfa
tar -xzf fonts/wadalab-mincho-0-12.8.tar.gz
/tmp/wftopfa -StdEnc -FontBase Wadalab-mincho-0-12 \
    wadalab-mincho-0-12/min-30.ps > min-30.pfa
```

| ファイル | 用途 |
| --- | --- |
| `wftopfa.c` | Type 1 PFA への変換 |
| `wftomf.c` | Metafont への変換 |
| `wftodm.c` | NTT 日本語 TeX 用の PK 変換で使用する PFA の作成 |
| `bdfmerge.c` | BDF の併合 |
| `wftovf.c` | 書体倶楽部形式への変換 |

当時の Ghostscript 利用手順は [日本語](USAGE.ghostscript.ja.txt)と[英語](USAGE.ghostscript.eng)で収録しています。旧バージョンの Ghostscript を前提とする資料です。
