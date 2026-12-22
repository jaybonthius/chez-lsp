# chez-lsp

A language server and linter for Chez Scheme: `czlsp` and `czlint`.

```sh
git submodule update --init lib/ChezScheme
git -C lib/ChezScheme submodule update --init nanopass
make SCHEME=/path/to/chez-10.4.1/scheme deps build test
make SCHEME=/path/to/chez-10.4.1/scheme install PREFIX=~/.local
czlint --help
```

It needs [chez-analysis](https://github.com/jaybonthius/chez-analysis) and [chez-fmt](https://github.com/jaybonthius/chez-fmt) beside it, or at `ANALYSIS_DIR` and `FMT_DIR`; the tests also need [chez-lang](https://github.com/jaybonthius/chez-lang), at `LANG_DIR`. Point an editor's language client at `czlsp`.
