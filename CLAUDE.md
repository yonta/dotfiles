# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## このレポジトリ

個人の dotfiles と、Ubuntu（主に WSL）の環境を最初に作るスクリプトを管理する。
`init-env.sh` と `sym_link.sh` はスクリプト自身の場所を基準に動くので、clone する場所には依存しない。

## コマンド

ビルドとテストはない。シェルスクリプトを変えたら次で確かめる。

```bash
bash -n init-env.sh
shellcheck init-env.sh sym_link.sh .bashrc .bash_profile .bash_env .bash_aliases
```

`init-env.sh` は apt や sudo を使って実環境を変えるので、確認のために実行しない。

リンクの張り直し:

```bash
./sym_link.sh force
```

`copy` は既存のファイルを `.orig` に退避し、`force` は削除してから張る。

## 構成

### dotfiles と sym_link.sh

レポジトリ内のパスは `$HOME` からの相対パスと同じにしてある。
`sym_link.sh` は `files` に列挙したものだけを `$HOME` にリンクする。

- `.config/emacs` のようにディレクトリ単位でリンクしているものは、中にファイルを足してもリンクの張り直しは要らない
- `.config` 直下に新しい設定を足すときは、`files` への追加が必要

`.config/emacs` などは丸ごとリンクされるので、ツールが生成したファイルがレポジトリ内に現れる。
追跡しないものは `.gitignore` に個別に書く。

### init-env.sh

上から順に実行する 1 本のスクリプトで、節は導入方法ごとに並ぶ（apt、サードパーティの apt、mise、独自スクリプト、ソースからのビルド）。

- 各ブロックは「未導入なら実行する」の分岐で囲み、何度実行しても同じ結果になるようにしてある。ブロックを足すときも同じ形にする
- 表示は冒頭の `header`、`message`、`warning` を使う。`message` は実際に処理をするときだけ出す
- dotfiles のリンクは途中の「dotfiles」ブロックで `sym_link.sh copy` を呼んで張る。それより後のブロックは dotfiles が入っている前提で書ける

ツールを新しく入れるときは、`init-env.sh` への導入の追加と、dotfiles 側の設定の追加がセットになることが多い。

mise で入れるツールは `init-env.sh` に書かず、`.config/mise/config.toml` に書く。`init-env.sh` は `mise install` で未導入のものを入れる。
このファイルは公開されるので、API キーなどマシン固有の値は追跡しない `~/.config/mise/config.local.toml` に書く。

### bash

`.bash_env` に環境変数と PATH を置き、`.bash_profile` と `.bashrc` の両方から読む。
対話シェル向けの設定は `.bashrc`、エイリアスは `.bash_aliases` に置く。

### git

`.config/git/config` の `core.hooksPath` で、すべてのレポジトリに `.config/git/hooks/pre-commit` を適用している。
このフックは stage した差分を betterleaks で検査する。

### Emacs

`init.el` が `lisp/init_*.el` を読み込む。
パッケージの設定は `lisp/init_package.el` に leaf でまとめてある。

## コミットメッセージ

`Add: `、`Fix: `、`Remove: `、`Refactor: ` のいずれかで始め、日本語で書く。
