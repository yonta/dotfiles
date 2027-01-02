# dotfiles

個人の設定ファイルと、Ubuntu（主に WSL）の環境を最初に作るスクリプト。

## 新しい環境の作り方

1. clone: `~/git/dotfiles` に置く

   ```bash
   mkdir --parents ~/git
   ```

   ```bash
   git clone https://github.com/yonta/dotfiles.git ~/git/dotfiles
   ```

2. 環境構築: パッケージの導入から dotfiles のリンクまでを行う

   ```bash
   ~/git/dotfiles/init-env.sh
   ```

   途中で次の入力を求められる。

   - sudo のパスワード
   - SSH 鍵の登録。表示された公開鍵を GitHub と BitBucket に登録してから Enter を押す
   - `gh auth login`

導入済みのものは飛ばすので、途中で止まったら同じコマンドで再開できる。

## 設定ファイルのリンクだけを張り直す

```bash
~/git/dotfiles/sym_link.sh force
```

- `copy`: 既存のファイルを `.orig` に退避してからリンクする
- `force`: 既存のファイルを削除してからリンクする
