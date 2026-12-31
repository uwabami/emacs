# AGENTS.md

This file provides guidance to Generative AI (e.g., codex/claude) when working with code in this repository.

## プロジェクト概要

個人の Emacs 設定ファイル集.

## ファイル構成

- 設定の元は `README.org` だけ.
  `make` で tangle して `early-init.el`, `init.el`, `init-wl.el` を作る.
  これらの `.el` は git の管理外.
- `Makefile` は git で管理している.
  - `README.org` にも `#+begin_src makefile-gmake :tangle no` で同じ内容の写しがある.
     片方を直したら, もう片方も直すこと.
- `README.org` は HTML としても公開している.
- `backup.org` は git の管理外. 使わなくなった節を移しておく場所.
- `tree-sitter` は `~/.cache/emacs/tree-sitter` への symlink (`make` が作る).

## 環境

- 手元は Emacs 31.1 (Debian), Org 9.8.
  foot + tmux で `TERM=tmux-direct emacs -nw` として使っている.
  - Debian stable 向けに Emacs 30 系も意識すること.  
- WSL と macOS でも使う.
- `site-start.d` は読まない (`--no-site-file`).
  - site-start と重なる設定も消さない.

## 作業の進め方

- 返答は日本語で, 一歩ずつ.
- `make` とコミットはユーザーが行う.
- 頼まれていないことはしない. 提案もしない.
- 削除やテストは, 頼まれた編集に混ぜない.
  説明して了承を得てから, 別に行う.
- コメントアウトされた行を残すか消すかは, その都度聞く.
- 確かめていないことを, 事実として書かない.
  何と何を比べたのかも書く.
- 次に回す項目は, メモだけでなく `README.org` に TODO か MEMO として書く.
- コミットメッセージは, 頼まれた時だけ案を出す.
  `Co-Authored-By:` などのトレーラーを**付けない**こと.

## README.org の書き方

- 本文は 78 桁以内. 日本語は句読点の後で改行する.
- 句読点は半角の `, .` を使う.
- 日本語と英数字の間には空白を入れる.
- 仕組みではなく意図を書く. 要らない読点は打たない.
- コードのコメントは最小限にして, 説明は地の文に書く.
- `CUSTOM_ID` は自分で作らない. 保存時に自動で付く.
- 校正はブロック毎に「行 / 今 / 案」を示し, 了承を得てから書き換える.

## leaf の書き方

- `:custom` は使わず, `:init` か `:config` の中で `setq` を使う.
- face の区別に italic を使わない (和文に適切な italic が無い).
- keyword の順:
  - 頭: `:disabled :if :emacs>= :tag :doc :ensure :vc :require :after
    :leaf-defer :mode :defun :defvar :commands :pl-setq :custom-face
    :setq-default`, その後に `:bind :bind*`.
  - 本体: `:preface` → `:advice` → `:hook` → `:init` → `:config` → `:defer-config`.
- 区切り線は, 前の行の字下げを引き継いで `;; ` を書き,
  `-` を続けて 78 桁目まで伸ばしたもの (`my:fill-line-with-char`, `C-c l` と同じ).
  本体の section が 2 つ以上ある時と, `;;;###autoload` の前に入れる.
- 閉じ括弧 `  )` は独立した行に置く.
- `:commands`, `:bind`, `:hook` などがあると,
  `:pl-setq` と `:config` は `eval-after-load` の中に入る.
  autoload が既にあっても, `:commands` を消す前に leaf の展開を確かめる.
  (org-capture で `:commands` を消したら, 起動時に plstore-open が走った.)
- leaf は各 block のエラーを捕まえて `Warning (leaf)` にする.
  CI が green でも, ログの警告は確かめる.

## CI

- `.github/workflows/build.yml` で, Emacs 30.1, 30.2, 31.1, snapshot に対して `make` を実行する. snapshot は失敗してもよい.
- native compile が使えない Emacs では, `Makefile` が `early-init.el` と `init.el` を byte-compile する. `make` は init.el を 3 回読む (起動の確認と, 2 回の byte-compile).
- `:vc` の URL は https にする (CI には ssh の鍵が無い).

## 持ち越し

`README.org` の TODO と MEMO に書いてある.
