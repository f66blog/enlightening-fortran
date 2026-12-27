# Enlightening Fortran

An essential, turbo-fast subset of modern Fortran, in your browser.

名前は、稲妻（lightning）と書くつもりで lightening（軽くすること）と綴り間違えたところから、いっそ enlightening（啓蒙）にしたものです。

ブラウザの中だけで動くFortranコンパイラです。インストールもサーバーも要りません。

- 書いたプログラムをその場でWebAssemblyに翻訳して実行します。プログラムがどこかへ送られることはありません
- コンパイラ自身もFortranで書かれています（dosf90のWebAssembly版）
- `do concurrent`のループは、ブラウザのWebGPUを使ってGPUで計算できます（Safari 27、Chrome 137、Firefox 153以降。使えないときはCPUで計算します）

## モダンFortranだけのサブセット

古い書き方を捨てて言語を小さくする方針は、Lahey社のELF90（Essential Lahey Fortran 90）にならいました。
何を残し何を捨てるかは、作者（というよりClaude Opus 5.6への注文主）の好みで決めています。そのため、普通のFortranのプログラムがそのまま通るとは限りません。

- 捨てたもの：固定形式、暗黙の型、`goto`と文番号、`common`、`equivalence`、`data`、`namelist`、外部手続き、`real*8`形式
- 必ず書くもの：`implicit none`、仮引数の`intent`（または`value`）、`sum(a, dim=1)`のような`dim=`や`kind=`
- 残したもの：配列演算、`where`、`forall`、`do concurrent`、派生型と`class`、`submodule`、`block`、`associate`など（Fortran 2018と2023の機能も一部使えます）

個人の趣味の作品で、無保証です。Lahey社をはじめ、他社の製品とは関係ありません。
