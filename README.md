# Enlightening Fortran

An essential, turbo-fast subset of modern Fortran, in your browser.

名前は、稲妻（lightning）と書くつもりで lightening（軽くすること）と綴り間違えたところから、いっそ enlightening（啓蒙）にしたものです。

ブラウザの中だけで動くFortranコンパイラです。インストールもサーバーも要りません。

- 書いたプログラムをその場でWebAssemblyに翻訳して実行します。プログラムがどこかへ送られることはありません
- 手元のデータファイルをプログラムから読み、書いたファイルを保存できます。これもブラウザの中だけで処理し、送信しません
- Windows、Linux（x86-64とARM 64ビット）、DOS用の実行ファイルも作って保存できます
- コンパイラ自身もFortranで書かれています（dosf90のWebAssembly版）
- `do concurrent`のループは、ブラウザのWebGPUを使ってGPUで計算できます（Safari 27、Chrome 137、Firefox 153以降。使えないときはCPUで計算します）

## モダンFortranだけのサブセット

古い書き方を捨てて言語を小さくする方針は、Lahey社のELF90（Essential Lahey Fortran 90）にならいました。
何を残し何を捨てるかは、作者（というよりClaude Opus 5.6への注文主）の好みで決めています。そのため、普通のFortranのプログラムがそのまま通るとは限りません。

- 捨てたもの：固定形式、暗黙の型、`goto`と文番号、`common`、`equivalence`、`data`、`namelist`、外部手続き、`real*8`形式
- 必ず書くもの：`implicit none`、仮引数の`intent`（または`value`）、`sum(a, dim=1)`のような`dim=`や`kind=`
- 残したもの：配列演算、`where`、`forall`、`do concurrent`、派生型と`class`、パラメータ付き派生型（`kind`と`len`）、`submodule`、`block`、`associate`など（Fortran 2018と2023の機能も一部使えます）

## Fortran 2028の総称手続き（試作）

次の規格の草案（J3/26-007r1）に入っている generic subprogram を、一足先に試せます。日本からの提案（WG5 N2217）がもとになった機能です。
1つの手続きを書けば、型、種別、次元の組合せごとの手続きをコンパイラが作ります。見本「Fortran 2028の総称手続き」をお試しください。

```fortran
generic subroutine axpy(a, x, y)
  real([real32, real64]), intent(in) :: a
  typeof(a), rank(0:3), intent(in) :: x
  typeof(a), rank(rank(x)), intent(inout) :: y
  y = a * x + y
end subroutine axpy
```

草案に基づく試作なので、規格が決まるまでに変わることがあります。

A prototype of the *generic subprograms* of the Fortran 2028 working draft (J3/26-007r1), which began as a proposal from Japan (WG5 N2217), can be tried here in the browser.

個人の趣味の作品で、無保証です。Lahey社をはじめ、他社の製品とは関係ありません。
