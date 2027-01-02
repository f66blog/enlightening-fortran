# Enlightening Fortran

An essential, turbo-fast subset of modern Fortran. The compiler, `enfor`, is written in that subset and compiles itself.

モダンFortranだけのサブセットと、そのコンパイラ`enfor`です。Fortranで書かれていて、自分自身（約7万5千行）を数秒で翻訳できます。
アセンブラもリンカもランタイムライブラリも使わず、実行ファイルを直接書き出します。

**ブラウザで試せます：<https://f66blog.github.io/enlightening-fortran/>**

**実行ファイルのダウンロード：[Releases](https://github.com/f66blog/enlightening-fortran/releases/latest)**（Windows、macOS、Linux、MS-DOS）

- インストールもサーバーも要りません。その場でWebAssemblyに翻訳して実行し、プログラムやデータがどこかへ送られることはありません
- 手元のデータファイルを読み、書いたファイルを保存できます。Windows、Linux、macOS、DOS用の実行ファイルも作って保存できます
- `do concurrent`のループは、WebGPUを使ってGPUで計算できます（Safari 27、Chrome 137、Firefox 153以降。使えないときはCPUで計算します）

*The compiler writes executables for Windows, Linux (x86-64, AArch64, RISC-V), macOS, MS-DOS and WebAssembly directly, without an
assembler, a linker or a runtime library. The manual is in Japanese; the comments and the error messages are in English.*

## 作れるもの

1つのコンパイラが、どの機械の上でも、次のすべての実行ファイルを作れます。

| 指定 | 対象 |
|---|---|
| `-win`、`-32` | Windows（x86-64、32ビット） |
| `-linux`、`-arm64`、`-riscv64` | Linux（x86-64、AArch64、RISC-V 64）。libcも要らない静的な実行ファイル |
| `-mac` | macOS（Appleシリコン）。署名まで自分で付けるので、Xcodeは不要 |
| `-dos` | MS-DOS（386と387、DPMI） |
| `-wasm` | WebAssembly。コンパイラ自身もブラウザの中で動く |
| `-riscv32`、`-esp32p4`、`-esp32s31` | OSのないRISC-V 32ビット（QEMU、マイコンESP32-P4とESP32-S31） |
| `-rv32linux` | Linux（RISC-V 32ビット）。浮動小数点の命令を使わない |

- `do concurrent`のループは、複数のコア（`-parallel`）やGPU（`-gpu`）で計算できます
- coarrayを1台の機械で試せます（64ビットのWindows、x86-64のLinux、macOS）。像の動く順番は種で決まり、同じ実行を繰り返せます
- Fortran 2023の、度で測る三角関数（`sind`など）と半回転で測る三角関数（`sinpi`など）があります。`sind(30.0d0)`はちょうど0.5です
- 計算結果は、どの対象でも最後の桁まで同じになるように作っています（`-fast`、GPU、32ビットの一部を除く）
- CのAPIやライブラリは`bind(c)`で呼べます
- 実行時エラーで止まったときは、呼び出しの経過（traceback）を示します。指定は要らず、正常に動く間の速さも変わりません
  （WebAssemblyでは、小さな手続きを非常に多く呼ぶプログラムが少し遅くなります。`-fast`では入れません）

### coarrayを1台の機械で試す

    enfor -check samples/co_wrong.f90

`-check`を付けると、`sync`の忘れを、両方の行を示して教えます。計算の結果がたまたま正しくても見つかります。

    No sync between two accesses to t(6)[3]:
      image 3 writes it in co_wrong.f90:19
      image 4 reads it in co_wrong.f90:16

学ぶためのもので、速くするためのものではありません。像（image）は一度に1つだけ動き、次に動く像は種（`ENFOR_SEED`）で決まります。
像の数は`ENFOR_IMAGES`で変えられます。全部の像が待ったままになると、どの像がどの行で待っているかを示して終わります。
`sync all`、`sync images`、`critical`、イベント（`event post`、`event wait`）、`co_sum`、`co_max`、`co_min`、`co_broadcast`、割付けcoarray、引数のcoarray、`[2,*]`のような像の並びが使えます。
見本は`samples`の`co_heat.f90`、`co_event.f90`、`co_alloc.f90`、`co_plate.f90`、`co_pi.f90`です。

### traceback

    Runtime error: stack overflow (see option -stack)
      f         overflow.f90:4
      f         overflow.f90:8  (290 times)
      t         overflow.f90:17

添字の誤り（`-check`）、0での割り算、不正なメモリー参照、スタックあふれ、入出力の誤り、`error stop`で、止まった行と、そこまでの呼び出しを
内側から順に示します。`do concurrent`を別のコアが計算している最中の誤りでも、それを囲む手続きと呼び出し元まで出ます。
Windows（64、32ビット）、Linux（x86-64、AArch64、RISC-V）、macOS、WebAssembly（Node.jsとブラウザ、Webページ）で使えます。
DOSでは、0での割り算などCPUの例外はDPMIホストに任せます。ESP32-P4とESP32-S31では、まだ出ません。WebAssemblyで`-fast`を付けると、
`-check`がなければ表を入れません。ブラウザが止まった場所を教えないとき（Safari）は、いちばん内側の手続きは名前だけになります。

### GPU（`-gpu`）

`do concurrent`と書くだけで、GPU用の言語やライブラリを使わずにGPUで計算できます。使えないときはCPUで計算します。

| 環境 | 使うもの | 動作を確かめたGPU |
|---|---|---|
| Windows | Vulkan | Intel Iris Xe |
| Linux（x86-64） | Vulkan | AMD Radeon（Ryzen内蔵） |
| Linux（AArch64） | Vulkan | NVIDIA GB10、**Raspberry Pi 500内蔵のVideoCore VII** |
| ブラウザ | WebGPU | iPad |
| macOS（Appleシリコン） | Metal | Apple M4 |

速さの例（`samples/gpu_loops.f90`を`-fast`で。M4のMac mini、10コア。ミリ秒、2回目からの最良）：

| 計算 | 1コア | `-parallel` | `-gpu` |
|---|---:|---:|---:|
| Mandelbrot集合（1024 x 1024、1000回まで） | 473.4 | 80.8 | 2.8 |
| 32768個の物体の重力 | 1746.2 | 451.0 | 26.2 |
| `y = y + a * x`（1200万要素） | 1.7 | 1.4 | 1.7 |
| `y = sin(6 * x) * exp(-x)`（1200万要素） | 68.0 | 13.3 | 2.1 |
| 2乗の和、最大、最小、個数（1200万要素） | 56.5 | 8.4 | 1.6 |
| 円の中の格子点（1億点） | 102.5 | 21.6 | 3.6 |

大きな配列は、写さずにそのままGPUへ貸します（Appleシリコンは、CPUとGPUがメモリーを共有しています）。最初の1回は、カーネルの翻訳に約0.05秒かかります。
`y = y + a * x`のように、GPUにしても速くならない計算は、自動でCPUに回します。`real(8)`の計算は、GPUではなくCPUで行います。

### 電子ペーパー（ESP32-S31）

4.7インチの電子ペーパー端末Metalio E-Ink4 Plusを、OSもライブラリもなしに、Fortranだけで動かせます（`samples/eink4.f90`）。

- 684×1216画素、16階調。写真のような絵は`paper_gray`で直す
- 変わった画素だけを白黒で書き換える。1文字なら約20ミリ秒
- 指での入力、寒色と暖色を混ぜるフロントライト
- `do concurrent`を2つのコアで計算（`-parallel`）、外部メモリー32 MB

```
enfor -esp32s31 -parallel -o draw samples/eink4.f90 samples/draw.f90
python tools/p4run.py draw
```

本体のメモリーに読み込んで動かすだけで、フラッシュには書きません。終わったら、電源ボタンを15秒ほど押して切り、入れ直すと元のファームウェアに戻ります。
見本は、指で描く`draw.f90`、光線追跡の`photo.f90`、16階調の`paper.f90`、速い書き換えの`fast.f90`、ライトの`light.f90`、
階調を測る`tones.f90`と`mix.f90`です。濃さの表は1台で測った値なので、ほかの個体では少し違うかもしれません。

## 使い始める

gfortran（またはWindowsならIntelのifx）だけで作れます。

    sh build.sh                                # Windowsでは build.bat（ifxなら build.bat ifx）
    sh selfhost.sh                             # 自分自身を2回翻訳して、同じになることを確かめる（selfhost.bat）
    self/enfor samples/hello.f90 -o hello     # self のコンパイラは、指定がなければ、その機械用のものを作る
    ./hello

使える機能、指定の意味、対象ごとの注意、コンパイラの構成は[説明書](MANUAL.md)にあります。

## モダンFortranだけのサブセット

古い書き方を捨てて言語を小さくする方針は、Lahey社のELF90（Essential Lahey Fortran 90）にならいました。
何を残し何を捨てるかは、作者（というよりClaude Opus 5.6への注文主）の好みで決めています。そのため、普通のFortranのプログラムが
そのまま通るとは限りません。

- 捨てたもの：固定形式、暗黙の型、`goto`と文番号、`common`、`equivalence`、`data`、`namelist`、外部手続き、`real*8`形式
- 必ず書くもの：`implicit none`、仮引数の`intent`（または`value`）、`sum(a, dim=1)`のような`dim=`や`kind=`
- 残したもの：配列演算、`where`、`forall`、`do concurrent`、派生型と`class`、パラメータ付き派生型（`kind`と`len`）、`submodule`、
  `block`、`associate`など（Fortran 2018と2023の機能も一部使えます）

### Fortran 2028の総称手続き（試作）

次の規格の草案（J3/26-007r1）に入っている generic subprogram を、一足先に試せます。日本からの提案（WG5 N2217）がもとになった機能です。
1つの手続きを書けば、型、種別、次元の組合せごとの手続きをコンパイラが作ります。

```fortran
generic subroutine axpy(a, x, y)
  real([real32, real64]), intent(in) :: a
  typeof(a), rank(0:3), intent(in) :: x
  typeof(a), rank(rank(x)), intent(inout) :: y
  y = a * x + y
end subroutine axpy
```

草案に基づく試作なので、規格が決まるまでに変わることがあります。

*A prototype of the generic subprograms of the Fortran 2028 working draft (J3/26-007r1), which began as a proposal from Japan
(WG5 N2217).*

## しくみ：x64の機械語を中間言語にする

ふつうのコンパイラは、機械に依存しない中間表現を作り、そこから各CPUの機械語を作ります。`enfor`は違い、
**最適化まで済んだx64の機械語を、中間言語として使います**。

    Fortran
      └→ x64の機械語（メモリーの中）
           ├→ そのまま：Windows、Linux（x86-64）
           ├→ AArch64：Linux、macOS
           ├→ RISC-V 64、RISC-V 32
           └→ WebAssembly

変数のレジスタへの割り当て、手続きの展開、ループの番地の計算、複数の要素の同時計算は、x64の段階で済ませます。翻訳部は、その機械語を
解読して手続きと区画に分け、どのレジスタとフラグがどこで必要かを調べてから、相手の命令に置き換えます。
例外は、32ビットのWindowsとDOS（386の命令を直接作る）と、GPU（`do concurrent`のソースからSPIR-Vを作り、ブラウザ用にはそれをWGSLに、Mac用にはMSLに直す）です。

最初からそう設計したのではありません。先にx64版が完成し、よく試験してあったので、それを土台にするのが近道でした。

### 利点

- **対象を足しやすい**。解読と解析（約1200行）は共通で、AArch64の翻訳部は約1800行です。macOS版は、それに番地の作り方、OSの呼び方、
  ファイルの形式を足しただけです
- **言語の機能は1回作ればよい**。総称手続きやパラメータ付き派生型は、どの対象でも同じように使えます
- **結果が揃う**。計算の順序も丸めも同じなので、どの対象でも最後の桁まで一致します。初等関数も自前なので、OSの数学ライブラリの違いは
  入りません
- **誤りを見つけやすい**。x64版の出力とそのまま比べれば済むので、試験の正解を対象ごとに用意しなくてすみます
- **アセンブラで書いた部分も翻訳できる**。起動部や行列の積も、大部分は1つのソースで足ります

### 欠点

- **レジスタを余らせる**。AArch64とRISC-Vには整数のレジスタが31本ありますが、変数に割り当てるのはx64の都合で決めた整数6個と実数6個だけです
- **2オペランドの癖が残る**。x64は`a = a + b`の形の命令が中心なので、3オペランドのCPUでは要らない複写が混じります。RISC-V 32では、
  後から取り除く段階（`m_tidy`）を加えました
- **相手だけが持つ命令を使いにくい**。NEONは128ビットの演算を写すだけで、SVEやRISC-Vのベクトル命令は使いません
- **x64の決まりごとを背負う**。フラグ、0での割り算、実数を整数に直すときのあふれ、メモリーの順序の強さが違うので、合わせるための命令が要ります
- **情報が失われている**。機械語には型も配列もないので、翻訳部は大きな組み替えができません。どの数が番地なのかさえわからず、
  番地が動くmacOSでは、x64を作るときに付けた印を頼りに見分けています
- **32ビットのCPUには遠い**。64ビットの値を2本のレジスタに分けるため、RISC-V 32の翻訳部がいちばん大きくなりました

できるコードの大きさは、コンパイラ自身で比べるとx64の約1.07倍（AArch64）と約1.09倍（RISC-V 64）です。はじめからそのCPU向けに
最適化した場合に比べてどれだけ遅いかは、まだ測っていません。

最高の速さより、**1人分の手間で多くの機械に同じ結果を出すこと**を選んだ構成です。x64の機械語を別のCPUの命令に直す点は、AppleのRosetta 2にも
似ていますが、自分で作ったコードだけを相手にするので、決まりごとがわかっていて、ずっと簡単です。

## フォルダー

| | |
|---|---|
| `src` | コンパイラ（`m_blob.f90`、`m_lib.f90`、`m_lib64.f90`は自動生成） |
| `lib` | 実行時ライブラリ（enfor自身で翻訳する） |
| `rt` | 起動部など、アセンブラとCで書いた小さな部分 |
| `samples` | 見本。`corep4x.f90`、`shell.f90`などは、M5Stack CoreP4XでOSなしに動く小さなシェルの部品。`eink4.f90`はMetalio E-Ink4 Plusの電子ペーパー |
| `tests` | 試験 |
| `wasm` | ブラウザ用のページの部品。`index.html`はそこから作ったもので、公開ページそのもの |
| `png` | 拡張子を`.html`に変えると公開ページとして動く画像`enfor.png`を作る |
| `tools` | ESP32-P4への書き込み、ESP32-P4とESP32-S31での実行、シリアルの先のLinuxでの実行（`linrun.py`）など |

## 名前

稲妻（lightning）と書くつもりで lightening（軽くすること）と綴り間違えたところから、いっそ enlightening（啓蒙）にしたものです。
コンパイラの`enfor`は**En**lightening **For**tranの略で、書き方の決まりを守らせる（enforce）ものでもあります。
MS-DOS用に作り始めたので、もとの名前はdosf90でした。

個人の趣味の作品で、無保証です。Lahey社をはじめ、他社の製品とは関係ありません。
ライセンスはMIT（[LICENSE](LICENSE)）。ほかの作品に由来する部分は[THIRD_PARTY.md](THIRD_PARTY.md)にあります。
