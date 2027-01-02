# Enlightening Fortranの説明書

Fortranで書かれたコンパイラです。64ビットまたは32ビットのWindowsコンソールプログラム（PE32+、PE32）、
x86-64、ARM 64ビット（AArch64）、RISC-V 64ビットのLinuxプログラム（ELF）、macOSのプログラム（Mach-O）、WebAssemblyのモジュール、または386＋387用の32ビットDOSプログラム（DPMI）を、外部のアセンブラやリンカを使わずに直接出力します。
自分自身をコンパイルできます。

## 使い方

    enfor [-32 | -dos | -linux | -arm64 | -mac | -riscv64 | -riscv32 | -esp32p4 | -esp32s31 | -rv32linux | -wasm] [-o out.exe] [-check] [-O0 | -avx2] [-fast] [-gpu] [-parallel] [-images n] [-stack kbytes] [-notraceback] [-v] file.f90 ... または @一覧 [name.dll | name.so | name.dylib ...]

- 指定なしで64ビットWindows用、`-32`で32ビットWindows用、`-dos`でDOS用のEXEを出力。`-linux`で64ビットLinux（x86-64）用の実行ファイルを出力。
  Linux上のコンパイラは、指定なしでLinux用を出力する（Windows用は`-win`）
- `-arm64` ARM 64ビット（AArch64）のLinux用の実行ファイルを出力する（「ARM 64ビットのLinux用」を参照）
- `-mac` macOS（Appleシリコン）用の実行ファイルを出力する（「macOS用」を参照）
- `-riscv64` RISC-V 64ビットのLinux用の実行ファイルを出力する（「RISC-V 64ビットのLinux用」を参照）
- `-riscv32`、`-esp32p4` OSのないRISC-V 32ビット用のプログラムを出力する。前者はQEMUの`virt`、後者はマイコンESP32-P4（「OSのないRISC-V 32ビット」を参照）
- `-wasm`  WebAssemblyのモジュールを出力する（「WebAssembly用」を参照）
- `-check` 添字の範囲、未割付け、省略された引数の参照、形状の不一致を実行時に検査
- `-O0`    最適化しない（64ビット版のみ。変数をレジスタに置かず、配列要素の番地を毎回計算し、1要素ずつ計算し、手続きを展開しない。結果は同じ）
- `-avx2`  複数の要素の同時計算にAVX2の命令を使う（64ビット版のみ。結果は同じ）。できたEXEはAVX2とFMAのあるCPUが必要で、
  ない場合は起動時にその旨を表示して終わる
- `-fast`  最後の桁が変わってもよいので、速くする（64ビット版のみ）。0に近すぎて桁が落ちた数（非正規化数。`real(8)`で約2.2e-308未満、
  `real(4)`で約1.2e-38未満）は、入力も結果も0とみなす。多くのCPUは、これを普通の数の100倍近い時間をかけて計算するため（x86-64ではMXCSRの
  FTZとDAZ、ARM64とmacOSではFPCRのFZを、主プログラムの始めとスレッドに設定する。呼び出したCの関数にも効く。RISC-Vとブラウザにはこの設定がない）。総和、積、最大、最小を、いくつかの部分に分けて計算してからまとめる。
  `-avx2`も付けると、`a*b + c`を1回の丸めで計算する命令（FMA）を使う。付けなければ、結果は常に`-O0`と同じ。
  `-wasm`では、`-check`がなければ`-notraceback`と同じく、実行時エラーの経過を示すための表と印を入れない（速さを優先する。
  「実行時エラーの場所」を参照）。ほかの対象の`-fast`では表を入れる
- `-gpu`   `do concurrent`をGPUでも計算できるようにする（64ビット版のみ。「GPUで計算する」を参照）
- `-parallel` `do concurrent`を複数のCPUコアで計算する（64ビット版のみ。「複数のコアで計算する」を参照）
- `-images n` coarrayの像の数（1〜64、指定がなければ4。「coarray」を参照）
- `-stack` スタックの大きさ（既定1024KB）
- `-notraceback` 実行時エラーのときに呼び出しの経過を示すための表を入れない（「実行時エラーの場所」を参照）
- `-v`     コード・データの大きさと、翻訳にかかった時間も表示

翻訳に成功すると、`samples\solve.exe: 76 lines, 76288 bytes`のように、できたファイルの名前、ソースの行数、大きさを1行表示します。
誤りがあるときは、代わりにファイル名と行番号の付いた`error:`を表示し、EXEを作りません。

`@一覧`と書くと、テキストファイル`一覧`からファイル名を1行に1つずつ読みます（DOSのコマンド行の長さの制限を避けるため）。

ソースは複数並べられます。モジュールは、使う側より前に置いてください。EXEの名前は最後の
ファイルから付きます。

    enfor samples\heat_mod.f90 samples\heat.f90

### Windows用

Windowsのコマンドプロンプトで、そのまま動きます。EXEには、使う手続きだけが入ります。

    enfor samples\hello.f90
    samples\hello

使うDLLは、`bind(c)`で他を指定しなければ`KERNEL32.dll`だけです。署名のない自作形式のEXEなので、ウイルス対策ソフトが
警告することがあります。ゼロ除算、スタック不足、不正なメモリ参照は、メッセージと呼び出しの経過を出して
終了コード3で止まります（「実行時エラーの場所」を参照）。

### 大きな配列（64ビット版）

要素数や添字が2^31-1（約21億）を超える配列は、`integer(8)`を明示して使います。`integer(4)`の変数が黙って広げられることはありません。

    integer, parameter :: i8 = selected_int_kind(18)
    real(8), allocatable :: x(:)
    integer(i8) :: n
    n = 3000000000_i8
    allocate (x(n))
    do concurrent (integer(i8) :: i = 1:n)
      x(i) = real(i, kind=8)
    end do
    write (*, *) size(x, kind=i8), maxloc(x, kind=i8), sum(x)

- 添字、部分配列の範囲、配列の上下限、DO変数、配列構成子とI/OのDO形反復の変数、`do concurrent`と`forall`のその場での宣言に`integer(8)`を使える
- `size` `lbound` `ubound` `shape` `count` `maxloc` `minloc` `findloc`は、`kind=8`を付ける。付けない結果が`integer(4)`に収まらないと、値は正しくない。`-check`を付けると`size` `lbound` `ubound` `count`の結果を調べ、収まらなければエラーで止まる
- `cshift` `eoshift`のずらす量は`integer(8)`でもよい
- `inquire`の`size=` `pos=` `nextrec=` `recl=`は`integer(8)`の変数で受け取れる。`integer(4)`に収まらないときは-1になる
- 静的な配列（上下限が定数で`allocatable`でないもの）は、全部合わせて約2GBまで。それを超える配列は`allocatable`にする
- `-parallel`は、`integer(8)`の添字のループも分担する

例：`samples\big.f90`

### 32ビットWindows用（-32）

    enfor -32 -o hello32.exe samples\hello.f90

使える機能と計算結果は64ビット版と同じです。違いは次のとおりです。

- 2GBを超える配列と、要素数が2^31-1を超える配列は、64ビット版だけで使える（「大きな配列」を参照）
- 64ビット版のほうが速い。ループの中でよく使う変数をレジスタに置き、配列要素の番地は周回ごとに計算し直さずに順に進め、実数の簡単なループは2要素（単精度は4要素、`-avx2`ではその倍）ずつ計算し、`integer(8)`の計算は1命令ずつで済む。小さな手続きは呼び出さずにその場に展開する
- 実数の計算は、64ビット版はSSE2、32ビット版とDOS版はx87を使う（「数値の扱い」を参照）
- EXEは、どちらも400000h番地に固定して読み込まれる

### DOS用（-dos）

    enfor -dos -o samples\dos\hello.exe samples\hello.f90

実行にはDPMIホストが必要です。`CWSDPMI.EXE`を、EXEと同じフォルダ、カレントフォルダ、
PATHのいずれかに置いてください（Windows 3.1/9xのDOS窓では不要）。Charles W. Sandmann氏のフリーソフトウェアで、DJGPPの配布場所などから`csdpmi7b.zip`として入手できます。
64ビット版Windowsでは直接動かないので、DOSBoxなどを使います。

    mount c C:\enfor
    c:
    samples\dos\hello

## 実行時エラーの場所（traceback）

実行時エラーで止まると、メッセージの後に、そのとき動いていた手続きとその行を、内側から順に標準エラー出力に表示します。
64ビットのWindows用とLinux用、ARM64用、macOS用、RISC-V 64用、32ビットWindows用、DOS用、WebAssembly用（Node.jsとブラウザ）で表示します。

    Runtime error: subscript 11 out of bounds at line 8
      inner     tb.f90:8
      outer     tb.f90:12
      tb        tb.f90:4

- 対象：`-check`による検査（添字の範囲など）、割付けと解放の誤り、`iostat=`のない入出力の誤り、`error stop`、0での整数の割り算、
  不正なメモリー参照、スタックあふれ。`stop`と`error stop ..., quiet=.true.`では表示しない
- 指定なしで表示する。`-notraceback`を付けると表を入れず、メッセージだけになる。正常に動く間の速さと計算のコードは変わらない。
  表の分だけファイルが大きくなる（コンパイラ自身では、x64で約250KB、3.5%。ARM64、macOS、RISC-V 64では、位置の対応表と、
  0での割り算の検査ごとの`brk`（`ebreak`）の分が加わって約420KB、5.7%。32ビットWindows用とDOS用では約100KB、2.1%）
- 行は文の始まりの行。呼び出した側は、呼び出した文の行。その場に展開した手続きも、もとの手続きの名前と行で示す
- 同じ手続きと行が続くとき（再帰）は1行にまとめて回数を示す。30行を超えるときは、最初の20行と最後の10行だけを示す
- ファイルの名前にはフォルダーを含めない（実行ファイルにフォルダーの名前を残さないため）
- 実行時ライブラリの中は示さない。Cの関数から呼ばれた手続き（`bind(c)`の呼び戻し）は、そこまでを示す
- `-parallel`で別のスレッドが計算している`do concurrent`の中の誤りも、囲む手続きとその呼び出し元まで示す。スレッドは囲む手続きの
  フレームの写しで動くので、写しの`[rbp]`から主スレッドのスタックへ移ってたどる（`rt\rtx64.asm`の`sv_frame`が、このスレッドと
  主スレッドのスタックの範囲を返す。Linuxのスレッドの範囲は`rt\par64.asm`の`spawn`が`gs:1478h`と`gs:1480h`に置く）
- DOS用では、0での割り算、不正なメモリー参照、スタックあふれは前と同じくDPMIのホスト（CWSDPMIなど）に任せるので、
  表示しない。それ以外の誤り（`-check`の検査、割付け、入出力、`error stop`）は表示する
- ESP32-P4用（と`-riscv32`）では、まだ表示しない（メッセージは前と同じ）
- WebAssembly用（`-wasm`）：`-fast`を付けると、`-check`がなければ表を入れない（`-notraceback`と同じ。前と同じ出力で、速さも
  前と同じ）。`-fast -check`なら入れる。ほかの対象の`-fast`は変わらない
- WebAssembly用のしくみ：x64のコードを翻訳したものなので、フレームの鎖も翻訳の側で作る（`src\m_wasm.f90`）。
  - Fortranの手続きを呼ぶ前に、x64の`call`と`push rbp`が書く2語（x64での戻り番地と、呼ぶ側のRBP）をスタックに書く。
    だから`[rbp]`と`[rbp+8]`はx64と同じで、`lib\r_io.f90`の`rt_traceback`がそのまま使える。`-check`などの誤りは、これで示す
  - いちばん内側で動いているFortranの手続きのフレームを、呼ぶ前と戻った後にメモリーの決まった所（`rt\rtx64.asm`の`tbframe`）に書く
  - 割り算の前に割る数を調べ、0なら`rt\linux.asm`の`divide`が、ほかの対象で落ちたときと同じように示す（どのブラウザでも行が出る）
  - それ以外のtrap（不正なメモリー参照、スタックあふれ、ブラウザの呼び出しの深さの限界、割り算のあふれ）は、`wasm\host.js`の
    `Traceback`が、`tbframe`からの鎖と`Error.stack`の関数の並びを突き合わせて示す。いちばん内側の行は、`Error.stack`が
    モジュールの中の位置を示すとき（Chrome、Firefox、Node.js）だけ出し、示さないとき（Safari。iPadで確認）は手続きの名前だけにする。Safariはブラウザ自身のスタックが小さく、深い再帰が早めに止まる（例では、Chromeの2443回に対して534回）。
    位置とx64の番地の対応表は、モジュールの末尾のカスタムセクション`enfor.traceback`にある（`src\m_emit.f90`の`wasm_map`）
  - 不正なメモリー参照とスタックあふれは、`tbframe`がスタックの底の近く（その手続きのフレーム＋4 KB以内）かどうかで見分け、
    ほかの対象と同じメッセージにする。表のないモジュールでは、前と同じく1つのメッセージ
  - 0番地に近い番地への参照は、WebAssemblyでは誤りにならないので示せない（前と同じ。空のポインタは`-check`で見つかる）
  - 遅くなるのは、小さな手続きを非常に多く呼ぶ場合（再帰のフィボナッチ数で約1.4倍、コンパイラ自身の翻訳で約1.2倍）。ループが主の計算はほとんど変わらない。
    ファイルは大きくなる（コンパイラ自身では17%、gzipで32%）。Webページに入れるコンパイラ自身は`-notraceback`で作る
- 表は翻訳の最後に、使われない手続きを除いた後で、データの末尾に置く（`src\m_emit.f90`の`make_table`）。実行時には`lib\r_io.f90`の
  `rt_traceback`がフレームの鎖（`[rbp]`と`[rbp+8]`）をたどって表を引く。落ちたときは、`rt\linux.asm`と`rt\rtx64.asm`の`crash`が
  その時点のレジスタを残してから呼ぶ。Windowsでスタックがあふれたときは、データに置いた64KBを代わりのスタックにする
- ARM64、macOS、RISC-V 64（`-arm64`、`-mac`、`-riscv64`）：x64のコードを翻訳するので、翻訳後のコードの位置はx64の位置と違う。`src\m_arm64.f90`と
  `src\m_riscv64.f90`が翻訳の途中で「翻訳後の位置とx64の位置」の組を記録し、`src\m_emit.f90`の`make_map`が、行や手続きの変わり目だけを残した
  対応表にして、翻訳後のコードの末尾に置く（データの後ろはbssなので）。`rt_traceback`は戻り番地を対応表でx64の位置に
  直してから表を引く。0での割り算の検査は、表があるときだけ検査ごとに`brk`を1つ持つ（どの割り算かを示すため。検査の
  命令そのものは同じ）。落ちたときは`rt\linux.asm`の`crash`が、ucontextから`pc`、`x29`、`x28`、`x30`（RISC-Vでは`pc`、
  `x8`、`x18`、`ra`）を残す。対応表を引いた結果は直前の8個を覚えておくので、大きなプログラムの深い再帰でも遅くならない。macOSでは
  `rt\mac64.s`の`signal`が、それらをLinuxと同じ位置に写して渡す。macOSではプログラムが4 GBより上に移されるので、
  表の番地に、実行時のずれ（`rt\rtx64.asm`の`sv_frame`が`h_main`の番地から求める）を足して引く
- 32ビットWindows用とDOS用：表の番地は`rt\rt32.asm`のデータの44番地。`rt\os.asm`の`sv_frame`がフレームとスタックの範囲
  （Windowsは`fs:[8]`と`fs:[4]`、DOSはbssの末尾から始めのesp）を返す。Windowsで落ちたときは`crash`がCONTEXTから
  Eip、Ebp、Espを残し、スタックがあふれたときは64KBの代わりのスタックに乗り換えてから127番を呼ぶ
- 試験：`python3 tests/traceback.py`（`tests/traceback.txt`のプログラムを4通りの指定で動かし、表示を比べる）。
  `WIN=runpe64`でWindows用も（`tests/runpe64.c`から作る）、`GFORTRAN=1`でgfortranの`-g -fbacktrace`の行とも比べる。
  `SYSTEMS="-arm64 -mac -riscv64 -32 -dos"`で、ARM64用（qemu-aarch64）、macOS用（qemu-aarch64と`tests/macload.c`、
  `MACLOAD=`にその場所）、RISC-V 64用（qemu-riscv64）、32ビットWindows用（`tests/runpe.c`、`RUNPE=`）、DOS用
  （`tests/runhw.c`、`RUNHW=`）も。最後に、3000個の手続きと約3万段の再帰の大きなプログラムを、1回20秒（`BIG_TIME=`）の
  上限付きで動かす（`BIG=0`で省く）。`-parallel`の試験は、スレッドのない`runpe64`、32ビット、DOS、WebAssemblyでは省く。
  `SYSTEMS="-wasm"`でWebAssembly用（Node.jsと`wasm\run.js`）、さらに`BROWSER=chromium`（`firefox`、`webkit`）で、
  Playwrightを使ってブラウザの中で動かす（`tests\run_browser.js`、`CHROME=`にChromeの場所）。`-wasm -fast`はメッセージだけを比べる

## 自己コンパイル

    selfhost

今の`enfor.exe`で自分のソースをコンパイルして`self\enfor.exe`を作り、それでもう一度コンパイルした
`self\gen3.exe`と1バイトも違わないことを`fc /b`で確かめます。最後にDOS版`dos\enfor.exe`を作ります。

`dos\enfor.exe`はDOSの上で動くコンパイラです（`CWSDPMI.EXE`を`dos`フォルダかPATHに置いてください）。
DOSからも、`-dos`でDOS用、指定なしや`-32`でWindows用のEXEを作れます。4MBのメモリで自分自身をコンパイルできました。
DOSのコマンド行は126文字までなので、`src`フォルダで`..\dos\enfor -dos -o gen2.exe @files.txt`のように一覧を使います。

## コンパイラのビルド

Windowsでは`build.bat`（gfortran）または`build.bat ifx`（oneAPIのコマンドプロンプトで。ifx 2026で確かめた）。
LinuxとmacOSでは`sh build.sh`（gfortran）。
実行時ライブラリの大部分は`lib\*.f90`にあり、enfor自身で翻訳します。変更したときは、次の順に作り直します。

    cd lib
    ..\enfor -32 -library r_num.f90 r_io.f90 r_mem.f90 -o ..\src\m_lib.f90
    ..\enfor -library r_num.f90 r_io.f90 r_mem.f90 ..\src\r_math.f90 -o ..\src\m_lib64.f90
    cd ..
    build

`build.bat`と`selfhost.bat`はnasmを使いません。アセンブラ部分（rt\\*.asm）と`lib\f_intrinsics.f90`、`lib\f_gpu.f90`、`lib\f_par.f90`、`lib\f_metal.f90`を変更したときだけ、nasmと`src\mkrt.f90`で`m_blob.f90`を作り直します。
コマンドは`src/Makefile`の`blob`にあります（AArch64とRISC-VのGNU binutilsとgccも要ります）。nasmの版によって、同じ意味の別の命令が選ばれ、数バイト違うことがあります。

## 使えるもの

- 自由形式、`implicit none`必須、主プログラムとモジュール、内部手続き（モジュール手続きの中も可）
- `use`（`only`、`=>`による改名、`intrinsic`）、`public`、`private`、`protected`、モジュールの再公開
- `integer`(4, 8)、`real`(4, 8)、`complex`(4, 8)、`logical`、固定長の`character`
- `integer(8)`：定数`10000000000_8`、`selected_int_kind(18)`、`int64`。DOループの変数、`select case`、添字にも使える。
  定数式の桁あふれは翻訳時のエラー。`iostat=`や`stat=`の変数は既定の整数に限る
- `complex`：定数`(1.0, -2.0)`、`cmplx(x, y, kind=8)`、`z%re`と`z%im`（F2008、代入や引数、配列`a%re`も可）、四則演算、べき乗、`==`、`/=`。
  組込み：real aimag conjg abs sqrt exp log sin cos tan sinh cosh tanh sum product dot_product matmulなど。
  倍精度の引数で`kind`を省いた`cmplx`は単精度になるので警告する
- `parameter`、`intent`、`save`、`dimension`、定数式（`4*atan(1.0_dp)`など）。定数式には配列も書ける：`2*a`、`a([3,2,1])`、`t(2,:)`、
  `[(i*i, i=1,n)]`、`sum`・`maxval`・`any`・`matmul`・`transpose`・`reshape(..., pad=, order=)`・`pack`・`findloc`など、`sqrt(real(a))`、
  文字列の`trim`・`index`・`//`・比較、定数の成分`q%b%x`。名前付き定数、初期値、成分の既定値、配列の大きさ、`kind`、`case`のどこでも使える
- 派生型：入れ子、配列成分、既定値、構造体構成子（`point(x=1.0)`）、`private`成分、定数、構造体の配列と`a%x`
- allocatable成分：代入は深いコピー、不要になった成分は自動で解放、再帰的な型（`type(tree), allocatable :: child(:)`）も可
- 文字列：連結`//`、部分列`s(2:5)`（左辺も可）、`character(len=*)`、実行時に決まる長さ、
  `character(len=:), allocatable`、文字列を返す関数
- 長さを実行時に決める文字列の配列：`character(len=:), allocatable :: a(:)`（成分、引数、関数の結果も可）、自動配列`character(len=n) :: w(m)`。
  - `allocate (character(len=n) :: a(m))`、`allocate (a, source=b)`、代入`a = b`で、形だけでなく長さも右辺に合わせる
  - 要素の長さが揃わない、または翻訳時に分からない構成子には、長さを書く：`a = [character(len=n) :: a, s]`
  - 配列のポインタ`character(len=:), pointer :: p(:)`は使えない（スカラーは可）
- allocatableなスカラーと成分（`type(node), allocatable :: next`による連結リストなど）
- 引数キーワード`call f(x, tol=1.0e-6)`、`optional`と`present`
- 15次元までの配列：形状明示、大きさ引継ぎ、形状引継ぎ（`a(:)`、`a(0:)`）、allocatable、自動配列
- `allocate`（`source=`、`mold=`、`stat=`、`errmsg=`）、`deallocate`（`stat=`、`errmsg=`）、`move_alloc`、手続き終了時の自動解放
- 自動解放：局所のallocatableは、手続きや`block`をどう抜けても（`return`、`exit`、`cycle`）解放される。成分のallocatableも、
  代入による置き換え、`intent(out)`、関数の一時的な結果も同様。`allocate`したポインタの指す先は、`deallocate`するまで残る
- 配列演算、要素別関数・要素別手続き、`a = b`（allocatableは右辺に合わせて再割付け）
- 部分配列`a(1:n:2, :)`、ベクトル添字`a([3, 1, 2])`（左辺も可）、手続きへの受け渡し
- 配列構成子`[1, 2, (i*i, i=1,n), b(2:3)]`、`[real(dp) :: ...]`、`[point :: ...]`、定数配列の`reshape`、`x(*)`
- 型の拡張：`type, extends(親) :: 子`、抽象型`type, abstract`。継承した成分、親の部分`obj%親`、構造体構成子（親の成分が先）
- 型束縛手続き：`procedure :: 名前 => 実体`、`deferred`、`non_overridable`、`pass(引数)`/`nopass`、`private`、
  `generic`（総称名、`operator`、`assignment(=)`）。呼び出しは実行時の型で決まる
- `class(型)`のスカラー：引数、allocatable、ポインタ、成分。`allocate(子 :: x)`、`source=`、`mold=`、代入（型ごと置き換わる）、
  `move_alloc`。実行時の型に合わせて複製し、解放する
- `class(型)`の配列：形状引継ぎの引数`a(:)`（親の型の配列に、子の型の配列や部分配列も渡せる）、allocatable、ポインタ、成分。
  要素`a(i)%x`、`a(i)%手続き()`、`a%x`、`allocate(子 :: a(n))`、`source=`、`mold=`、代入、`select type`、`associate`。要素の型は全部同じ
- `class(*)`：スカラーと配列。組込み型も含めて何でも渡せ、持てる。`allocate(x, source=値)`、`x = 値`、`move_alloc`、`p => 変数`。
  取り出しは`select type`の`type is (integer)`、`type is (character(len=*))`、`type is (型)`、`class is (型)`
- `submodule (モジュール)`、`submodule (モジュール:親) 名前`：モジュールの引用仕様に`module subroutine`/`module function`を書き、
  本体を別に置く。本体は見出しから書き直す形でも、`module procedure 名前 … end procedure`でもよい。モジュールの`private`な名前も使える
- 終了処理`final`（スカラー用を1つ。`elemental`なら配列の各要素にも働く）
- 構造体や`class`の、スカラーのallocatableを返す関数（代入、引数、`source=`、`associate`で使える）
- `select type`（`type is`、`class is`、`class default`）、`same_type_as`、`extends_type_of`
- ポインタ：`pointer`/`target`、`=>`、`null()`、`nullify`、`associated`、`allocate`/`deallocate`。スカラー、配列、構造体の成分、引数、関数の結果。
  部分配列（`p => a(2, :)`、`p => a%x`）、下限の指定`p(0:) => a`、形の変更`p(1:n, 1:m) => a`、`character(len=:), pointer`。
  成分では、後で定義する型も指せる
- 手続きポインタ：`procedure(引用仕様), pointer :: p`と、成分の`procedure(引用仕様), pointer [, nopass] :: f => null()`。
  `call obj%f(x)`、`y = obj%f(x)`。引用仕様は、同じ有効域の後のほうで宣言してもよい
- 配列を返す関数
- `where`/`elsewhere`：値で選ぶマスク付き配列代入。入れ子、構文名、要素別の定義された代入も可
- `forall`：添字で選ぶマスク付き配列代入。`forall ([integer ::] i = 1:n, j = 1:m, マスク)`、一行形と`end forall`形、構文名。
  代入文だけを書け、1文ずつ、選んだ要素全部について済ませてから次の文に進む
- `import`（F2018）：モジュール手続き、内部手続き、`block`の中で、親の名前の参照を`import, only: a, b`、
  `import, none`、`import, all`で制限
- `block`構文：名前付き可。変数はブロック内だけで有効で、自動配列、allocatable、`use`、型定義も書ける。
  `exit 名前`で`block`、`if`、`select case`からも抜けられる
- `associate`構文：変数の別名（代入も可、配列は下限を引き継ぐ）と式の値。左辺と右辺が別名どうしで重なっていても正しく代入する
- `do concurrent`：`(integer :: i = 1:n, j = 1:m, マスク)`、`local`、`local_init`、`shared`、`default(none)`（F2018）、
  `reduce`（F2023）。繰返しは順番に実行する。中で呼べるのは`pure`手続きだけ
- 総称名：`interface 名前`と`generic :: 名前 => ...`（F2018）。型と同じ名前なら構成子の代わり、組込み関数と同じ名前なら機能の追加になる
- 演算子の定義：`interface operator(+)`、`operator(.名前.)`、代入の定義：`interface assignment(=)`。`use`での取り込みや改名も可
- 手続きを引数に渡す：`abstract interface`と`procedure(f) :: g`、または引用仕様本体。内部手続きも渡せる
- `if`、`select case`、`do`、`do while`、`exit`/`cycle`（構文名つき）、`stop`、`error stop`（`quiet=`も可）
- `pure`/`simple`（F2023）/`elemental`/`recursive`手続き、`result`句（手続きは指定なしでも再帰可能）
- 入出力（配列全体、部分配列、構造体、DO形反復も可）
  - `print`、`write`、`read`：並び指定`*`、文字定数・文字変数の書式、内部ファイル（配列は1要素が1レコード）
  - 書式：`i b o z f e es en d g a l`と`x t tl tr / : p sp ss s bn rn`、文字列、反復`3(...)`、`*(...)`、`f0.3`、`g0`
  - `iostat=`、`iomsg=`、`advance='no'`、`size=`、`rec=`、`pos=`、`is_iostat_end`、`is_iostat_eor`
  - `open`（`newunit=`、`file=`、`status=`、`action=`、`access=`、`form=`、`position=`、`recl=`）、`close`、`inquire`、
    `rewind`、`backspace`、`endfile`、`flush`
  - 順番探査、直接探査、ストリーム。書式付きと書式なし（書式なし順番探査の形式はgfortranと同じ）
  - 書式の定数は翻訳時に検査。`pure`手続きの中では内部ファイルだけが使える
- `bind(c)`と`iso_c_binding`：「Cとの相互利用」を参照
- `iso_fortran_env`の`int32`、`int64`、`real32`、`real64`、`input_unit`、`output_unit`、`error_unit`、`iostat_end`、`iostat_eor`
- `typeof(変数)`、`classof(変数)`（F2023）、属性`rank(n)`（F2023）、`type(integer)`のような組込み型の書き方（F2008）
- `iso_fortran_env`の`integer_kinds`、`real_kinds`、`logical_kinds`、`character_kinds`と`max_rank()`（F2028の草案、15）
- `generic`の付いた手続き（F2028の草案）：「総称手続き」を参照
- `ieee_arithmetic`のうち`ieee_is_nan`と`ieee_is_finite`だけ（`real(4)`と`real(8)`、配列も可）。ビット列を調べるので、`-fast`でも、
  GPU（`real(4)`）でも正しく判定する。ほかの名前を`only`で指定するとエラー。`ieee_exceptions`と`ieee_features`は未対応
- 2進・8進・16進定数：`int(z'FF')`のように`int`、`iand`、`ior`、`ieor`の引数として
- 組込み：abs mod modulo min max sign sqrt sin cos tan asin acos atan atan2 exp log log10
  sinh cosh tanh int nint floor ceiling real dble kind huge tiny epsilon iand ior ieor not
  ishft btest selected_real_kind selected_int_kind len size merge allocated lbound ubound
  sum product maxval minval count any all（`dim`、`mask`可）maxloc minloc
  findloc transfer aint anint command_argument_count is_iostat_end is_iostat_eor
  dot_product matmul transpose reshape spread pack shape norm2
  cmplx aimag conjg
  trim adjustl adjustr index scan verify repeat len_trim achar char iachar ichar new_line present
  （`size`、`count`、`index`など整数を返す関数は`kind=`も可）
  - `dim`、`ncopies`、`kind`、`mask`、`back`には必ずキーワードを付ける。値だけでは何を指すのか読み取れないので、`sum(a, 1)`や`int(x, 8)`はエラーになる
    - `dim=`：`size(a, dim=1)`、`ubound(a, dim=2)`、`sum(a, dim=1)`、`maxloc(a, dim=2)`、`cshift(a, 1, dim=2)`、`spread(a, dim=1, ncopies=3)`
    - `kind=`：`int(x, kind=8)`、`real(i, kind=dp)`、`cmplx(x, y, kind=8)`、`nint(x, kind=8)`、`len(s, kind=8)`、`size(a, kind=8)`
    - `mask=`と`back=`：`sum(a, mask=a > 0)`、`maxloc(a, dim=1, mask=a > 0)`、`index(s, 'b', back=.true.)`
    - 省略できない`mask`には要らない：`count(a > 0)`、`any(a > 0)`、`pack(a, a > 0)`、`merge(x, y, a > 0)`
  - `dim`は変数でもよい（`sum(a, dim=k)`。`sum`から`all`までは3次元まで）
  - `lbound`と`ubound`は、部分配列や式にも使える（下限は1）：`ubound(a(2:5), dim=1)`は4
  サブルーチンcpu_time、move_alloc、get_command_argument
- 追加の組込み手続き（`lib\f_intrinsics.f90`にFortranで書いてあり、使ったものだけがプログラムに入る。全ターゲット共通）
  - 実数：hypot asinh acosh atanh erf erfc erfc_scaled gamma log_gamma bessel_j0 j1 jn y0 y1 yn
    （誤差は約1単位、最大でも2.3単位程度。ベッセル関数は零点の近くでは絶対誤差で約2**(-53)）
  - 度と半回転の三角関数（F2023）：sind cosd tand asind acosd atand atan2d、sinpi cospi tanpi asinpi acospi atanpi atan2pi
    （`atand`と`atanpi`は引数2つも可）。90度の倍数を誤差なく取り除き、約60ビットで計算して最後に1度だけ丸めるので、`sind(30.0d0)`は0.5、
    `cosd(60.0d0)`は0.5、`tand(45.0d0)`は1、`sind(180.0d0)`は0になる。`real(8)`の誤差は0.58単位以下（6万個の乱数を多倍長の値と比べて）。
    定数式にも使える。GPUのループには使えない（CPUで計算する）
  - ビット：shiftl shiftr shifta dshiftl dshiftr maskl maskr merge_bits ibset ibclr ibits ishftc mvbits leadz trailz popcnt
    poppar bge bgt ble blt bit_size
  - 実数の内部表現：exponent fraction scale set_exponent nearest spacing rrspacing digits precision range maxexponent
    minexponent radix
  - 配列（3次元まで）：iall iany iparity parity cshift eoshift reduce（2次元まで） unpack pack（vector付き） norm2（dim付き）
    reshape（pad、order付き） maxloc minloc findloc（dim、mask、back可）
  - その他：dim dprod logical lge lgt lle llt rank storage_size is_contiguous out_of_range selected_char_kind
    compiler_version compiler_options
  - サブルーチン：random_number random_seed random_init system_clock（`integer(4)`は1/1000秒単位、`integer(8)`は1/10000000秒程度。刻みが違うので、プログラムの中では種別をそろえる。`count_rate`だけのときは整数で受ける） get_command date_and_time（Windowsのみ）
  - 乱数はxoroshiro128++。`random_seed()`か`random_init(.false., .false.)`を呼ばなければ毎回同じ列になる
  - 組込み関数の引数はキーワードでも書ける：`mod(a=8, p=3)`

## Cとの相互利用（bind(c)、64ビットのWindows用とLinux用）

DLLの関数は、`bind(c)`付きの引用仕様本体を書いて呼びます。規格にはDLLを指定する方法がないので、コマンド行に並べます。

    enfor -avx2 samples\window.f90 user32.dll gdi32.dll

```fortran
interface
  function MessageBox(owner, text, title, kind) bind(c, name='MessageBoxA') result(r)
    import :: c_ptr, c_char, c_int
    type(c_ptr), value :: owner
    character(kind=c_char), intent(in) :: text(*), title(*)
    integer(c_int), value :: kind
    integer(c_int) :: r
  end function MessageBox
end interface
i = MessageBox(c_null_ptr, 'Hello from Fortran' // c_null_char, 'enfor' // c_null_char, 0)
```

- 翻訳時にDLLの中の名前の表を調べ、どのDLLの関数かを決める。フォルダのない名前は、カレントフォルダ、
  `C:\Windows\System32`の順に探す。`kernel32.dll`と`msvcrt.dll`（Cのライブラリ）は書かなくてよい
- `name=`がなければ、小文字にした手続き名が関数の名前になる。Windowsの関数は大文字を含むので`name=`が必要。
  文字列を扱う関数の多くは、末尾に`A`が付く。違っていれば、似た名前を誤りの説明に示す
- 使っていない引用仕様のDLLは、EXEに入らない
- 例：`samples\window.f90`（窓とコールバック）、`samples\gpu.f90`（VulkanでGPUの情報を表示）、
  `samples\gpu_bench.f90`（GPUとCPUの速さを比べる。`vulkan-1.dll`を指定）
- 引数と結果にできる型：`integer`（4、8）、`real`、`complex`、`bind(c)`付きの型、`type(c_ptr)`、`type(c_funptr)`、
  長さ1の文字（結果は不可）。配列は大きさ引継ぎ`(*)`か形状明示。`value`、`optional`（`value`なしの引数。省略するとNULL）も可
- 長さ1の文字の配列を仮引数とすると、文字列をそのまま渡せる（`bind(c)`以外の手続きでも同じ）。末尾の`c_null_char`は自分で付ける。
  文字はソースのバイト列のまま渡るので、`MessageBoxA`などに日本語を渡すときは、ソースをShift_JISで保存する
- `type, bind(c)`の成分は、Cの構造体と同じ位置に置く
- `iso_c_binding`：種別の定数（`c_int`、`c_long`（4バイト）、`c_long_long`、`c_size_t`、`c_float`、`c_double`、`c_char`など）、
  `c_null_ptr`、`c_null_funptr`、`c_null_char`、`c_new_line`など、`c_loc`、`c_funloc`、`c_associated`、`c_sizeof`、`c_f_pointer`（`lower=`も可）、
  `c_f_procpointer`、`f_c_string`と`c_f_strpointer`（F2023）。
  `integer`は4と8バイトだけなので、`c_short`、`c_int8_t`、`c_bool`などの値は-1（規格の「その種別はない」の意味）で、使うと誤りになる
- `bind(c)`付きの手続きは、Cから呼べる。手続きの名前を、`bind(c)`付きの引用仕様を持つ仮手続きに渡すか、`c_funloc`の結果を渡す。
  手続きの中の内部手続きは不可（主プログラムの内部手続きは可）
- `bind(c)`付きの引用仕様を持つ手続きポインタに`c_f_procpointer`で番地を入れれば、`GetProcAddress`などで得た関数も呼べる
- Cの関数が標準出力に書くときは、その前に`flush(6)`とすると順番が保たれる
- 別のスレッドから呼ばれる手続きは不可（実行時ライブラリが複数のスレッドに対応していない）
- `.obj`や`.lib`の結合、`bind(c)`付きの変数、形状引継ぎ配列の引数（Cの記述子）は未対応

## GPUで計算する（-gpu、64ビットのWindows用、Linux用、macOS用）

    enfor -fast -avx2 -gpu samples\gpu_loops.f90 -o gpu.exe

`-gpu`を付けると、`do concurrent`をGPUでも計算できるようにします。指示行も専用の文もなく、ソースは標準のFortranのままです。

- EXEにはCPU用とGPU用の両方が入る。始まるときに繰返しの数から仕事の量を見積もり、小さければCPUで計算する。
  Vulkanの使えるGPUがなければ、いつもCPUで計算する（追加のソフトウェアもDLLの指定も不要）
- `do concurrent`ごとに、GPUで計算できるか、できなければその行と理由を翻訳時に表示する（できなくても誤りではない）
- 1 MB以上の`allocatable`などの割付けは、GPUがそのまま使える場所に置き、複写しない（CPUとメモリを共有するGPUで、
  `VK_EXT_external_memory_host`が使える場合）。Linuxでは、8 MB以上の割付けに2 MBページを使う（取れなければ通常のページ）。静的な配列、局所配列と小さい配列は、始まる前と後に複写する。
  個別のメモリを持つGPUでも動くが、毎回PCIeを通るので、計算量の多いループでなければ速くならない
- 使えるもの：`real(4)`、`integer(4)`、`integer(8)`、`logical`の変数と配列、それらを成分とする派生型の配列、3つまでの添字、
  `block`や`local`の変数（形の決まった小さい配列も可）、`local_init`、四則、べき乗、比較、`if`、`do`、`do while`、`exit`、`cycle`、
  整数の`select case`、`sqrt`、`sin`、`exp`などの初等関数、`min`、`max`、`mod`、`merge`、ビット演算など、
  スカラーを引数とする自作の`pure`関数（再帰は不可）
- `-fast`を付けると、カーネルの中の`do`で順に足す総和（`s = s + 式`、`s = s - 式`。`s`は`real(4)`のスカラーで、ループの中の
  ほかの場所に現れないもの。`exit`のあるループは除く）を、256項ごとの部分和に分ける。項が多いとき誤差が小さくなり、
  ループの中で変わらない値の読込みをドライバが外に出せるので、速くなることもある。`sum`などの組込み関数は分けない
- `reduce`（`+ * max min iand ior ieor .and. .or. .eqv. .neqv.`、種別4のスカラー8個まで）：反復を組に分けてまとめるので、
  実数の総和は順番に足すより誤差が小さい（結果はCPUと違う）。整数と論理の結果はCPUと同じ。
  配列も使える。上下限が定数の小さい配列（実数は36要素、整数と論理は8要素まで）は、反復ごとに写しを持って同じようにまとめる。
  それより大きい配列や、大きさが実行時に決まる配列（ヒストグラムなど）は、GPUの不可分操作で外の配列に直接加える。
  このときは`h(k) = h(k) + x`、`h(k) = max(h(k), x)`、`h(:, k) = h(:, k) + v`のような、`reduce`と同じ演算の代入だけが使える
  （ほかの使い方をすると、36要素までなら写しを持つ方法に、それ以外はCPUに切り替わる）。実数の和は足す順番が決まらないので、
  最後の桁が実行のたびに変わることがある。整数と論理の結果はCPUと同じ。
  見出しのマスク：反復の初めにその反復の分を調べる。ほかの反復が変える要素を読むマスクは、規格どおりに先に全部を
  調べなければならないので、CPUで計算する
- 配列の演算：`d = x(:, j) - x(:, i)`のような代入と配列式、部分配列、`sum product maxval minval count any all`（`mask`も可、
  `dim`は不可）、`dot_product`、`norm2`、`matmul`、`transpose`、`spread`、`reshape`、配列構成子、`size`。
  大きさが定数で36要素までなら要素ごとに展開し、それ以外はGPUの中のループになる。`cross(a, b)`のように、
  上下限が定数の小さい配列（64要素まで）を引数や結果とする自作の`pure`関数も呼べる
- 重なりのある配列代入：`a(2:n) = a(1:n-1)`や`a(2:n-1) = a(1:n-2) + a(3:n)`のように、ずれが翻訳時に分かる定数なら、
  逆の順で回すか、書き込みを遅らせて、規格どおり右辺を先に読んだ結果にする（遅らせるのは64要素まで）。
  ずれが分からないときや、2次元の両方向のずれは、大きさが定数で1024要素までなら一時配列を使い、それ以外はCPUで計算する
- `where`（`elsewhere`、入れ子、構文名も可）：マスクと代入が、変える変数の同じ要素だけを使うなら、1つのループにまとめる。
  そうでなければマスクを配列に取る（大きさが定数で1024要素まで）。派生型の代入は不可
- 派生型：`type(body_t) :: p`のような局所変数（割付け・ポインタ成分がなく、256語まで）、`p = b(i)`のような代入、構造体構成子、
  成分の初期値。64語までなら、`pure`関数の引数と結果にもできる。型束縛手続きも、`class`の変数を通さず、型が決まっていれば呼べる
- `pure`サブルーチンの呼び出し（再帰は不可）。引数は、種別4のスカラー、上下限が定数の64要素までの配列、64語までの派生型
- 作業用の配列は`block`の中か`local`で宣言する。外の配列の、どの反復でも同じ場所を書き換えるループは、反復どうしが
  邪魔をするのでCPUで計算する
- `integer(8)`：GPUに64ビット整数の機能（`shaderInt64`。`samples\gpu.f90`で分かる）がある場合に使う。なければ実行時にCPUに切り替わる。
  添字にも使えるが、ループ変数、部分配列の上下限、`select case`、大きい配列の`reduce`には使えない
- まだ使えないもの：`real(8)`、`complex`、割付け配列の局所変数、
  定義された代入、省略可能な引数、形状引継ぎの仮引数。これらを含む`do concurrent`はCPUで計算する
- `do concurrent`の外の変数は、どの反復でも使う前に値を入れているものだけが使える（`block`か`local`を勧める）
- 実数の`+ - *`は、`-fast`がなければ、書いた順に1つずつ丸めるので、CPUとビット単位で同じ結果になる（非正規化数を除く。NaN、無限大、-0については次の項）。
  `(a + b) - a`やKahanの総和も、書いたとおりに計算する。`-fast`を付けると、ドライバが順序を変えたり、まとめて丸めたりしてよい
  （`sin`などの初等関数の中だけは、`-fast`でも順序を守らせる）
- NaN、無限大、-0は、`-fast`がなければ、GPUでもCPUと同じように計算し、判定できる（`x /= x`、`x - x == 0`など。`max`と`min`にNaNを渡した
  結果と、NaNの符号は除く）。GPUに`shaderSignedZeroInfNanPreserveFloat32`の機能（`VK_KHR_shader_float_controls`）が必要で、実行時に
  調べる。なければ、保証なしで計算し、`warning: this GPU cannot preserve NaN and infinity`と1度だけ標準エラー出力に表示する。
  このときは、`x - x`や`0 * x`が、`x`がNaNや無限大でも0とみなされることがある
- 対応していると答えても、守らないドライバがある。Windows用のIntelのドライバ（Iris Xe、32.0.101.7095）は、GPUの中で計算した`0 * (1 / 0)`を1に、
  `0 * (3 / 0)`を3に約分し、`0.0 - x`を`-x`に変える（0の符号が違う）。`0 / 0`、`inf - inf`、配列から読んだ値の判定は正しい
- NVIDIAのドライバ（GB10、Linux、Vulkan 1.4.312で確認）は、`y(i) = y(i) + 1`のように配列の要素を何度も書き換えるループを8回ずつ展開し、
  途中の変更を落とす（50回が8回分になる）。これを避けるため、NVIDIAのGPUのときだけ配列に`Coherent`の指定を付ける。スカラー変数に
  足してから最後に配列へ入れるほうが速い
- 同じドライバは、`do l = a, b, step`の`step`が実行時まで決まらず、`l`を整数の変数に足し込むループの翻訳中に止まる（`SIGTRAP`と表示される）。
  整数の足し込みに、値は必ず0だがドライバには分からない数との排他的論理和を挟んで避ける（`x114`。`samples/gpu_loops.f90`の速さは変わらない）
- **`-fast`では、NaNと無限大の判定を保証しない。** GPUでは`x - x`や`0 * x`が0とみなされることがある（警告は出ない）。CPUでも、`-avx2`と
  組み合わせると積と和をまとめて丸めるので、途中で無限大になるはずの値がならないことがある。値を調べるだけなら、`ieee_is_nan`と
  `ieee_is_finite`は`-fast`でも正しい（ただし、NaNになるはずの計算が0に変わっていれば、その0を調べることになる）
- 除算、`sqrt`、初等関数の結果は、CPUの結果と最後の数桁が違うことがある。初等関数は独自のもので、誤差は1〜3 ulp程度（`tan`は14 ulpまで、
  `sin`と`cos`は引数の絶対値が6000くらいまで）。非正規化数は0になることがある。整数の結果は同じ
- 書き方による速さの違いは`samples\gpu_probe.f90`で測れる。GLSLで手書きした版との差は`samples\gpu_compare.f90`で、
  交互に測って比べられる（GPUのクロックは変わるので、別々に測った値どうしは比べられない）。大きさが16バイトの倍数の派生型の配列は、
  16バイトずつまとめて読む（先頭が16バイトの境界にある場合。どちらになるかは実行時に選ぶ）
- 要素が隙間なく並んだ配列だけを使うときは、形状引継ぎの配列でも、添字の計算を簡単にした版で計算する（これも実行時に選ぶ）
- 長い計算は、GPUの時間制限（Windowsは2秒、Linuxのamdgpuも既定で2秒）に掛からないように、自動的に分けて起動する。
  短ければ、繰返しの数が1回の起動の上限（添字1つなら約419万）を超えても、まとめて1度に渡す。速さは実際に測って決め、1回の起動は
  約0.1秒を目標にする。内側に`do`があるループは、初めの1回だけ、短くても16回以上に分ける（数十ミリ秒長くかかることがある）
- 繰返しごとの計算量が違うループでは、2回目からは前回いちばん遅かった部分に合わせて分ける。ただし、軽い繰返しが長く続いた後で
  急に何万倍も重くなるようなループでは、初めの1回に見積もりが外れて、時間制限を超えることがある。そのときGPUはリセットされ、プログラムは`the GPU was reset, the results are lost`と表示して止まる
  （起動の直後には分からないことがあり、遅くとも次の起動か、プログラムの終了のときに分かる。
  それまでに出力した結果は誤っていることがあるので、終了コードが0かどうかを確かめる）。計算全体が1秒を超えそうなら、外側に通常の`do`を置いて、少しずつ計算する
- `-gpu-always`は、仕事の量にかかわらずGPUで計算する（試験用）。`-check`を付けると、すべてCPUで計算して添字などを検査する。
  範囲外の添字はGPUでも検出されないので、まず`-check`で確かめるのがよい

## 複数のコアで計算する（-parallel、64ビットのWindows用とLinux用）

    enfor -parallel -avx2 samples\par_bench.f90 -o par.exe

`-parallel`を付けると、`do concurrent`の繰返しを分けて、CPUの複数のコアで計算します。GPUと違って`real(8)`や`complex(8)`も使えます。

- `do concurrent`ごとに、分けられるか、できなければその行と理由を翻訳時に表示する。できないときは今までどおり1つのコアで計算する
- 分けるのは最初に書いた添字ではなく、最後に書いた添字（いちばん外側の繰返し）。分け方はコアの数によらないので、`reduce`の結果は
  コアの数や実行のたびに変わらない。ただし実数の和と積は、分けて計算してからまとめるので、`-parallel`なしの結果とは最後の数桁が違うことがある
- 使うスレッドの数は論理コアの数。環境変数で変えられる：`set ENFOR_THREADS=4`（Linuxでは`ENFOR_THREADS=4 ./par`）
- `reduce`には`complex`の変数も、配列も書ける（度数分布など）。部分ごとに配列の写しを作って最後にまとめるので、配列が繰返しの数に比べて大きいときは分けない
- 仕事が小さいときは分けない（最初の部分の時間を実際に測って決める）
- `local`と`block`の変数は、スレッドごとに別になる。外側のスカラー変数も、どの反復でも使う前に値を入れていれば使えるが、`local`か`block`を勧める
- 呼び出す手続きの中の`do concurrent`も使える（すでに複数のコアで計算しているときは、分けずに計算する）
- 1つのコアで計算するもの：文字列を使うもの、割付け成分のある型や`class`変数の代入、
  実行時に決まる手続きの呼出し、`final`のある型を使うプログラムの手続きの呼出し
- 手続きの局所変数がスタックの残りの半分より大きいときも、1つのコアで計算する（既定では約500KB。大きい配列は`allocatable`にするか、`-stack`で増やす）
- `-gpu`と一緒に使える。GPUで計算できない`do concurrent`を複数のコアで計算する。`-check`を付けると、すべて1つのコアで検査する

## coarray（64ビットのWindows用、Linux用（x86-64）、macOS用）

    enfor samples\co_heat.f90
    set ENFOR_IMAGES=6
    co_heat

coarrayを1台の機械で学ぶためのものです。速くするためのものではありません。像（image）は1つずつ別のプロセスで、coarrayだけを共有します。
**動くのはいつも1つの像だけ**で、像が待ち合わせる所と、ときどき`[k]`で別の像を参照する前とで、次に動く像をくじで決めます。
同じ種（seed）なら毎回同じ順に動き、種を変えると順番が変わります。`sync all`を忘れたプログラムは、種によって結果が変わります。

- 像の数：`-images n`か、実行時の環境変数`ENFOR_IMAGES`（1〜64）。1なら普通のプログラムとして動く
- 種：環境変数`ENFOR_SEED`（指定がなければ1）。0なら毎回違う種を選び、その値を標準エラー出力に出す。像が誤りで止まったときも、同じ実行を繰り返すための値を出す
- 全部の像が待ったままになると、どの像がどの行で何を待っているかを示して終わる（終了した像も示す）
- **同期の忘れを見つける**：`-check`を付けて翻訳すると、2つの像が同じ要素を使い（少なくとも一方は書込み）、その間に同期がないとき、両方の行を示す。
  計算は最後まで続け、1つでもあれば終了コードは1。その実行の結果がたまたま正しくても、種が違っても見つかる：

      No sync between two accesses to t(6)[3]:
        image 3 writes it in co_wrong.f90:19
        image 4 reads it in co_wrong.f90:16

  - 同じ行の組は1度だけ、20組まで。派生型は成分ごとに区別する。`sync all`、`sync images`、`critical`、イベントの順序を考える
  - 調べないもの：ベクトル添字の部分配列、`target`のcoarrayをポインターで使うとき。coarrayでない仮引数に渡したときは、呼び出した行で使ったものとして調べる。
    実行されなかった行の誤りは見つからない。4の倍数でない長さの文字列は、隣の要素との区別のために一部を見ない
  - coarray 1語（4バイト）ごとに8×(像の数+1)バイトの記録を使う（合わせて4 GBを超えるときは調べない）
- 使えるもの：`real :: t(0:9)[*]`、`codimension[*]`、初期値、数値・論理・文字と、割付け成分・ポインター成分のない派生型、
  `t(i)[k]`、`t(2:5)[k]`、`t[k]`、`p[k]%x`（代入の左辺にも書ける）、`this_image()`、`num_images()`、`sync all`、`sync images`、`sync memory`、`critical`
- イベント：`use, intrinsic :: iso_fortran_env, only: event_type`として`type(event_type) :: e[*]`、`event post (e[k])`、
  `event wait (e)`、`event wait (e, until_count=n)`、`call event_query(e, count)`。`post`は待たずに先へ進み、値が要る像だけが`wait`で待つ。
  `post`の前にした仕事は、それを受け取った`wait`のあとでは済んでいる。`event_query`は数を調べるだけで、順序を作らない。
  見本`samples\co_event.f90`は、`co_heat.f90`のループから`sync all`をなくしたもの
- **アトミック（`atomic_add`など）と`notify`（Fortran 2023）は入れていない。** どちらも区間（segment）の順序を作らないので、ほかのデータが届いたことの保証にはならない。
  この版は、いつ何が届いているかを学び、`-check`で確かめるためのものなので、順序を作る`sync`、`critical`、イベントに絞った。
  合計や最大値には`co_sum`などを使う
- 集団操作：`co_sum(a)`、`co_max(a)`、`co_min(a)`（`result_image=`も使える）、`co_broadcast(a, source_image)`。スカラーと3次元までの配列。
  `co_max`と`co_min`は整数と実数、`co_sum`は複素数も、`co_broadcast`は論理と文字（1次元まで）も。加える順番は種で決まるので、
  実数の和は、種によって最後の桁が変わることがある。規格どおり、集団操作は同期ではない（`-check`でも`sync`の代わりとは見なさない）
- 置ける場所：主プログラム、モジュール、手続き（`save`か初期値が必要）
- 割付けcoarray：`real, allocatable :: t(:)[:]`、`allocate(t(0:n+1)[*])`、`allocate(t(n)[*], source=0.0)`（`source=`はスカラーだけ）、`deallocate(t)`、`allocated(t)`。
  割付けと解放は全部の像が一緒に行い、`sync all`を兼ねる。上下限が像ごとに違うと、行を示して止まる。代入で大きさは変わらない。手続きの中では`save`が必要。
  1つの像の割付けcoarrayは合わせて256 MBまで（像が多いときと、`-check`で像が10以上のときは、もっと少ない）。環境変数`ENFOR_MEMORY`（MB）で変えられる
- 引数のcoarray：`real, intent(inout) :: t(0:)[*]`、`t(n)[*]`、`s[*]`。実引数は自分の像のcoarray（全体、要素、形状引継ぎなら部分配列も）。
  `-check`では、手続きの中で使った行を示す。`allocatable`、`optional`、`value`の引数はまだない
- 像の並び：`[2,*]`、`[0:*]`、`[0:1,-1:*]`、割付けでは`t(:)[:,:]`と`allocate(t(n)[p,*])`、引数では`t(:)[p,*]`（7次元まで。割付けでないものの範囲は定数）。
  `this_image(t)`、`this_image(t, dim=1)`、`image_index(t, [i,j])`（そのような像がなければ0）、`lcobound`、`ucobound`。
  範囲の外の添字は、行を示して止まる。見本`samples\co_plate.f90`は、正方形の板を像の長方形に分けて温度を計算する
- まだないもの：`co_reduce`、`stat=`、チーム、`lock`、`do concurrent`の中の`[k]`
- 像の1つが0以外の終了コードで終わると、ほかの像も止める（`stop 1`も同じ）
- 標準入力は像1だけで読むこと（検査はしない）
- `-mac`では、`do concurrent`のあるプログラムを`-gpu`と一緒には翻訳できない（プロセスを分けたあとのMetalは使えないおそれがあるため）
- ほかの出力先（`-arm64`、`-riscv64`、`-wasm`など）では像は1つだけで、翻訳時に警告する。32ビットとDOSでは使えない
- 実現方法：`lib\f_coarray.f90`。coarrayは自分の部分を指すポインター配列になり、もう1つ、像の番号を最後の次元に持つ配列を使って`[k]`を読む

## Linux用（-linux、x86-64のみ）

    enfor -linux samples/hello.f90 -o hello
    ./hello

- Cの関数も`-gpu`も使わなければ、できるのは、ほかのライブラリを何も使わない（libcも不要な）静的なELFの実行ファイル1個。どのディストリビューションでも、入れてある
  ライブラリの版に関係なく動く。使うのはLinuxのシステムコールだけ
- どのコンパイラからでも作れる。Windows上で作ったファイルは、Linuxへ写してから`chmod +x hello`とする。Linux上のコンパイラは実行できる形で書き出す
- 使える機能と計算結果は、64ビットWindows用と同じ。`-parallel`、`-avx2`、`-fast`、`-check`も使える
- 行の終わりはLF。CR LFのファイルも読める
- スタックは`-stack`の大きさ（既定1024KB）を自分で確保するので、`ulimit -s`は関係しない
- `date_and_time`の時差は、環境変数`TZ`か`/etc/localtime`から求める
- Cのライブラリの関数を、`bind(c)`の`interface`で呼び出せる。libcとlibmはいつも探す。ほかのライブラリは名前を版まで書く：
  `enfor -linux prog.f90 libz.so.1`（探すのは今のフォルダー、`/lib/x86_64-linux-gnu`、`/usr/lib64`など。`./libmy.so`のようにパスも書ける）。
  関数がライブラリにあるかどうかは、読める範囲で翻訳時に確かめる。今のフォルダーのライブラリは、実行時に実行ファイルと同じフォルダーから探す
- その場合と`-gpu`の場合は、glibcを使う動的リンクの実行ファイルになる（muslのディストリビューション（Alpineなど）では動かない）
- `c_long`は8バイト（Windowsでは4バイト）。`c_long_double`は使えない。構造体と複素数の値渡し、Cからの呼び戻しも使える
- `-gpu`は、実行時に`libvulkan.so.1`とGPUのドライバを読む。なければCPUで計算する。GPUの情報は`samples/gpu_linux.f90`で見られる。
  GPUが2つ以上あるときは、Vulkanが最初に挙げるもの（CPUで模倣するものは除く）を使う
- 例：`samples/libc.f90`（文字列、値渡し、`qsort`からの呼び戻し）、`samples/gpu_bench.f90`（`libvulkan.so.1`を指定）
- `build.sh`でコンパイラを作り、`selfhost.sh`で自己コンパイルを確かめられる
- Windows用のEXEは、64ビットのwineでも動く。`-gpu`は、wineを通してLinuxのVulkanドライバを使う

## ARM 64ビットのLinux用（-arm64）

    enfor -arm64 samples/hello.f90 -o hello
    ./hello

AArch64のLinux（Raspberry Pi 4以降の64ビットOS、NVIDIA DGX Sparkなど）で動く実行ファイルを作ります。

- 使える機能と計算結果は`-linux`と同じ。`-parallel`、`-gpu`、`-fast`、`-check`も使える。`-avx2`は使えない
- `-linux`と同じく、Cの関数も`-gpu`も使わなければ、ほかのライブラリを何も使わない静的な実行ファイルになる
- どのコンパイラからでも作れる。Linux上とmacOS上のコンパイラは実行できる形で書き出す。Windowsで作ったファイルは、写してから`chmod +x hello`とする
- ARMの上で動くコンパイラは、指定なしで`-arm64`になる（x86-64のLinux用は`-linux`、Windows用は`-win`）
- 複数の要素の同時計算には、NEONの128ビットの命令を使う。特別な命令の拡張は使わないので、どのAArch64のCPUでも動く
- メモリーのページが4 KB、16 KB（Raspberry Pi 5など）、64 KBのどれでも動くように、コードとデータを分けて置く
- Cの関数の呼び方はAArch64の規則に従う。構造体の値渡しと呼び戻しも使える。引数は、整数8個と実数8個までレジスタで、残りはスタックで渡す
- `-gpu`は`-linux`と同じくVulkanを使う。専用の対応は要らず、CPUとメモリーを共有するGPUでは配列を複写しない

しくみ：`-wasm`と同じく、x64のLinux用に最適化まで済ませたコードを`src\m_arm64.f90`がAArch64に翻訳する。x64のレジスタ1個に
AArch64のレジスタ1個を決めてあり、ほとんどの命令は1個か2個の命令になる。比較の結果（フラグ）もほぼそのまま使える。スタックは
`sp`ではなく`x28`で指し、フレームの形はx64と同じ。違うのは、桁上がりの意味、0での割り算（AArch64は止まらないので、割る前に調べる）、
実数を整数に直すときのあふれ（x64の結果に合わせる）、複数のコアから見えるメモリーの変化の順序（スレッドが待ち合わせる命令の前後に
障壁を置く）など。計算の中身は同じなので、結果は最後の桁まで同じになる

試験：`tests/run_arm64.sh`（x86-64のLinuxの上で、全部の試験の出力をLinux版と比べる。AArch64のプログラムは`qemu-aarch64-static`で動かす）、
`ARM=1 python3 tests/valid.py`。NVIDIA GB10（DGX Sparkと同じCPUとGPU、Linux 7.0）で、86本の試験を5通りの指定で動かし、x86-64版と
同じ結果になることを確かめた（`-parallel`は5回ずつ）。
Raspberry Pi 500（ページは16 KB、Linux 6.12）でも同じ試験が全部一致し、内蔵のGPU（V3D 7.1、Mesa）で`-gpu`も動く

Raspberry Pi 500での`samples/gpu_loops.f90`の最良値（ミリ秒、`-fast`）。どの項目も`-parallel`（4コア）がGPUより速い：

| | `-parallel` | `-gpu` |
|---|---|---|
| Mandelbrot | 338 | 448 |
| 重力 | 3591 | 4434 |
| `y + a * x` | 31 | 147 |
| `sin * exp` | 100 | 201 |
| 二乗和、最大、最小、個数 | 35 | 72 |
| 円の中の点 | 126 | 259 |

## macOS用（-mac）

    enfor -mac samples/hello.f90 -o hello
    ./hello

Appleシリコン（M1以降）のMacで動く実行ファイルを作ります。Xcodeもリンカも`codesign`も使わず、簡易（ad-hoc）署名まで翻訳器が付けます。

- どのコンパイラからでも作れる。Linux上とmacOS上のコンパイラは実行できる形で書き出す。Windowsで作ったファイルは、写してから`chmod +x hello`とする
- 計算結果は`-linux`と同じ。`-parallel`、`-check`、`-fast`、`-O0`も使える。`-gpu`はMetalを使う（後の「MacのGPU」）。`-avx2`は使えない
- 同じ名前のファイルを別の内容で上書きすると、macOSが前の署名を覚えていて`Killed: 9`になることがある。そのときは消してから作り直す
- Cの関数（`bind(c)`）は、標準のもの（`libSystem`）ならそのまま呼べる。ほかのライブラリは、`enfor -mac p.f90 Accelerate.framework`や
  `libfoo.dylib`のように並べる。システムのライブラリはファイルとしては存在しないので、名前の間違いは翻訳のときにはわからず、
  起動したときに`Symbol not found`になる
- `printf`のような引数の数が決まっていないCの関数は、macOSでは引数の渡し方が違うので呼べない。引数が9個以上あって、8個を超えた
  ものに4バイト以下の型があるCの関数も、まだ正しく呼べない

しくみ：`-arm64`と同じ翻訳で、違いは置き場所とOSの呼び方。macOSのプログラムは4 GBより上に置かれ、起動のたびに位置がずれるので、
番地はすべて`adrp`と`add`（命令からの距離）で作る。データの中の番地は、macOSの起動部がずれを足す。型の表にある手続きの番地は
4バイトのままにして、呼び出す直前に直す。番地を番地と気づかずに扱う命令があれば、翻訳のときに誤りになる。
OSは、番号が保証されていないシステムコールではなく、Appleが勧める`libSystem`の関数で呼ぶ。`rt\mac64.s`と`rt\mac64.c`がLinuxの
システムコールと同じ形で受け、`libSystem`の関数に直す。スレッドも`pthread_create`で作る。待ち合わせの関数はmacOS 14.4からあり、
それより前では、眠らずに順番を譲りながら待つ

試験：`TARGET=mac tests/run_arm64.sh`（Linuxの上で、`tests/macload.c`がMach-Oを位置をずらして読み込み、`libSystem`の代わりをする）。
Macの上では`tests/compare_mac.sh`。
M4のMac mini（macOS 27.3.1）で、92本の試験が`-parallel`なし、`-parallel`、`-parallel -fast`のどれでもLinux版と一致し、自己翻訳も一致する
ことを確かめた。その上で`-linux`を指定して作ったコンパイラも、Linux上で作ったものと1バイトも違わない

M4（高性能4コアと高効率6コア）での`samples/par_bench.f90`（ミリ秒、`-fast`）：

| | 1コア | `-parallel` | 倍 |
|---|---:|---:|---:|
| マンデルブロ集合 | 414 | 79 | 5.3 |
| 重力 | 100 | 22 | 4.6 |
| 円周率の和 | 15.5 | 2.9 | 5.4 |
| sinとcos | 100 | 17 | 6.0 |
| 度数分布 | 196 | 38 | 5.1 |
| 行列の積 | 80 | 22 | 3.6 |

## RISC-V 64ビットのLinux用（-riscv64）

    enfor -riscv64 samples/hello.f90 -o hello
    ./hello

RISC-VのLinux（RV64GC、つまり一般のディストリビューションが動く64ビットの機械）で動く実行ファイルを作ります。

- 使える機能と計算結果は`-linux`と同じ。`-parallel`、`-check`、`-O0`も使える。`-avx2`は使えない
- 複数の要素の同時計算はしない。RV64GCにはベクトルの命令がないので、1要素ずつ計算する（ベクトル拡張Vにはまだ対応していない）。
  `-fast`は受け付けるが、そのため効果はない
- Cの関数も使わなければ、ほかのライブラリを何も使わない静的な実行ファイルになる
- RISC-Vの上で動くコンパイラは、指定なしで`-riscv64`になる
- Cの関数の呼び方はLP64Dの規則に従う。構造体の値渡しと呼び戻しも使える
- `-gpu`はVulkanを使うコードを作るが、RISC-Vの機械では試していない
- 32ビットのRISC-VとOSのないマイコンは「OSのないRISC-V 32ビット」を参照

しくみ：`-arm64`と同じく、x64のLinux用に最適化まで済ませたコードを`src\m_riscv64.f90`が翻訳する。レジスタの対応とスタックの形も同じ考え方。
RISC-Vに特有なのは次の点。

- フラグがないので、比較したい2つの数をレジスタに残しておき、分岐の命令で直接比べる
- 4バイトの計算の結果は、x64では上位を0で、RISC-Vでは符号で埋める。上位が必要になる場所だけを調べて、そこで直す
- 条件分岐は4 KBしか届かないので、届かないものだけを長い形にして、翻訳し直す
- 0で割っても止まらないので、割る前に調べる。実数を整数に直すときのあふれは、x64の結果に合わせる
- `real(4)`は、64ビットのレジスタの上位を1で埋めておく決まりがある。ビットの演算の後だけ、埋め直す

試験：`TARGET=riscv64 tests/run_arm64.sh`と`ARM=riscv64 python3 tests/valid.py`。x86-64のLinuxの上で、エミュレータ（`qemu-riscv64-static`）を使って
x86-64版と同じ結果になることを確かめた。エミュレータの中でコンパイラ自身を翻訳した結果も、1バイトも違わない。**実機ではまだ試していない**


## OSのないRISC-V 32ビット（-riscv32、-esp32p4）

    enfor -riscv32 samples/bare.f90 -o bare
    qemu-system-riscv32 -M virt -bios none -nographic -kernel bare -append "引数1 引数2"

    enfor -esp32p4 samples/bare.f90 -o bare
    python tools/p4run.py bare

OSもBIOSもライブラリも使わず、電源投入直後のプロセッサ（RV32IMAFC）で直接動くプログラムを作ります。起動、シリアル入出力、メモリーの確保、時計、
エラー処理は`rt/bare32.c`にあり、プログラムに含まれます。

- 結果はほかの対象とまったく同じ。`real(4)`は機械の命令で、`real(8)`と`integer(8)`の乗除は`rt/soft64.c`で計算する（そのぶん`real(8)`は遅い）
- `print`、`read`はシリアル。入力はその場で表示し、Backspaceで1字消せる。Ctrl-Dで入力の終わり
- ファイルはメモリーの中に作られ（32個まで）、プログラムが終わると消える
- 零除算、不正な番地、スタックのあふれは、ほかの対象と同じ文で報告する。終了コードはQEMUと`p4run.py`の終了コードになる
- C関数、`-gpu`、`-avx2`は使えない。`-parallel`は`-app`のときだけ使える

`-riscv32`：QEMU（8.2で確認）の計算機`virt`。メモリーは`-m 512`のように指定する（指定なしは128 MB）。QEMUの画面はCtrl-A xで終わる。

`-esp32p4`：EspressifのESP32-P4（M5Stack CoreP4Xなど）。

- プログラムと64 KBのスタックは内蔵メモリー（384 KB）に置く。`allocate`はまず内蔵の残り、足りなければ外付けのPSRAM（32 MB）を使う
- 64 KBを超える静的な変数と、`-stack`で64 KBより大きくしたスタックはPSRAMに置く
- PSRAMは起動時に`rt/psram.c`が始動する（チップの版3.1以降）。200 MHzで見本を読み返し、データと合図の遅れを合わせる。だめなら100、50、20 MHzと下げ、それでも動かなければ、その旨を表示して内蔵メモリーだけで続ける。`samples/memory.f90`が試験
- `samples/corep4x.f90`はCoreP4Xの画面（480×480）をレジスタだけで動かすモジュール。`peek`と`poke`で装置に触るので、I2C、DSI、DMAまでFortranだけで書いてある。`samples/screen.f90`と、指で円を動かす`samples/touch.f90`が使用例、`samples/screen_test.f90`が段階ごとの試験。実機で動くことを確かめた。`screen_show`のあとは、DMAが毎秒62回、自動で画面に送り続ける。`touches`は指の数と位置を返す
- `samples/interrupts.f90`は割り込みのモジュール。`call on_timer(手続き, マイクロ秒)`で一定の間隔ごとに、`call on_pin(手続き, 端子, FALLING)`で端子の変化のたびに、Fortranの手続きが呼ばれる。呼ばれる側は短くし、入出力、`allocate`、`transfer`、配列を返す関数は使わない（本体がメモリーを確保している途中かもしれない）。両方で使う変数は`interrupts_off`と`interrupts_on`で守り、待つループでは`current(変数)`で読む。`samples/interrupt_test.f90`が試験、`samples/ripples.f90`が画面とタッチを使う例。実機で動くことを確かめた
- `samples/tasks.f90`はタスクのモジュール。`id = start_task(手続き)`で手続きが別のタスクになり、タイマーで切り替えながら同時に進む（10ミリ秒ずつ。待っていたタスクは1ミリ秒以内に始まる）。`sleep_ms`、`wait_for_task`、`semaphore`型の`wait`と`post`（`post`は割り込みからも呼べる）。スタックはタスクごとに16 KB、`stack=`で変えられる。主プログラムが終われば全部終わる
- タスクの中では`allocate`も文字列も入出力もそのまま使える。切り替えるのは利用者のコードを実行しているときだけで、ライブラリの中や入出力文の途中では待つ。そのかわり、大きい`matmul`やキーボードの`read`の間は、ほかのタスクも待つ。`samples/tasks_test.f90`が試験、`samples/windows.f90`が画面を4つに分けて使う例。実機で動くことを確かめた
- 内蔵メモリーに入り切らないプログラムは、翻訳器が自動で、利用者のコードだけをPSRAMに置く（ライブラリは内蔵のまま）。その部分は、起動してPSRAMが動いてから`tools/p4run.py`が送る（新しい`p4run.py`が必要）
- `samples/shell.f90`は小さいOS。命令でプログラムをタスクとして始め、`ps`で一覧と負荷を見て、`kill`で止める。画面の上半分は2つの窓、下半分は60桁15行の文字。文字、窓、待たないキー入力は`samples/console.f90`。実機で動くことを確かめた
  - 打った文字は1文字ずつ届き、CoreP4Xの画面にも出る（新しい`tools/p4run.py`が必要）。左右の矢印、Home、End、Delete、ctrl-U（全部消す）で直せて、上下の矢印で前の命令を呼び出せる
- `samples/sdcard.f90`はmicroSDカードのFAT32を読み書きするモジュール。長いファイル名、サブディレクトリ、CRCの検査と読み直しに対応。英数字以外の名前は`?`になる。`copy_from_card`でメモリーに写せば、普通の`open`と`read`で使える
  - 書き込みは`save_card_file`、`delete_card_file`、`make_directory`。新しい内容を空いた所に書いて読み返し、そのあとで目録を書き換えるので、途中で電源が切れても古いファイルか新しいファイルのどちらかが残る。日付は、時計がないのでいつも同じ
  - `samples/card_test.f90`が読み出しの試験（書き込みはしない）。実機で読めることを確かめた（SPI 20 MHz、0.84 MB/s）。書き込みは`fsck.vfat`との照合と、実機で確かめた
  - シェルでは`ls`、`cd`、`cat`、`cp`、`rm`、`mkdir`、`card`
- `-app`：シェルがカードから読み込んでタスクとして動かすプログラム。`enfor -app -o stars.app samples/app.f90 samples/stars.f90`のように作り、カードに写して、シェルで`stars`と打つ（いまのディレクトリ、`/bin`、ルートの順に探す）。後ろに書いたものは`get_command_argument`で読める
  - プログラムごとに2 MBの専用のメモリーを持つ。ゼロ除算、不正な番地、スタックのあふれでも、そのプログラムだけが終わる。`kill`すればメモリーも全部戻る（ただし、ほかのメモリーへの書き込みを防ぐ仕組みはない）
  - `write`はシェルの画面に出る。`open`でカードのファイルを読み書きできる。中身はメモリーで扱い、`close`かプログラムの終わりにカードへ保存する（`kill`したときと、不正な番地などで止まったときは保存しない）。`read(*,*)`は、次に打たれた行を受け取る（`write(..., advance='no')`の文がプロンプトになる）。その間にシェルの命令を打つときは、頭に`!`を付ける
  - ESP32-P4の2つ目のコアも使う。シェルと入出力は1つ目のコア、`-app`のプログラムは空いているほうで動く（`ps`の`core`の列）。同時に3つ以上なら10ミリ秒ずつ交代する。割り当ては`samples/tasks.f90`の`second_core`、コア2の側は`rt/bare32.c`。`samples/speed.f90`で効果を測れる。実機で動くことを確かめた。古い`enfor`で作った`.app`は1つ目のコアだけで動く
  - `-app -parallel`：1つのプログラムの`do concurrent`を、2つのコアで手分けする（「複数のコアで計算する」を参照）。2本目のスレッドは`ps`に`and 4`のように出る。もう片方のコアがほかの仕事中なら、来られるぶんだけ手伝う。`stop`、`cont`、`kill`は2本まとめて効く。手続きの局所変数が64 KBほどより大きいときは分けない。`samples/both.f90`が、普通のループと時間を比べる例。実機で1.94〜2.00倍（8枚の合計7.93秒が4.01秒）
  - 窓、指、待ち時間は`samples/app.f90`。使用例は`samples/stars.f90`、`samples/wc.f90`、`samples/guess.f90`（キーボード）、`samples/note.f90`（打った行をファイルに保存）、`samples/zeta_window.f90`（ζ(1/2+it)の軌跡）。読み込む側は`samples/apps.f90`。実機で動くことを確かめた
- `tools/p4run.py`がUSB Serial/JTAG経由でメモリーに読み込んで始める（`pip install esptool`が必要）。フラッシュには何も書かないので、リセットすれば元に戻る
- `tools/p4flash.py`はプログラムをフラッシュに書き込み、電源を入れるだけで始まるようにする。`python tools/p4flash.py bare/shell`は、まず今の中身を全部`flash-番号.bin`に保存し、確認してから書く。
  元に戻すのは`python tools/p4flash.py -restore flash-番号.bin`。動いているシェルにPCから命令を打つのは`python tools/p4run.py -connect`（リセットしない）
  - ROMが2000hから内蔵メモリーの部分を読み込み、PSRAMに置く部分はプログラムが自分でフラッシュから読む（`rt/psram.c`の`read_flash`）。電源を入れた直後は40 MHzで動いているので、電圧を上げてから400 MHzにする（`full_speed`）。それからPSRAMを準備する。実機で、電源を入れるだけで始まることを確かめた
  - シェルは始まるとき、カードの`/startup.txt`にある命令を1行ずつ実行する。PCをつながずに使うときに便利
- 日付の時計はなく、`date_and_time`は1970年からの経過になる
- CoreP4X（ESP32-P4 v3.2）で動くことを確かめた。PSRAMも32 MBすべて使え、`samples/memory.f90`は書き込み48 MB/s、読み出し43 MB/s、誤りなし（200 MHz。64バイトごとに触るだけなら読み出し150 MB/sほど）

`-rv32linux`：RISC-V 32ビット（RV32IMA）のLinux用の実行ファイルを出力する。Cライブラリは使わない。

- 浮動小数点の命令を使わない。Linuxのカーネルは、単精度（F）だけで倍精度（D）のないCPUでは、Fもないものとして扱うため（ESP32-S31など）。
  `real(4)`も`real(8)`もソフトウェアで計算し、結果はほかのターゲットと同じ。圧縮命令（C）も使わない
- しくみ：翻訳は`-riscv32`と同じ`src\m_riscv32.f90`。`real(4)`のレジスタはメモリーに置き（`soft_real`）、計算とシステムコールは`rt/lin32.c`が受け持つ
- メモリーは80000000hより下だけを使う。ファイルは2 GBまで
- `-parallel`、`-gpu`、Cの関数の呼び出し、tracebackはまだない
- 実機：Metalio E-Ink4 Plus（ESP32-S31）に入れたLinux 6.18（esp32s31-ink-linux）で、簡単なプログラムが動くことを確かめた。
  `python tools/linrun.py COM9 プログラム`が、シリアルのシェルを通して`/tmp`に送り、照合してから実行する（`pip install pyserial`が必要）
- 試験：`tests/run_rv32linux.sh`（`qemu-riscv32`が必要）

`-esp32s31`：EspressifのESP32-S31（Metalio E-Ink4 Plusなど）。実機（E-Ink4 Plus）で、入出力、単精度の浮動小数点の命令、320 MHz、外部メモリー、2つのコア、電子ペーパーの表示まで確かめた（模擬実行は`tests/s31sim.py`と`tests/s31paper.py`）。

- 内蔵メモリー：スタックは64 KB、プログラムと静的な変数は合わせて356 KBまで、`allocate`はその後ろの2F07A000hまで
- 外部メモリー（PSRAM、16 MBか32 MB、50000000hから。E-Ink4 Plusは32 MB）：起動のときに動かす。200 MHzで読み取りの時刻を調べ、だめなら100、50、20 MHzにする。
  内蔵メモリーに入らない`allocate`、合わせて64 KBを超える静的な配列、`-stack`で64 KBより大きくしたスタックは、自動的にここに置く。
  プログラム本体は内蔵メモリーに置く。動かないときは、必要なプログラムなら止まり、そうでなければ知らせて続ける。`samples\psram_s31.f90`で大きさと速さがわかる
- `-parallel`：`do concurrent`を2つのコアで手分けする。2つ目のコアは最初に必要になったときに動き出し、あとは仕事を待つ。スタックは64 KBで、
  45 KBを超えるローカル変数のある手続きの中の繰返しは1つのコアで計算する。例は`samples\two_s31.f90`
- 電子ペーパー（E-Ink4 Plus、684×1216、16階調）：`samples\eink4.f90`のモジュール`eink4`を使う。`paper_start`、`paper_text`、`paper_show`。
  信号も電源の手順もFortranで書いてあり、ライブラリは使わない。16の階調は、白・黒・白へ動かす回数の組み合わせを実機の写真から選んだもの（表は`light`と`PUSHES`。1台で測った値なので、ほかの個体では少し違うかもしれない）。写真のように滑らかな絵は、明るさ（実数、0〜1）を`paper_gray`で16階調に直す（誤差拡散。例は`samples\photo.f90`）。例は`samples\paper.f90`：
  `enfor -esp32s31 -parallel -o paper samples\eink4.f90 samples\paper.f90`
- フロントライト（E-Ink4 Plus）：同じモジュールの`paper_light(明るさ, 暖かさ, ok)`。どちらも0〜100で、暖かさ50で寒色と暖色を等しく混ぜる。明るさ0で消灯。
  点灯は専用の回路（PWM）が続けるので、呼ぶのは変えるときだけでよい。メーカーの設定にならい、各色の点灯時間は最大10 %に抑えてある。例は`samples\light.f90`。
- 速い書き換え（E-Ink4 Plus）：`paper_fast(画像, x1, y1, x2, y2, ok)`は、指定した範囲で変わった画素だけを白か黒へ動かす（8以上が白）。先に一度`paper_show`で全体を出しておく。何度も続けるときは`paper_power(.true., ok)`で高い電圧を入れたままにし、終わったら必ず`.false.`で切る。速い分だけ前の模様がうっすら残る。残像と電圧の片寄りは次の`paper_show`が消す。例は`samples\fast.f90`。
- タッチ（E-Ink4 Plus）：`paper_start`のあと`paper_touch_start(ok)`を一度呼び、`paper_touch(x, y, 押している, 印)`を繰り返す。印は画面の下の3つで、左から1、2、3（0は無し）。例は指で描く`samples\draw.f90`。
- 階調の実験（E-Ink4 Plus）：`paper_drive(画像, 波形, ok)`は、画素の番号ごとに自由な駆動の列（1は白へ、-1は黒へ、0は休み）を与える。白と黒の回数が等しくない列は断る。例は測定用チャートの`samples\tones.f90`。
- `print`、`read`、時計、メモリー、エラーの報告が使える。割り込み、SDカード、`-app`、フラッシュへの書き込みはまだない
- 起動のとき、動作周波数を320 MHzに上げる（電圧と手順はESP-IDFと同じ）。うまくいかなければ元のまま
- `python tools/p4run.py プログラム`で読み込む（esptool 5.4以降）。フラッシュには何も書かない

しくみ：WebAssemblyと同じ実行時ライブラリを使ったx64のコードを`src\m_riscv32.f90`が翻訳する。その前に`src\m_tidy.f90`が、スタックへの退避や余分な複写をレジスタに置き換えて短くする。
64ビットのレジスタは、下位32ビットだけを機械のレジスタに置く。上位は、必要になる場所を調べて、下位からわからないときだけメモリーに置く。
番地は32ビットなので、普通の配列計算では上位はほとんど出てこない。

試験：`tests/run_bare.sh`と`ARM=riscv32 python3 tests/valid.py`（QEMU、x86-64のLinuxと照合）。

## WebAssembly用（-wasm）

    enfor -wasm samples\hello.f90
    node wasm\run.js samples\hello.wasm

- できるのは、ブラウザやNode.jsで動く`.wasm`のファイル1個。どのコンパイラからでも作れる
- **`wasm\enfor.html`**：コンパイラごと1つのファイルに入ったページ。ブラウザで開くだけで（サーバーもネットワークも不要）、
  Fortranのプログラムを編集、翻訳、実行できる。プログラムが書いた画像（`.pgm`、`.ppm`）も表示する。Windows用、Linux用、DOS用の実行ファイルも保存できる
- 使える機能と計算結果は64ビット版と同じ（ビット単位で一致）。`-check`、`-O0`、`-fast`、`-stack`（4000KBまで）も使える
- `-gpu`も使える（「ブラウザのGPU」を参照）
- 使えないもの：`-avx2`、`-parallel`、Cの関数の呼び出し（`bind(c)`。翻訳時の誤りになる）
- メモリは4GBまで。番地と語の大きさはx64と同じ（ポインタは8バイト）
- 実行時の誤りの扱いと終了コードも同じ。呼び出しの経過（traceback）も示す（「実行時エラーの場所」を参照）。
  `-notraceback`と`-fast`（`-check`なし）では表を入れないので、スタックの不足と不正なメモリ参照は区別できず、1つのメッセージになる。
  0番地に近い番地の参照は検出されない（空のポインタは`-check`で検査する）
- 必要な機能は、128ビットのSIMD、`memory.copy`、複数の値を返す関数、BigIntとの変換。どれも今の主なブラウザにある
- 速さは、SIMDの効く計算やスタックを多く使う計算で、x64版の1〜3.3倍の時間（Node.js 22で測定）

しくみ：x64のLinux用に最適化まで済ませたコードを、`src\m_wasm.f90`がWebAssemblyに翻訳する。レジスタは局所変数、SSE2の命令は128ビットのSIMDに、
ジャンプは`goto`のない言語なので必ず`block`と`loop`に直せる。実行時ライブラリも同じ方法で翻訳される。プログラムが外に頼むのは
Linuxのシステムコールと同じ形の呼び出し1つだけで、`wasm\host.js`が答える（ファイルは、Node.jsでは本物、ブラウザではメモリの中）。

### ブラウザのGPU（-wasm -gpu）

    enfor -wasm -gpu prog.f90

- `do concurrent`を、ブラウザのWebGPUでも計算できるようにする。使えるもの、使えないもの、CPUとの選び方は、Vulkanを使う`-gpu`と同じ。
  加えて`integer(8)`も使えない（WebGPUにないので）
- しくみ：`m_gpu`と`m_kernel`が作るSPIR-Vを、`src\m_wgsl.f90`がWebGPUの言語WGSLの文章に直す。起動は`lib\f_webgpu.f90`と`wasm\webgpu.js`
- WebGPUには「計算の順序を変えるな」という指定がない。そこで、順序を守るべき`+ - * /`の結果には、実行時にいつも0である数との排他的論理和を取り、
  ブラウザやドライバが式を変形できないようにする。`-fast`を付ければ、初等関数の中以外ではこれをしない。
  約束できるのはここまでで、NaN、無限大、-0、非正規化数の扱いはブラウザとGPUによる
- 配列は毎回GPUのメモリに複写し、変わったものを戻す。繰返しごとの計算が軽いループは、CPUのほうが速いことがある
- WebGPUとJSPI（WebAssemblyの一時停止。Chrome 137、Safari 27、Firefox 153から）が必要。なければCPUで計算する。Node.jsでもCPUで計算する
- 例：`wasm\zoom.f90`（`real(4)`を2つ組にして約14桁で計算するマンデルブロ集合）、`wasm\gravity.f90`（銀河の衝突）
- 試験：`tests/run_webgpu.js`（ChromeのWebGPUで動かし、Linux版と比べる）

ページでは、手元のファイルを加えて`open (..., file='名前')`で読め、プログラムが書いたファイルを保存できる（例：`wasm\data.f90`）。ファイルはブラウザの中だけで扱い、
送信しない。元のファイルは変わらず、書いたファイルは次の実行には残らない。プログラム自体も「開く」と「保存」ができ、UTF-8でなければShift_JISとして読む。

ページでは、プログラムに`!zoom`だけの行があると、画像を指やマウスで拡大、移動できる。中心の座標と横幅を標準入力から読むように書く。

作り直すとき：

    cd src
    ..\enfor -wasm -notraceback -o ..\self\enfor.wasm @files.txt
    cd ..\wasm
    node build_page.js ..\self\enfor.wasm enfor.html

試験：`tests/run_wasm.sh`（Linux上で、全部の試験の出力をLinux版と比べる）、`SYSTEMS=-wasm python3 tests/traceback.py`。`-trace`と`tests/trace.js`、`tests/trace.py`は`m_wasm`の誤りを探す道具で、
メモリへの書き込みを1つずつ、エミュレータで動かしたx64のコードと比べる。

### MacのGPU（-mac -gpu）

    enfor -mac -gpu prog.f90 -o prog

- `do concurrent`を、Appleシリコン（M1以降）のGPUでもMetalで計算できるようにする。Macでなくても作れる。使えるもの、使えないもの、
  結果の約束は、Vulkanを使う`-gpu`と同じ（`integer(8)`も使える）
- しくみ：`m_gpu`と`m_kernel`が作るSPIR-Vを、`src/m_msl.f90`がMetalの言語MSLの文章に直して実行ファイルに入れ、実行時にmacOSが翻訳する
  （XcodeもMetalの開発ツールも要らない）。起動は`lib/f_metal.f90`で、Metalの関数はObjective-Cの実行時部品を通して実行時に探す。
  Metalや装置がない、翻訳できない、GPUが失敗した、のどれでもCPUで計算する
- 1 MB以上の`allocatable`などの割付けは、64 KBの境界に置き、写さずにそのままGPUに貸す（`newBufferWithBytesNoCopy`。
  AppleシリコンのGPUはCPUとメモリーを共有する）。配列ごとに別のバッファーとして渡すので、同じ割付けの別の部分を2つの引数にしてもよい。
  小さい配列、静的な配列、局所配列は、これまでどおり1つのバッファーに写し、変わったものだけを書き戻す。貸した割付けを解放するとき
  （`deallocate`、`move_alloc`、代入での割付けし直し、手続きの終わり）は、GPUに忘れさせてから返すので、古いバッファーは使われない
- CPUとGPUの選び方：まず、Vulkan版と同じく、繰返しの数から見積もった仕事が小さければCPUで計算する。大きくても、
  `do concurrent`ごとに、初めはCPUで計算し、1つのコアで掛かると見積もった時間の合計が、1回の翻訳の時間（初めは0.05秒、以後は直前の実測）
  に達したときにGPU用の翻訳をする。翻訳に見合わない短い計算で損をするのは、多くても翻訳1回分になる。
  GPUで計算した時間（写す時間を含む）が、1つのコアの見積もりより長ければ、次の8回はCPUで計算し、その後もう一度GPUで試す
  （続けて遅ければ、16回、32回、…、1024回と延ばす）。1つのコアの見積もりは、M4で`y = y + a*x`を測った速さから
  （仕事の単位あたり15ピコ秒）。`-gpu-always`ではこの選び方をせず、いつもGPUで計算する
- AppleのGPUは非正規化数を0とみなし、結果が非正規化数になるときも0にする（M4で確認）。
  `-fast`なしでも、非正規化数が関わる計算だけはCPUと違うことがある。合わせるには遅くなるので、合わせない
- 環境変数`ENFOR_GPU_REPORT`があると、装置の名前、翻訳したプログラムと時間、GPUに渡した理由と1つのコアの見積もり、貸した配列の数と
  写したバイト数、GPUで動かした回数と時間、CPUに戻した理由、Metalの誤りの文章を標準エラー出力に書く
- 試験：`tests/run_metal.sh`（Macがなくても、`tests/macload.c`の中のMetalの代役で動かし、Linux版と比べる。代役は、MSLをAArch64用のg++で
  翻訳してCPUで動かし、貸したメモリーの境界と重なりも調べる）。Macの上では`sh tests/compare_metal.sh`（GPUの試験を`-mac`と
  `-mac -gpu-always`で作って比べる。`FLAGS=-fast`も）。M4のMac mini（macOS 27.3.1）で、28本の試験が`-fast`の有無とも一致した

## 総称手続き（Fortran 2028の草案）

    generic subroutine axpy(a, x, y)
      real([real32, real64]), intent(in) :: a
      typeof(a), rank(0:3), intent(in) :: x
      typeof(a), rank(rank(x)), intent(inout) :: y
      y = a * x + y
    end subroutine axpy

日本から提案された（WG5 N2217）generic subprogramの試作です。規格の作業草案J3/26-007r1（2026年3月）の書き方に合わせてありますが、
草案なので今後変わることがあります。例は`samples\generic.f90`。

- 1つの手続きから、引数の型、種別、次元の組合せごとの手続きができる。上の例では2 x 4 = 8個。モジュール手続きと内部手続きに使える
- 型の並び：`type(integer, real(real_kinds), character(len=*), point)`、`class(circle, box)`、`integer([4, 8])`。長さは`*`か`:`
- 次元の並び：`rank(0:3)`、`rank(1, 3:5)`、`rank(0:rank(x))`。0はスカラー
- 1つの文で宣言できるのは1つの引数だけで、`optional`にはできない。同じ型の引数や変数は`typeof(x)`、同じ次元は`rank(rank(x))`で宣言する
- `select generic type (x)`と`declared type is (...)`、`select generic rank (x)`と`rank (...)`：翻訳時に選ばれ、選ばれなかった部分はその手続きには存在しない。
  だから、ほかの型では誤りになる文を書いてよい。`if`では代わりにならない
- 手続きの名前は総称名になり、組合せごとの手続きに名前はない。だから、引数には渡せない。`interface operator(...)`や`assignment(=)`には書ける。
  同じ名前の総称手続きや引用仕様に追加できる
- `save`の変数は、組合せごとに別のもの
- 呼ばれた組合せだけがプログラムに入る。呼ばれない組合せも検査し、誤りがあれば、どの組合せかを表示する
- `do concurrent`のGPUでの計算、`-parallel`、すべての出力先で使える
- 実現方法：`src\m_generic.f90`が、組合せごとに宣言部を読み直し、実行部の字句の写しを作る。以後は普通の手続きとして翻訳する
- 試験：`python3 tests/valid.py`（正しいプログラム104本）と`tests/invalid.py`（誤りを1つずつ含むもの）
- 公開の適合試験（github.com/certik/fortran-generic-subprograms、54a1f0a）での結果（2026年12月28日、strict、`--no-generated`）：
  - 正しい例は、実行された88件のうち41件が合格。残りはすべて翻訳時の拒否で、結果が違うものはない。`intent`、`dim=`、`kind=`を補うと46件が合格。
    あとの42件は、パラメータ付き派生型、coarray、`enum`など、この言語にない機能を使う（この結果は、`kind`パラメータを付ける前のもの）
  - 誤りの例は、239件のうち109件で、印の付いた行に規則に合った説明を出す。`intent`を補うと152件。ほかの多くも、この言語にない機能で先に拒否する。
    エラー文の照合には、付属の対応表の仕組みを使った
- まだできないこと：`module generic`（分離したモジュール手続き）、`bind(c)`、`len=*`の引数の`typeof`を使った割付け変数。
  2つのモジュールから同じ組合せを取り込んだことは、その組合せを呼んだときに報告する

## パラメータ付き派生型（kindとlen）

```fortran
type :: grid(k, n, h)
  integer, kind :: k = kind(1d0)                ! 翻訳時に決まる
  integer, len :: n                             ! 実行時に決まる
  integer, len :: h = 1
  real(k) :: u(1-h:n+h) = 0                     ! 大きさと袖の幅が型に入る
  character(len=n) :: name = ' '
end type grid

type(grid(4, 100)) :: a                         ! grid(k=4, n=100, h=1)
type(grid(n=:, h=:)), allocatable :: b
allocate (grid(n=m, h=2) :: b)                  ! 1回で中の配列もできる
a = grid(4, 100)(u=0.5)                         ! (パラメータ)(成分)。種別も長さも右辺と左辺で同じこと
print *, a%n, a%k
```

引数は`type(grid(8, *, *))`と書き、`f%n`で長さを使う。関数の結果も`type(grid(8, f%n, f%h)) :: g`のように書ける。例は`samples\pdt.f90`。

**規格で決まっていること**（ほかのコンパイラでも同じはずのこと）

- パラメータは定義の先頭で`integer, kind ::`か`integer, len ::`と宣言する。`kind`の値は定数式。既定値のないものは省けない
- `kind`の値が1つでも違えば別の型になる。互いに代入できず、総称名、`select type`、`same_type_as`は区別する。大きさにも使ってよい
- `len`の値は型の区別に使わない。変数の宣言では式、引数では`*`、allocatableとポインタでは`:`と書ける。`type is`と型結合手続きのオブジェクトの
  引数では`*`だけ
- `object%k`、`object%n`は値で、代入できない。`kind`のほうは定数式としても使える
- 長さが`len`で決まる成分は、allocatableではない。割付けも解放もできず、代入で大きさは変わらない
- 長さの違うもの同士は代入できない。左辺が`:`で宣言したallocatableなら、右辺の長さになる
- `extends`した型は、親のパラメータを先に引き継ぎ、自分のものを後ろに加える
- `final`の手続きは、引数の種別が合う型だけに効く。種別ごとに書いて並べる
- `bind(c)`の型にパラメータは付けられない

**処理系に任されていること**

- 使える種別の値。`real(k)`の`k`が3になる使い方をすると、定義の中の行と、使った行の両方を知らせる
- 成分をどこに置くか。enforでは、大きさが`len`で決まる成分は1つずつ別の場所に割り付ける（オブジェクトの中には、長さの値と、場所の記録だけが入る）。
  **全体が1つの続いた領域になるわけではない。** 使う速さはallocatableの成分と同じで、変数を作るたびに成分の数だけ割付けがある

**enforが決めたこと**

- 長さの違うもの同士の代入は、いつも実行時に調べ、`array shapes differ`で止まる（`type(...)`のスカラーの代入のとき。配列の要素ごとの代入は調べない）。
  `type(grid(8, 100)), intent(in) :: g`のように長さを書いた引数は、`-check`のときだけ調べる
- 型に結び付けた手続きは、オブジェクトの引数の種別が合う型だけのものになり、ほかの種別の型では呼べない（その旨を知らせる）。種別ごとの手続きは`generic`でまとめる
- 使わなかった`kind`の値の組は検査しない。`kind`の既定値がすべてそろう型だけは、使わなくても1度検査する
- `block`構文の中の定数を、外で定義した型の`kind`に使うことはできない。定数を手続きの宣言部に移す
- ポインタの成分で、後ろに定義されるパラメータ付きの型を先に使うことはできない（自分自身は可）
- パラメータは8個まで。自分自身をパラメータを増やしながら使う型は50段で誤りにする
- `type(grid([4, 8], *, *))`のように総称手続きの引数で値の並びを書くのは、2028年の草案の書き方。その組合せごとの手続きができる

**`len`でまだできないこと**（最後のもの以外は、翻訳時に誤りを知らせる）

- 名前付き定数（`parameter`）、`block`構文の中での型の定義、`class(...), intent(out)`の引数
- オブジェクトの配列から成分を取り出すこと（`a%u(1)`の`a`が配列）。ループで書く
- `allocate`の`mold=`に配列か`class`のものを使うこと
- パラメータのない`class(base), intent(out)`の引数に、`len`のある子の型のオブジェクトを渡すこと。長さが失われるので避ける

試験は`tests/valid.txt`と`tests/invalid.txt`の`pdt`と`len`で始まるもの。

## まだ使えないもの

配列用の`final`、`class`の配列を返す関数、`class`の配列の構成子や`pack`・`merge`・`reshape`など（`select type`の中なら可）、組込み型のスカラーのallocatableを返す関数、手続きポインタの引数と関数結果、`null()`以外のポインタの初期値、組込み関数を引数や手続きポインタの相手にすること、
書式の`bz`、`rn`以外の丸め指定、`decimal='comma'`、モジュールの分割コンパイル（.mod）。
`submodule`も、親のモジュールより後ろに並べて一緒に翻訳する。
自分用の`assignment(=)`を持つ型を成分とする型の全体の代入（成分ごとの代入は可）、
`get_environment_variable`、`execute_command_line`、文字列の`max`・`min`・`cshift`、複素数の`asin`など

## 翻訳時に見つける誤り

規格に反する書き方は、できるだけ翻訳時のエラーにします。たとえば、重なり合う`case`、形の合わない`matmul`・`reshape`・`where`・
`allocate(..., source=)`、仮引数の配列より小さい実引数、`pure`手続きの中の`stop`、二重の属性、抜けている`::`、
モジュールの外での`private`成分の入出力、`status=`などの誤った値です。
`tests\invalid.txt`に、誤りを1つずつ含むプログラムと、期待するエラーの行を集めてあります（`python invalid.py ..\enfor.exe`で照合）。

## 意図的に捨てたもの

固定形式、暗黙の型、外部手続き（手続きはモジュールか`contains`の後に書く）、`common`、`equivalence`、`goto`、`namelist`、`enum`、文番号（`err=`、`end=`、`format`文も。代わりに`iostat=`と文字列の書式を使う）、`real*8`形式、`character :: a*4`形式

## 厳しめに検査すること

- 仮引数にはすべて`intent`か`value`が必要（ELF90と同じ方針）
- `value`の引数は、呼ばれた側で書き換えても呼んだ側の変数は変わらない。番地を渡し、入口で局所変数に写す（`(x)`と書いて渡すのと同じ）。
  形と長さが定数のものに限る。`optional`、`class`、終了処理のある型とは組み合わせられない
- エラーの受け取り方は、入出力でも割付けでも同じ
  - 番号は`iostat=`・`stat=`、説明は`iomsg=`・`errmsg=`。番号の変数がなければ、メッセージを出して終了コード2で止まる
  - 説明の変数は、番号の変数と一緒に書く（番号なしでは受け取る前に止まるので、翻訳時のエラー）
  - 成功なら番号は0で、説明の変数は変わらない。説明は、止まるときに表示する文と同じ
  - 番号は重ならない：`stat=`は5101（割付け済み）、5102（メモリ不足）、5103（未割付け）など。`iostat=`は別の値
  - 説明の変数が`character(len=:), allocatable`なら、説明の長さで割り付ける
- 総称名は、呼び分けられない組み合わせと、組込み演算の再定義を宣言の時点でエラーにする
- 引数に渡す手続きは、引用仕様と型、次元、`intent`、`pure`などが一致しなければならない
- `intent(in)`の引数は変更できず、`intent(out)`、`intent(inout)`の引数には変数しか渡せない
- 型の拡張と束縛
  - 抽象型でない型は、`deferred`の束縛をすべて定義しなければならない
  - 上書きする手続きは、引数の名前、型、`intent`、結果、`pure`などが親のものと一致しなければならない
  - 子の型で、親と同じ名前の成分は作れない。`type(親)`の引数に子は渡せない（`obj%親`を渡すか、`class(親)`で受ける）
- ポインタ
  - 指せるのは、`target`属性のある変数と、ほかのポインタの指す先だけ。型、次元、文字長は一致しなければならない
  - ポインタ成分には`=> null()`が必要。局所のポインタと`intent(out)`のポインタは、入口で必ず空にする
  - 局所変数や内部手続きを、それより長生きするポインタが指すと警告
  - `pure`手続きでは、`intent(in)`の引数や外の変数を指せない
  - `deallocate`できるのは、`allocate`で作った領域の先頭を指すポインタだけ（実行時に常に検査）
  - `-check`を付けると、空のポインタの参照も検査する。解放した領域を指し続けるポインタは検出しない
- `forall`と`where`は並列化の道具ではなくマスク付き配列代入とみなし、要素どうしの依存を禁止する
  - 代入する変数を右辺で使えるのは、左辺と同じ要素だけ。`a(i) = 2 * a(i)`や`where (a < 0) a = -a`は可、
    `a(i) = a(i-1)`や`where (a > 0) a = transpose(a)`はエラー（構造体は、同じ要素の別の成分なら可）
  - `where`では、`maxval(a)`のようなスカラーの式の中なら使える（代入を始める前に計算する）
  - マスクは先に全部計算するので、マスクの中での使い方は自由
  - `forall`の添字は、すべて左辺に現れなければならない。`forall`の中の`forall`や`where`は書けない
  - `forall`で呼べるのは`pure`手続き。代入する変数を参照できる位置にある手続きは、`simple`でなければならない
  - 検査しないもの：`a(k(i)) = ...`で`k`の値が重複し、同じ要素に2回代入する場合（規格でも禁止）
- `pure`手続き：関数の引数は`intent(in)`か`value`だけ。親やモジュールの変数の変更、`pure`でない手続きの呼び出し、
  `save`変数、ファイル入出力は禁止。内部手続きも`pure`でなければならない
- `simple`手続き（F2023）：`pure`の条件に加えて、親やモジュールの変数は参照もできない（名前付き定数と型は使える）。
  呼べるのは`simple`な手続きと組込み関数だけ。`simple elemental`は可、`pure`や`impure`との併記は不可
- `submodule`：本体の見出しは、引用仕様と引数の名前、型、`intent`、`pure`などが一致しなければならない。本体のない引用仕様、
  二重の本体もエラー
- 警告：一度も値を入れていない`intent(out)`の引数と関数の結果

## 代入と終了処理（final）

Fortran 2018の規則（7.5.6.3）に従います。Fortran 2003と2008の初版にあった「構造体構成子や配列構成子の値も
終了処理する」という規則は、解釈F08/0011で取り消されたので採りません。

| 場合 | 終了処理 |
|---|---|
| `x = 式` | 右辺を計算した後、書き換える前に、左辺の古い値（未割付けなら無し） |
| 右辺の構成子`t(1)`、`[t(1), t(2)]` | しない。値が左辺に移るだけ |
| 右辺や引数の中の関数の結果 | 使った後にする |
| `deallocate`、有効域の終わり、`intent(out)` | する（主プログラムの変数と`save`変数はしない） |
| 配列 | `elemental`の終了処理手続きだけが働く |

順序は、本体、成分、親の部分です。関数の結果の終了処理は、規格では文の終わりですが、引数に渡した結果については
呼び出しの直後に行います。

無駄な複製は、結果に違いが出ない範囲で省きます。

- allocatableな構造体、`class`、配列を返す関数の結果は、終了処理の必要がない型なら、複製せずに左辺が引き取る
- `class`のallocatableに同じ型の値を代入すると、番地は変わらず、中身だけが変わる。型が違えば新しい領域になる
- 構成子の代わりの関数など、構造体を返す関数は、右辺に左辺の変数が現れなければ、一時的な値を作らずに左辺に直接組み立てる（64ビット版）
- 終了処理のある型では、結果の終了処理も規格の一部なので省かない。避けたいときは、関数の代わりに
  `class(t), allocatable, intent(out)`の引数を持つサブルーチンを使う

## gfortran 13と結果が違うところ

次の場合は、照合に使ったgfortran 13.3の側の誤りと判断し、規格どおりにしています。

- 文字列を入れた`class(*)`の`move_alloc`（gfortranでは長さが0になる。`samples\mixed.f90`）、文字列の配列を`class(*)`の引数に渡した場合
- 下限が1でない`class`の配列、`associate`で名前を付けた`class`の部分配列の大きさ
- `class(*)`の成分を持つ構造体の複製（gfortranでは異常終了することがある）

`class(*)`に入れた文字列の長さごとに、32バイトの型情報を1つ作り、終了まで残します。

## 数値の扱い

64ビット版は、四則演算、平方根、比較、整数との変換、整数乗にSSE2の命令を使います。`real(4)`は単精度の命令で計算します。
丸めはIEEEどおりで、gfortranのx64版（最適化なし）とビット単位で一致します。

32ビット版とDOS版は、x87を53ビット精度で動かし、`real(4)`は演算ごとに丸めます。このため、非正規化数や、途中で範囲を超える
計算を除き、64ビット版と同じ結果になります。

`sin`、`exp`、`log`などの初等関数と実数乗は、64ビット版ではFortranで書いた`src\r_math.f90`が、四則演算と平方根だけで計算します。
どの機械でも結果はビット単位で同じです。定数式の中の関数も、翻訳時に同じ`r_math`で計算します。誤差は末尾の桁の0.9単位未満で、`exp`、`log`、実数乗、`sinh`などは0.6単位未満です
（正しく丸めた値の誤差は0.5単位まで）。32ビット版とDOS版はx87の64ビット精度で計算してから丸めます。
このため、版どうしやgfortranとは、末尾の1桁が異なることがあります。

ループと配列代入の中のこれらの関数は、`rt\vmath.asm`が複数の要素を同時に計算します。`r_math`と同じ演算を同じ順に行い、
NaN、無限大、極端に大きい引数などは`r_math`に任せるので、結果は1要素ずつの計算とビット単位で同じです。

10進への出力も10進からの入力も、多倍長整数による厳密な変換です。

`complex`の乗除算と整数乗は、gfortranと同じ手順（除算はSmithの方法）なので、結果も末尾の桁まで一致します。
`complex`の初等関数は倍精度で計算してから丸めます。

DOSBoxはx87を倍精度で近似しているので、`mod`、`exp`、`sin`などの末尾の桁が実機と異なることがあります。

## 構成

    src\m_lex.f90   字句解析        src\m_expr.f90  式の解析・型検査・定数畳み込み
    src\m_const.f90 定数式の値（配列、集計、文字列、成分）
    src\m_dll.f90   DLLの関数の名前を調べる
    src\m_gen.f90   式のコード生成  src\m_stmt.f90  宣言・実行文・全体構造
    src\m_io.f90    入出力文
    src\m_loop.f90  ループの中の配列要素の番地（64ビット版）
    src\m_vec.f90   複数の要素の同時計算（64ビット版）
    src\r_math.f90  初等関数、実数乗、実数のmod（64ビット版の実行時ライブラリと、コンパイラの定数計算）
    src\m_opt.f90   レジスタに置く変数の選択（64ビット版）
    src\m_gpu.f90   GPU用のプログラム（SPIR-V）の組み立てと式　　src\m_kernel.f90  do concurrentの文の翻訳と起動
    src\m_par.f90   do concurrentを複数のコアに分ける
    src\m_x86.f90   機械依存部：386、x64、x87、SSE2の命令は、すべてここにある
    src\m_generic.f90  総称手続き（Fortran 2028の草案）を組合せごとの手続きにする
    src\m_code.f90  翻訳のもとになるx64のコードの解読と、手続き・区画・使うレジスタの解析（m_wasmとm_arm64が使う）
    src\m_wasm.f90  x64のコードをWebAssemblyに翻訳する（-wasm）
    src\m_riscv64.f90 x64のコードをRISC-Vに翻訳する（-riscv64）　rt\riscv64.s  その補助
    src\m_riscv32.f90 x64のコードをRISC-V 32ビットに翻訳する（-riscv32、-esp32p4）　rt\bare32.s、bare32.c、psram.c、soft64.c  その補助と起動部
    tools\p4run.py    ESP32-P4に読み込んで始める　　tools\p4flash.py  フラッシュに書き込む
    src\m_macho.f90 macOSの実行ファイルと署名（-mac）　　rt\mac64.s、rt\mac64.c、rt\mac_entry.s  macOSの呼び出しと起動
    src\m_arm64.f90 x64のコードをAArch64に翻訳する（-arm64）　　rt\arm64.s  その補助（複写、Cの関数との出入り）
    src\m_wgsl.f90  GPU用のSPIR-VをWebGPUのWGSLに直す（-wasm -gpu）
    src\m_msl.f90   GPU用のSPIR-VをMetalのMSLに直す（-mac -gpu）
    src\m_emit.f90  コードとデータの置き場、ラベル、EXE出力（PE32、DPMI）、語の大きさと配列記述子の配置
    src\m_rt.f90    コンパイラからの呼び出し（レジスタ渡し）とFortranの手続きをつなぐ表
    src\m_blob.f90  スタブとアセンブラ部分（自動生成）
    src\m_lib.f90   Fortranで書いた実行時ライブラリの翻訳結果（自動生成、m_lib64.f90は64ビット用）
    lib\r_num.f90   実数と10進数字の厳密な変換
    lib\r_io.f90    入出力（装置、記録、書式、並び）
    lib\r_mem.f90   配列の割付け、派生型の複製・解放・終了処理、文字列の検索、エラー終了、コマンド引数
    lib\f_intrinsics.f90 追加の組込み手続き。文面のまま`m_blob.f90`に入れ、使うものだけをプログラムと一緒に翻訳する
    lib\f_par.f90    -parallelのスレッドとreduceのまとめ　　rt\par64.asm  スレッドごとに手続きのフレームの写しで繰返しを実行する
    lib\f_coarray.f90 coarrayの像（プロセスの起動、共有メモリー、順番、待ち合わせ）
    lib\f_gpu.f90    GPUの起動（Vulkan）と、GPU用の単精度の初等関数。係数はlib\gpugen.pyで作る
    lib\f_metal.f90  GPUの起動（Metal）。大きな割付けをGPUに貸す
    lib\specgen.py  その係数を作る計算（ビルドには不要）
    lib\mathgen.py  src\r_math.f90の表と係数を作る計算（Pythonのmpmathが必要。ビルドには不要）
    lib\vmtab.py    src\r_math.f90の定数からrt\vmath.incを作る（r_mathの表や係数を変えたときだけ必要）
    rt\vmath.asm    複数の要素の初等関数（SSE2用と、-DAVX2でAVX2用。使うプログラムにだけ入る）
    rt\mat.asm      大きな行列の積（SSE2用、-DAVX2、-DAVX2 -DFMA。使うプログラムにだけ入る）
    rt\stub16.asm   DPMIへの切り替え（16ビット）
    rt\rt32.asm     起動と終了、文字列の複写など（32ビット、-DWIN32でWindows用）
    rt\rtx64.asm    同じく64ビットWindows用とLinux用　　rt\linux.asm  Linuxで違う部分（システムコール、メモリーの割付け）
    rt\fpu.asm      べき乗と初等関数（x87、32ビット版とDOS版用）
    rt\os.asm       ライブラリが使うOSの機能（読み書き、位置付け、開閉）と多倍長計算の内側のループ
    tests\          gfortranとの照合用プログラム（run_tests.shはLinux用）、s11、s12、s22、s26、s28、s31、s33、s36、s37、s38、s43、s46、s58は自己検査、s59は末尾の期待値と比べる。x108は1回の起動の上限の前後の自己検査（`-gpu-always`）。x109は演算の順序の自己検査（`-gpu-always`、`-fast`なし）。x110は大きい配列の割付けの自己検査（`-gpu-always`）。x111は部分和の自己検査（`-gpu-always -fast`）。x112は計算量の違う繰返しの分け方の自己検査（`-gpu-always`）。x113はNaNと無限大の判定の自己検査（すべての指定で。ドライバが約分したときは`note:`を表示する）。x114は端の値、変数の増分、一定の回数の部分和の自己検査（すべての指定で）。x72はWindowsのAPI（`user32.dll`を指定）、x73はCの呼び出し規約、s15は`import`の行を除いて、s20は`simple`を`pure`に替えてgfortranと照合
    tests\runhw.c   DOS用EXEをLinux上の実CPUで直接動かす検証用ローダ
    tests\runpe.c   同じくWindows用EXEの検証用ローダ（runpe64.cは64ビット用）
    tests\traceback.txt  実行時エラーの表示の試験（traceback.pyで照合）
    tests\run_browser.js  -wasmのプログラムをブラウザの中で動かす（traceback.pyのBROWSER=）

64ビット版では、手続きを2回か3回翻訳します。1回目に`m_loop`が、`do`の中で使われる配列要素のうち、添字がループの変数の
1次式で、ほかの変数と配列の場所・形がループの中で変わらないものを集めます。次からは、番地をループの入口で1度だけ計算し、
周回の終わりに一定の幅だけ進めます。添字の違いが定数だけの要素（`a(i-1,j)`と`a(i+1,j)`など）は、要素の間隔が翻訳時に決まっていれば番地を共用します。
`-check`を付けたときは、添字を検査するために使いません。

`m_vec`は、SSE2の1命令で`real(8)`を2個、`real(4)`を4個ずつ（`-avx2`なら4個と8個ずつ）計算します。対象は次の条件を満たす`do`、`do concurrent`と、
配列の代入文です。

- 中身が、同じ種別の実数の代入文、実数の比較による`if`、その場に展開できる関数の呼び出しだけである
- 演算が`+ - * /`、`**2`、`sqrt`、`abs`、`min`、`max`、`merge`だけである
- 代入される要素がメモリ上で隣り合い、右辺の要素も隣り合うか、ループの中で変わらない
- 先に計算した要素の結果を、後の周回が使わない（`a(i) = a(i-1) + b(i)`などは対象外）

関数は、引数、局所変数、結果がそれぞれ複数の周回の値を持つ形で展開します。`c(i) = f(a(i), b(i))`でも、`elemental`関数を使った
`c = f(a, b) + a`でも同じです。後者は、関数が左辺を読むことがなければ、一時的な配列も作りません。`if`は、すべての枝を計算して、条件の成り立つ
周回の値だけを選びます。関数の途中の`return`も扱います。条件の中だけで使われる要素は、存在しないかもしれないので、ループの入口で
添字の範囲を調べ、外れるときは1要素ずつ計算します。整数の比較による`if`、`exit`、`cycle`、構造体の代入や整数の計算を含むループは対象外です。

結果は1要素ずつ計算したときとビット単位で同じです。総和のように、まとめると加算の順序が変わるものと、丸めが1回になって結果の変わる
FMA（積和）の命令は、`-fast`を付けたときだけ使います。`-fast`では、次のものも対象になります。

- ループの中の`s = s + 式`、`s = s*式`、`s = max(s, 式)`、`s = min(s, 式)`（`if`の中でもよい。`s`をループの中でほかに使わないこと）
- `sum`、`product`、`maxval`、`minval`、`dot_product`、`norm2`（`mask`のないもの）、ベクトルと行列の`matmul`

1回転で2～4組を計算し、それぞれに別の部分和を持たせます。最後にまとめてから、余りを1要素ずつ加えます。
行列同士の`matmul`は、掛け算が7000回以上なら`rt\mat.asm`で計算します。左の行列を96行×192列ほどの塊に分けて連続した場所に写し、
結果の数行×4列をレジスタに置いたまま加えます。小さいもの、右がベクトルのものは、左の行列の4列をまとめて加えます。
どちらも、結果の要素ごとの加算の順序は3重ループと同じなので、`-fast`がなくても行い、結果はビット単位で変わりません。
`c = matmul(a, b)`の`c`が右辺に現れなければ、`c`に直接書きます。

形が翻訳時に分かる16要素以下の配列（3次元のベクトルや3×3の行列など）の代入は、ループにせず、要素ごとの式として翻訳します。
`matmul`、`transpose`、配列構成子を含んでいてもかまいません。形が定数で2KB以下の配列を返す関数は、ヒープを使わず、呼び出し側が
用意した場所に結果を書き、小さければその場に展開します。
間隔が実行時に決まる形状引継ぎ配列などは、隣り合うことを実行時に確かめ、違えば1要素ずつ計算します。余りも1要素ずつです。

小さな手続きは、呼び出さずに、その場所で本体を翻訳します（`-O0`、`-check`では行いません）。対象は次のようなものです。

- 本体が160字句以下（ループの外では50字句以下）で、入出力、文字列、`select type`、ポインタや実行時に大きさの決まる局所配列などがない（割付け変数は使える）
- 再帰でも、内部手続きでもない
- 型束縛手続きは、型が翻訳時に決まる場合。`class`の引数でも、プログラム全体でその手続きを上書きした型がなければ決まる

引数は、できるだけ値や番地を渡さずに、呼び出し側の変数や定数そのものとして扱います。`present`は翻訳時に決まり、要らない枝は消えます。
`p%get_x()`と`call p%set_x(v)`は、成分を直接読み書きするのと同じコードになります。数値と論理値の成分が8個以下の小さな型は、
成分ごとに代入し、局所変数なら成分をレジスタに置くので、`c = a + 2.0d0*b`のような利用者定義の演算にも一時的な構造体が残りません。

最後の翻訳の前に、フレームの各部分と主プログラムの変数がどう使われるかを`m_x86`が記録し、`m_opt`が
番地を使われない部分の中から、内側のループで多く使われるものを選んで、整数6個（R10～R15）と実数6個（XMM10～XMM15）の
レジスタに割り当てます。使う区間が重ならなければ、同じレジスタを共有します。配列の要素、上に述べた小さな型以外の構造体、内部手続きから参照される変数は対象外です。

コンパイラのほかの部分は、`m_x86`の名前付きの操作だけを使います。整数を扱う操作は、既定の整数用（`load_int`など）と、
アドレス・大きさ・回数などの内部の値用（`load_word`など）に分かれます。語の大きさは`m_emit`の`WORD`で、
フレーム、引数、記述子の配置はすべてここから決まります。実行時ライブラリの`lib`のソースは32ビットと64ビットで共通で、アドレスを`iso_c_binding`の`c_intptr_t`の整数で扱います。
