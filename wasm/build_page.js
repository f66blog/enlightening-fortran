// build_page.js - makes the page with the compiler:  node build_page.js enfor.wasm out.html [separate] [name=...]
// With a name the page is for the public: it carries that name and loads nothing from other servers.
// The result is one file that works without a server; with "separate" the page loads enfor.wasm from beside it.
'use strict';
const fs = require('fs'), path = require('path'), zlib = require('zlib');
const here = n => fs.readFileSync(path.join(__dirname, n), 'utf8').replace(/\r\n/g, '\n');
const [wasm, out, ...options] = process.argv.slice(2);
const separate = options.includes('separate'), name = (options.find(o => o.startsWith('name=')) || '').slice(5).replace(/[&<]/g, '');
if (!out) { console.error('usage: node build_page.js enfor.wasm out.html [separate] [name=...]'); process.exit(2); }
const sample = (file, title, input, files) => ({ title, code: here(file), input, files });
const samples = [
  sample('zoom.f90', '指で拡大できるマンデルブロ集合（GPU）', '-0.5 0 3.2'), sample('gravity.f90', '銀河の衝突：重力多体計算（GPU）'), sample('../samples/generic.f90', 'Fortran 2028の総称手続き（日本の提案、試作）'), sample('../samples/pdt.f90', 'パラメータ付き派生型（kindとlen）'), sample('../samples/zeta.f90', 'リーマンのゼータ関数のゼロ点'), sample('picture.f90', 'マンデルブロ集合の画像（倍精度、CPU）'), sample('../samples/shapes.f90', '型の拡張と束縛（図形）'), sample('../samples/life.f90', 'ライフゲーム'),
  sample('../samples/sieve.f90', '素数のふるい'), sample('../samples/solve.f90', '連立一次方程式'), sample('../samples/tree.f90', '木構造（allocatable成分）'),
  sample('../samples/rational.f90', '有理数と演算子の定義'), sample('../samples/orbit.f90', '軌道の計算'), sample('../samples/report.f90', '書式付きの表'),
  sample('data.f90', 'ファイルを読んで、結果を書く（移動平均）', '', [['data.txt', here('data.txt')]]),
  sample('input.f90', '標準入力を読む', '3.1\n2.7\n3.6\n2.9\n3.3')
];
const packed = separate ? '' : '<script type="text/plain" id="compiler">' + zlib.gzipSync(fs.readFileSync(wasm), { level: 9 }).toString('base64') + '</scr' + 'ipt>';
let page = here('page.html').replace('/*COMPILER*/', () => packed).replace('/*HOST*/', () => here('host.js')).replace('/*WEBGPU*/', () => here('webgpu.js'))
  .replace('/*SAMPLES*/[]', () => JSON.stringify(samples).replace(/</g, '\\u003c'));
if (name) page = page.replace(/<title>.*?<\/title>/, () => '<title>' + name + '</title>').replace('<h1>enfor</h1>', () => '<h1>' + name + '</h1>')
  .replace(/<link rel="stylesheet" href="https:\/\/fonts[^>]*>\n/, '');
fs.writeFileSync(out, page);
console.log(out + ': ' + page.length + ' bytes');
