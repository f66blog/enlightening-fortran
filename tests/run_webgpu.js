// run_webgpu.js - runs GPU tests in a browser with WebGPU and compares them with the program for Linux.
// usage: node run_webgpu.js [files]       needs Linux (x86-64), Chrome and playwright (NODE_PATH); SwiftShader is the GPU
// The files are the results of ./enfor, which has to be in the folder above.
const { chromium } = require('playwright');
const fs = require('fs'), path = require('path'), os = require('os'), { spawnSync } = require('child_process');
const here = __dirname, dir = fs.mkdtempSync(path.join(os.tmpdir(), 'webgpu'));
const files = process.argv.slice(2).length ? process.argv.slice(2) : fs.readdirSync(here).filter(f => /^x\d+_gpu\.f90$/.test(f)).map(f => path.join(here, f));
const flags = (process.env.FLAGS || '').split(' ').filter(Boolean);
const text = f => fs.readFileSync(path.join(here, '../wasm', f), 'utf8');
const worker = text('host.js') + text('webgpu.js') + `
onmessage = async e => {
  let out = '', notes = [];
  const t = new TextDecoder(), add = b => { out += t.decode(b); };
  try {
    const gpu = await EnforGPU.create(n => notes.push(n));
    const p = new EnforProgram({ gpu, stdout: add, stderr: add });
    const code = await p.runAsync(await WebAssembly.compile(e.data), ['p']);
    postMessage({ out: out + 'code ' + code + '\\n', notes, runs: gpu ? gpu.runs : 0, kernels: gpu ? gpu.kernels.length - 1 : 0 });
  } catch (x) { postMessage({ out: out + 'ERROR ' + (x && x.stack || x), notes, runs: 0 }); }
};`;
(async () => {
  const b = await chromium.launch({ executablePath: process.env.CHROME || '/usr/bin/google-chrome', args: ['--no-sandbox', '--enable-unsafe-webgpu', '--use-webgpu-adapter=swiftshader'] });
  fs.writeFileSync(path.join(dir, 'p.html'), '<!DOCTYPE html><p>');
  const page = await b.newPage();
  await page.goto('file://' + dir + '/p.html');
  let same = 0, bad = 0;
  for (const f of files) {
    const name = path.basename(f, '.f90'), exe = path.join(dir, name);
    const make = (o, to) => spawnSync(path.join(here, '../enfor'), [...o, ...flags, f, '-o', to], { encoding: 'utf8' });
    const c = make(['-wasm', '-gpu-always'], exe + '.wasm');
    if (c.status) { console.log('FAIL', name, c.stdout.split('\n').filter(l => /error/.test(l))[0]); bad++; continue; }
    make(['-linux'], exe);
    fs.chmodSync(exe, 0o755);
    const l = spawnSync(exe, { encoding: 'utf8', cwd: dir });
    const r = await page.evaluate(([w, d]) => new Promise(ok => {
      const x = new Worker(URL.createObjectURL(new Blob([w])));
      x.onmessage = e => { x.terminate(); ok(e.data); };
      x.onerror = e => ok({ out: 'WORKER ' + e.message, notes: [] });
      setTimeout(() => { x.terminate(); ok({ out: 'TIMEOUT', notes: [] }); }, 90000);
      x.postMessage(Uint8Array.from(atob(d), c => c.charCodeAt(0)));
    }), [worker, fs.readFileSync(exe + '.wasm').toString('base64')]);
    const want = l.stdout + l.stderr + 'code ' + l.status + '\n', got = r.out.replace(/note: the CPU executes.*\n/g, '');
    fs.writeFileSync(exe + '.want', want);
    fs.writeFileSync(exe + '.got', got);
    const cpu = (r.out.match(/note: the CPU executes/g) || []).length;
    if (want === got) { same++; console.log('same', name, `${r.runs} runs of ${r.kernels} programs on the GPU, ${cpu} on the CPU`, r.notes.slice(0, 2).join(' | ')); }
    else {
      bad++;
      const a = want.split('\n'), g = got.split('\n'), i = a.findIndex((x, k) => x !== g[k]);
      console.log('DIFF', name, `runs ${r.runs}`, '\n   want', (a[i] || '').slice(0, 150), '\n   got ', (g[i] || '').slice(0, 150), '\n  ', r.notes.slice(0, 2).join(' | ').slice(0, 500));
    }
  }
  console.log(`${same} the same, ${bad} different; results in ${dir}`);
  await b.close();
})();
