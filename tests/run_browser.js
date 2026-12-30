// run_browser.js - runs a program made by enfor -wasm in a browser, like wasm/run.js with Node.js (for tests/traceback.py)
// usage: node run_browser.js program.wasm       needs playwright (NODE_PATH); BROWSER=chromium (default), firefox or
// webkit; CHROME=path of the browser for chromium. Standard output and error come back separately, then the exit code
const pw = require('playwright');
const fs = require('fs'), path = require('path');
const name = process.env.BROWSER || 'chromium';
(async () => {
  const options = { args: name === 'chromium' ? ['--no-sandbox'] : [] };
  if (name === 'chromium' && process.env.CHROME) options.executablePath = process.env.CHROME;
  const b = await pw[name].launch(options);
  const page = await b.newPage();
  await page.addScriptTag({ content: fs.readFileSync(path.join(__dirname, '../wasm/host.js'), 'utf8') });
  const r = await page.evaluate(async bytes => {
    const data = Uint8Array.from(atob(bytes), c => c.charCodeAt(0));
    let out = '', err = '';
    const t = new TextDecoder();
    const p = new EnforProgram({ stdout: b => { out += t.decode(b); }, stderr: b => { err += t.decode(b); } });
    const code = await p.runLarge(await WebAssembly.compile(data), ['p']);
    return { out, err, code };
  }, fs.readFileSync(process.argv[2]).toString('base64'));
  process.stdout.write(r.out);
  process.stderr.write(r.err);
  await b.close();
  process.exitCode = r.code;
})();
