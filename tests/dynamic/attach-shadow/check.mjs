// Runs dist/pwa/app.wasm with the bridge.js that pwa generated, in jsdom,
// and prints the bytes dom writes into each flush (compared with
// `expected`, written by hand). The flush import only records them: what
// the bridge does with ATTACH_SHADOW (22) is bridge's (bats-lang/bridge#363,
// its tests/dynamic/attach-shadow), so the bytes
// here hold whatever bridge the lock names.
import { JSDOM } from 'jsdom';
import { readFileSync, writeFileSync, unlinkSync } from 'node:fs';
import { join } from 'node:path';
import { tmpdir } from 'node:os';

const dom = new JSDOM(
  '<!DOCTYPE html><html><body><div id="bats-root"></div></body></html>',
  { url: 'http://localhost', pretendToBeVisual: true });
global.document = dom.window.document;
global.window = dom.window;

// bridge.js boots itself at its end; keep only loadWASM, with the flush
// import recording each flush's bytes
const src = readFileSync('dist/pwa/bridge.js', 'utf-8');
const boot = src.lastIndexOf("\nconst root = document.getElementById('bats-root');");
if (boot < 0) throw new Error('bridge.js: boot code not found');
const flushImport = '      bats_dom_flush: batsDomFlush,\n';
if (!src.includes(flushImport)) throw new Error('bridge.js: the bats_dom_flush import not found');
const flushes = [];
globalThis.__attachShadowFlushes = flushes;
const recording = '      bats_dom_flush: (bufPtr, len) => globalThis.__attachShadowFlushes.push(' +
  'Array.from(new Uint8Array(instance.exports.memory.buffer, bufPtr, len))),\n';
const tmp = join(tmpdir(), `dom-attach-shadow-${process.pid}.mjs`);
writeFileSync(tmp, src.slice(0, boot).replace(flushImport, recording) + '\n');
const { loadWASM } = await import(tmp);
unlinkSync(tmp);

await loadWASM(readFileSync('dist/pwa/app.wasm'), document.getElementById('bats-root'), {});

// ATTACH_SHADOW is [22][u16 host id length][host id][u16 root id length][root id];
// SET_ATTR is [2][u16 id length][id][u8 name length][name][u16 value length][value]
const u16 = (f, i) => f[i] | (f[i + 1] << 8);
const text = (f, i, n) => Buffer.from(f.slice(i, i + n)).toString();
console.log(`flushes: ${flushes.length}`);
for (const flush of flushes) {
  console.log(`bytes: ${flush.join(' ')}`);
  let i = 0;
  while (i < flush.length) {
    const code = flush[i];
    const n = u16(flush, i + 1);
    const id = text(flush, i + 3, n);
    i += 3 + n;
    if (code === 22) {
      const m = u16(flush, i);
      console.log(`ATTACH_SHADOW ${id} ${text(flush, i + 2, m)}`);
      i += 2 + m;
    } else if (code === 2) {
      const nameLength = flush[i];
      const name = text(flush, i + 1, nameLength);
      const k = u16(flush, i + 1 + nameLength);
      console.log(`SET_ATTR ${id} ${name}=${text(flush, i + 3 + nameLength, k)}`);
      i += 3 + nameLength + k;
    } else throw new Error(`opcode ${code}: not one this app writes`);
  }
}
