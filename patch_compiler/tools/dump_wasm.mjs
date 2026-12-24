#!/usr/bin/env node
// Compiles a patch with the already-built compiler (build/app/wasmwasm.js) and
// prints the generated module as WAT. See usage() for the accepted inputs.

import { spawnSync } from 'node:child_process';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { parseArgs } from 'node:util';

const ROOT = path.resolve(import.meta.dirname, '../..');
const BUILD = path.join(ROOT, 'patch_compiler/build');

function usage() {
    return `usage: node dump_wasm.mjs <patch.json | module.ww> [options]

Input can be a patch.json exported by the UI, the compiler's own JSON
(as in tests/cases/*.json), or a single .ww module (OUT[0] goes to the DAC).

  -o, --output <file>       write to a file; a .wasm extension writes the raw binary
  -r, --sample-rate <hz>    default: 44100
  -h, --help`;
}

async function to_compiler_json(input_path) {
    const text = fs.readFileSync(input_path, 'utf8');

    if (path.extname(input_path) === '.ww') {
        return JSON.stringify({
            instruments: { main: { modules: { block: text }, patch: { out_0: 'block_out_0' } } },
            global: { modules: {}, patch: { dac_l: 'main_out_0', dac_r: 'main_out_0' } },
        });
    }

    const parsed = JSON.parse(text);
    if (!parsed.orchestra) return text;

    // The frontend's own conversion; node strips the types on import.
    const { orchestra_to_json } = await import(
        path.join(ROOT, 'frontend/src/patch/orchestra_to_json.ts')
    );
    return orchestra_to_json(parsed.orchestra);
}

async function compile(patch_json, sample_rate) {
    const js_path = path.join(BUILD, 'app/wasmwasm.js');
    if (!fs.existsSync(js_path)) throw new Error(`${js_path} not found, run build.bash first`);

    const compiler = new WebAssembly.Module(fs.readFileSync(path.join(BUILD, 'app/wasmwasm.wasm')));
    const { default: Module } = await import(js_path);
    // Built with ENVIRONMENT=web, so it would otherwise try to fetch() the .wasm.
    const mod = await Module({
        instantiateWasm: (imports, done) => done(new WebAssembly.Instance(compiler, imports)),
    });
    const math_bin = fs.readFileSync(path.join(BUILD, 'math/math.wasm'));
    return mod.run_compiler(sample_rate, patch_json, math_bin).bytes;
}

// wasm-dis ships with emscripten's binaryen, but is not always in PATH.
function find_wasm_dis() {
    const probe = spawnSync('wasm-dis', ['--version']);
    if (!probe.error) return 'wasm-dis';

    const config = spawnSync('em-config', ['BINARYEN_ROOT'], { encoding: 'utf8' });
    if (config.status === 0) return path.join(config.stdout.trim(), 'bin/wasm-dis');

    throw new Error('wasm-dis not found (neither in PATH nor through em-config)');
}

function disassemble(bytes, output) {
    const wasm_dis = find_wasm_dis();
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'dump_wasm-'));
    try {
        const wasm_path = path.join(dir, 'patch.wasm');
        fs.writeFileSync(wasm_path, bytes);
        const args = ['-all', wasm_path, ...(output ? ['-o', output] : [])];
        const result = spawnSync(wasm_dis, args, { stdio: 'inherit' });
        if (result.error) throw result.error;
        // A signal (status null) is just the reader closing the pipe, e.g. `| head`.
        if (result.status) throw new Error(`wasm-dis exited with status ${result.status}`);
    } finally {
        fs.rmSync(dir, { recursive: true });
    }
}

async function main() {
    const { values, positionals } = parseArgs({
        allowPositionals: true,
        options: {
            output: { type: 'string', short: 'o' },
            'sample-rate': { type: 'string', short: 'r', default: '44100' },
            help: { type: 'boolean', short: 'h' },
        },
    });
    if (values.help) {
        console.log(usage());
        return;
    }
    if (positionals.length !== 1) throw new Error(usage());

    const sample_rate = Number(values['sample-rate']);
    if (!(sample_rate > 0)) throw new Error(`invalid sample rate: ${values['sample-rate']}`);

    const bytes = await compile(await to_compiler_json(positionals[0]), sample_rate);
    if (values.output?.endsWith('.wasm')) fs.writeFileSync(values.output, bytes);
    else disassemble(bytes, values.output);
}

try {
    await main();
} catch (e) {
    console.error(e.message);
    process.exitCode = 1;
}
