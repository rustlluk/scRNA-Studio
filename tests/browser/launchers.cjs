// Check the installed entry points. Playwright normally bypasses them to
// attach to Electron, so its workflow alone cannot check the default mode.
const assert = require('node:assert/strict');
const { execFileSync } = require('node:child_process');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');

const temp = fs.realpathSync(fs.mkdtempSync(path.join(os.tmpdir(), 'Studio launch ')));
try {
    for (const platform of ['linux', 'macos']) {
        const mac = platform === 'macos';
        const contents = path.join(temp, platform);
        const root = mac ? path.join(contents, 'Resources') : contents;
        const launcher = path.join(contents, mac ? 'MacOS/scRNAStudio' : 'launch');
        const electron = mac ? 'electron/Electron.app/Contents/MacOS/Electron' : 'electron/electron';
        fs.mkdirSync(path.dirname(launcher), {recursive: true});
        fs.mkdirSync(path.join(root, 'app/desktop'), {recursive: true});
        fs.copyFileSync(path.join(__dirname, '../../packaging', platform, 'launch'), launcher);
        fs.chmodSync(launcher, 0o755);
        for (const file of [electron, 'runtime/bin/Rscript']) {
            const binary = path.join(root, file);
            fs.mkdirSync(path.dirname(binary), {recursive: true});
            fs.writeFileSync(binary, '#!/bin/sh\nprintf "%s\\n" "$0" "$@"\n', {mode: 0o755});
        }
        const run = (...args) => execFileSync(launcher, args, {encoding: 'utf8'}).trimEnd().split('\n');
        const window = [path.join(root, electron), path.join(root, 'app/desktop')];
        const r = [path.join(root, 'runtime/bin/Rscript'), '--vanilla'];
        assert.deepEqual(run(), window);
        assert.deepEqual(run('--window'), window);
        for (const args of [['--browser'], ['--local'], ['--lan', '--port', '4040'], ['--port=4040'], ['--window', '--lan']]) {
            assert.deepEqual(run(...args), [...r, 'run-app.R', '--desktop', ...args]);
        }
        assert.deepEqual(run('--smoke', 'test script.R'), [...r, 'test script.R']);
    }
    console.log('Passed Linux and macOS launcher defaults, browser, network and smoke options.');
} finally {
    fs.rmSync(temp, {recursive: true, force: true});
}
