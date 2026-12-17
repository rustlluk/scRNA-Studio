const { spawn } = require('node:child_process');
const { existsSync } = require('node:fs');
const path = require('node:path');

const cwd = path.dirname(__dirname);
const root = path.dirname(cwd);
const bundled = path.basename(cwd) === 'app' && existsSync(path.join(root, 'runtime'));
const runtime = bundled ? root : process.env.SCRNA_STUDIO_RUNTIME;
const windows = process.platform === 'win32';

// Source builds can point at an extracted installer or use a restored native R.
// Packaged builds always use their own runtime, including for the web fallback.
function rCommand() {
    const env = { ...process.env };
    delete env.SCRNA_STUDIO_WINDOW_KEY;
    if (!runtime) return { file: 'Rscript', env };
    const home = path.join(runtime, 'runtime', process.platform === 'linux' ? 'lib/R' : '');
    const bin = path.join(runtime, 'runtime', windows ? 'bin/x64' : 'bin');
    for (const key of ['R_ENVIRON', 'R_ENVIRON_USER', 'R_PROFILE', 'R_PROFILE_USER', 'R_DEFAULT_PACKAGES', 'R_ARCH']) {
        delete env[key];
    }
    env.RHOME = env.R_HOME = home;
    env.R_LIBS = env.R_LIBS_SITE = env.R_LIBS_USER = path.join(runtime, 'library');
    if (windows) {
        delete env.Path;
        // shinyFiles uses Windows PowerShell to list drives on systems without WMIC.
        const system32 = path.join(process.env.SystemRoot, 'System32');
        env.PATH = [bin, system32, path.join(system32, 'WindowsPowerShell', 'v1.0'),
            process.env.SystemRoot, path.join(process.env.LOCALAPPDATA, 'Programs/Ollama')].join(';');
    } else {
        env.PATH = bin + ':/usr/bin:/bin:/usr/sbin:/sbin:/usr/local/bin';
    }
    if (process.platform === 'darwin') {
        env.FONTCONFIG_PATH = path.join(home, 'fontconfig/fonts');
        env.FONTCONFIG_FILE = path.join(env.FONTCONFIG_PATH, 'fonts.conf');
    } else if (process.platform === 'linux' && !env.FONTCONFIG_FILE && !existsSync('/etc/fonts/fonts.conf')) {
        env.FONTCONFIG_FILE = path.join(runtime, 'app/fonts.conf');
    }
    return { file: path.join(bin, windows ? 'Rscript.exe' : 'Rscript'), env };
}

function launch(key) {
    const { file, env } = rCommand();
    const options = { env, cwd, windowsHide: true, detached: !windows || !key,
        stdio: key ? ['ignore', 'pipe', 'pipe'] : 'ignore' };
    if (key) env.SCRNA_STUDIO_WINDOW_KEY = key;
    // A second AppImage mount keeps the browser server alive after desktop exit.
    if (!key && bundled && process.platform === 'linux' && env.APPIMAGE && env.APPDIR &&
        path.resolve(env.APPDIR, 'usr') === root) {
        // The runtime uses a deterministic extraction directory. Give the web
        // process its own so desktop cleanup cannot remove its R library.
        if (env.APPIMAGE_EXTRACT_AND_RUN || path.basename(env.APPDIR).startsWith('appimage_extracted_')) {
            return spawn('/bin/sh', ['-c', [
                'set -eu',
                'TMPDIR=$(mktemp -d)',
                'export TMPDIR',
                'trap \'rmdir "$TMPDIR" 2>/dev/null || true\' EXIT',
                '"$1" --appimage-extract-and-run --browser --local'
            ].join('\n'), 'studio-web', env.APPIMAGE], { ...options, cwd: '/' });
        }
        return spawn(env.APPIMAGE, ['--browser', '--local'], { ...options, cwd: '/' });
    }
    return spawn(file, ['--vanilla', 'run-app.R', ...(key ? ['--window'] : ['--desktop', '--local'])], options);
}

function terminate(child) {
    if (!child?.pid || child.exitCode !== null || child.signalCode !== null) return;
    if (windows) {
        spawn('taskkill.exe', ['/pid', String(child.pid), '/t', '/f'], { windowsHide: true, stdio: 'ignore' });
    } else {
        // Only this launch's detached process group, never another Studio instance.
        try { process.kill(-child.pid, 'SIGKILL'); } catch (e) { if (e.code !== 'ESRCH') throw e; }
    }
}

module.exports = { cwd, launch, terminate };
