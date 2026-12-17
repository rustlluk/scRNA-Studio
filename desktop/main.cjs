const { app, BrowserWindow, dialog, ipcMain, Menu, screen, session, shell } = require('electron');
const { randomBytes } = require('node:crypto');
const fs = require('node:fs');
const path = require('node:path');
const readline = require('node:readline');
const { cwd, launch, terminate } = require('./runtime.cjs');

app.setName('scRNA Studio');
const preferences = { sandbox: true, contextIsolation: true, nodeIntegration: false, devTools: false,
    partition: 'studio-window' };
const boundsFile = path.join(app.getPath('userData'), 'window.json');
let win, server, origin, timer, saving, stopping = false, handling = false;

function bounds() {
    try {
        const { x, y, width, height } = JSON.parse(fs.readFileSync(boundsFile, 'utf8'));
        if ([x, y, width, height].every(Number.isInteger) && screen.getAllDisplays().some(({ workArea: a }) =>
            x >= a.x && x + 120 <= a.x + a.width && y >= a.y && y + 60 <= a.y + a.height)) {
            return { x, y, width, height };
        }
    } catch { /* First launch or a corrupt preference. */ }
    const { width, height } = screen.getPrimaryDisplay().workAreaSize;
    return { width: Math.min(width, 1440), height: Math.min(height, 960) };
}

function rememberBounds() {
    try { fs.writeFileSync(boundsFile, JSON.stringify(win.getNormalBounds())); }
    catch (err) { console.warn('Could not save window size:', err.message); }
}

function openBrowser() {
    const web = launch();
    web.once('error', err => dialog.showErrorBox('Could not start the web app', err.message));
    web.unref();
}

function loadGuide(handout) {
    if (!origin) return;
    const guide = new BrowserWindow({ parent: win, width: 1100, height: 800, webPreferences: preferences });
    restrictNavigation(guide);
    guide.loadURL(origin + '/guide-slides.html' + (handout ? '?mode=handout' : ''));
}

function restrictNavigation(window) {
    function follow(url) {
        const dest = URL.parse(url);
        if (!dest) return;
        if (dest.origin === origin && dest.pathname === '/guide-slides.html') {
            loadGuide(dest.searchParams.get('mode') === 'handout');
        } else if (dest.protocol === 'https:' && !dest.username && !dest.password) {
            shell.openExternal(dest.href).catch(err => dialog.showErrorBox('Could not open link', err.message));
        }
    }
    const contents = window.webContents;
    contents.setWindowOpenHandler(({ url }) => { follow(url); return { action: 'deny' }; });
    contents.on('will-navigate', (event, url) => { event.preventDefault(); follow(url); });
    contents.on('will-redirect', event => event.preventDefault());
}

async function input(name, value) {
    if (!origin || URL.parse(win.webContents.getURL())?.origin !== origin) return false;
    return win.webContents.executeJavaScript(
        'if (!window.Shiny?.shinyapp?.isConnected()) throw Error("The R session is disconnected.");' +
        'Shiny.setInputValue(' + JSON.stringify(name) + ',' + JSON.stringify(value) + ',{priority:"event"});true');
}

async function openFile(kind) {
    const project = kind === 'resume';
    const reference = kind === 'reference';
    if (kind === 'counts' || reference) {
        const { response } = await dialog.showMessageBox(win, {
            message: reference ? 'Load reference counts' : 'Load count data',
            buttons: ['Open file…', 'Open folder…', 'Cancel'], cancelId: 2
        });
        if (response === 2) return;
        kind = response === 1 ? 'folder' : 'file';
    }
    const { canceled, filePaths } = await dialog.showOpenDialog(win, {
        title: project ? 'Resume a project' : reference ? 'Load reference' : 'Load data',
        properties: [kind === 'folder' ? 'openDirectory' : 'openFile'],
        filters: kind === 'folder' ? [] : project ? [{ name: 'Studio project', extensions: ['rds'] }] :
            [{ name: 'Count data', extensions: ['h5', 'hdf5', 'csv', 'tsv', 'rds'] }]
    });
    if (!canceled) await input(project ? 'import-resume_native' :
        reference ? 'integration-load_native' : 'import-load_native', filePaths[0]);
}

async function save() {
    const { canceled, filePath } = await dialog.showSaveDialog(win, {
        title: 'Save project', defaultPath: 'scrna-studio-project.rds',
        filters: [{ name: 'Studio project', extensions: ['rds'] }]
    });
    if (canceled) return false;
    if (!/\.rds$/i.test(filePath)) {
        dialog.showErrorBox('Cannot save project', 'Choose a filename ending in .rds.');
        return false;
    }
    // Wait for the atomic checkpoint write to finish, including on Save and Quit.
    const done = new Promise(resolve => { saving = resolve; });
    try {
        if (!await input('window_save', filePath)) return false;
        return await done;
    } finally { saving = null; }
}

function finish() {
    clearTimeout(timer);
    stopping = true;
    if (!win.isDestroyed()) { rememberBounds(); win.destroy(); }
    app.quit();
}

async function stop() {
    stopping = true;
    clearTimeout(timer);
    if (origin && server) {
        timer = setTimeout(() => { terminate(server); finish(); }, 6000);
        if (await input('confirm_quit', 1).catch(() => false)) return;
    }
    terminate(server);
    finish();
}

async function command(action) {
    if (handling || stopping || !win || win.isDestroyed()) return;
    handling = true;
    try {
        if (!origin || win.webContents.isLoadingMainFrame()) {
            if (action === 'quit') await stop();
            return;
        }
        const { loaded, busy } = await win.webContents.executeJavaScript(`({
            loaded: !!document.querySelector('#save_project')?.getClientRects().length,
            busy: !!document.querySelector('.studio-busy') || document.documentElement.classList.contains('shiny-busy')
        })`);
        if (action === 'quit' || action === 'browser') {
            const quit = action === 'quit';
            if (loaded || busy || !quit) {
                const buttons = [...(loaded ? ['Save project…'] : []), quit ? 'Discard and quit' : 'Start web app', 'Cancel'];
                const { response } = await dialog.showMessageBox(win, {
                    type: busy ? 'warning' : 'question', buttons, cancelId: buttons.length - 1,
                    message: quit ? 'Quit scRNA Studio?' : 'Start a separate browser session?',
                    detail: quit ? (busy ? 'R is working. Quitting will interrupt unfinished work. ' : '') +
                        'Save your project to keep your changes.' :
                        'The web app starts locally. Reopen a saved project there or enable LAN access in Network & Local Sharing. Closing this window leaves the web app running.'
                });
                if (response === buttons.length - 1 || (loaded && response === 0 && !await save())) return;
            }
            if (quit) await stop();
            else openBrowser();
        } else if (action === 'save' || action === 'export') {
            if (!loaded) await dialog.showMessageBox(win, { message: 'Open a project or load data first.' });
            else if (action === 'save') await save();
            else await win.webContents.executeJavaScript('document.getElementById("export_project").click()');
        } else if (['file', 'folder', 'counts', 'reference', 'resume'].includes(action)) {
            await openFile(action);
        }
    } catch (error) {
        if (!stopping) dialog.showErrorBox('Studio could not complete this action', error.message);
    } finally { handling = false; }
}

function menus() {
    const item = (label, action, accelerator) => ({ label, accelerator, click: () => command(action) });
    const quit = item('Quit scRNA Studio', 'quit', 'CmdOrCtrl+Q');
    const mac = process.platform === 'darwin';
    Menu.setApplicationMenu(Menu.buildFromTemplate([
        ...(mac ? [{ label: app.name, submenu: [{ role: 'about' }, { role: 'hide' }, quit] }] : []),
        { label: 'File', submenu: [
            item('Open project…', 'resume', 'CmdOrCtrl+O'),
            item('Open count file…', 'file'), item('Open count folder…', 'folder'),
            { type: 'separator' }, item('Save project as…', 'save', 'CmdOrCtrl+S'),
            item('Export project data…', 'export', 'CmdOrCtrl+Shift+E'),
            { type: 'separator' }, item('Start web app', 'browser'),
            { role: 'close' }, ...(!mac ? [quit] : [])
        ] },
        { role: 'editMenu' },
        { label: 'View', submenu: [{ role: 'resetZoom' }, { role: 'zoomIn' }, { role: 'zoomOut' }, { role: 'togglefullscreen' }] },
        { label: 'Help', submenu: [
            { label: 'Onboarding slides', click: () => loadGuide(false) },
            { label: 'Printable handout', click: () => loadGuide(true) }
        ] }
    ]));
}

async function failed(message) {
    if (stopping) return;
    clearTimeout(timer);
    saving?.(false);
    origin = null;
    const child = server;
    server = null;
    terminate(child);
    const { response } = await dialog.showMessageBox(win, {
        type: 'error', message: 'The desktop workspace could not stay connected to R.',
        detail: message, buttons: ['Retry', 'Start web app', 'Quit'], cancelId: 2
    });
    if (response === 0) start();
    else { if (response === 1) openBrowser(); finish(); }
}

async function start() {
    await win.loadFile(path.join(__dirname, 'start.html'));
    const key = randomBytes(32).toString('hex');
    const child = server = launch(key);
    let diagnostics = '';
    timer = setTimeout(() => failed('R did not start within two minutes.'), 120000);
    child.stderr.on('data', data => {
        diagnostics = (diagnostics + data).slice(-1800);
        if (process.env.STUDIO_TEST_DESKTOP === '1') console.error(data.toString().trimEnd());
    });
    child.once('error', error => { if (child === server) failed(error.message); });
    child.once('exit', () => {
        if (child !== server) return;
        if (stopping) finish();
        else failed(diagnostics || 'The private R process exited.');
    });
    readline.createInterface({ input: child.stdout }).on('line', line => {
        if (child !== server || stopping) return;
        if (line === 'STUDIO_SAVED' || line === 'STUDIO_SAVE_FAILED') {
            saving?.(line === 'STUDIO_SAVED');
            return;
        }
        if (origin || !/^STUDIO_READY http:\/\/127\.0\.0\.1:\d+$/.test(line)) return;
        origin = new URL(line.slice('STUDIO_READY '.length)).origin;
        // Never send the per-launch Shiny secret outside this process's exact origin.
        win.webContents.session.webRequest.onBeforeSendHeaders((details, callback) => {
            if (new URL(details.url.replace(/^ws:/, 'http:')).origin !== origin) return callback({ cancel: true });
            details.requestHeaders['Shiny-Shared-Secret'] = key;
            callback({ requestHeaders: details.requestHeaders });
        });
        win.loadURL(origin).then(() => clearTimeout(timer)).catch(error => {
            if (child === server) failed(error.message);
        });
    });
}

app.whenReady().then(() => {
    const privateSession = session.fromPartition(preferences.partition);
    privateSession.setPermissionRequestHandler((_contents, _permission, callback) => callback(false));
    privateSession.setPermissionCheckHandler(() => false);
    win = new BrowserWindow({ ...bounds(), minWidth: 800, minHeight: 560, title: app.name,
        icon: path.join(cwd, 'www/apple-touch-icon.png'), backgroundColor: '#f6f7fb',
        webPreferences: { ...preferences, preload: path.join(__dirname, 'preload.cjs') } });
    restrictNavigation(win);
    menus();
    ipcMain.on('studio-command', (event, action) => {
        if (origin && event.sender === win.webContents && event.senderFrame === win.webContents.mainFrame &&
            new URL(event.senderFrame.url).origin === origin) command(action);
    });
    win.on('close', event => { event.preventDefault(); command('quit'); });
    win.webContents.on('render-process-gone', () => { if (server) failed('The window stopped responding.'); });
    start();
});
app.on('before-quit', event => {
    if (win && !stopping) { event.preventDefault(); command('quit'); }
});
app.on('will-quit', () => terminate(server));
