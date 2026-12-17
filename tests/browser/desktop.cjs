const assert = require('node:assert/strict');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { execFileSync } = require('node:child_process');
const { once } = require('node:events');
const { setTimeout: delay } = require('node:timers/promises');
const { _electron: electron, chromium } = require('playwright-core');

const root = path.resolve(__dirname, '../..');
const temp = fs.mkdtempSync(path.join(os.tmpdir(), 'studio-window-'));
const project = path.join(temp, 'My checkpoint.rds');
const config = path.join(temp, 'network.json');
const prefs = '{"lan":true,"port":3838}';
fs.writeFileSync(config, prefs);
const capture = path.join(temp, 'capture');
const splash = path.join(temp, 'url');
fs.writeFileSync(capture, '#!/bin/sh\nprintf "%s" "$1" > "' + splash + '"\n', {mode: 0o700});

async function main() {
    const start = Date.now();
    const app = await electron.launch({
        executablePath: process.env.STUDIO_ELECTRON || require('../../desktop/node_modules/electron'),
        args: [process.env.STUDIO_DESKTOP || path.join(root, 'desktop'), '--user-data-dir=' + temp],
        env: { ...process.env, HOME: temp, SCRNA_STUDIO_NET_CONFIG: config, SCRNA_STUDIO_HOST: '0.0.0.0',
            R_BROWSER: capture, SCRNA_STUDIO_PORT: '' },
        timeout: 30000
    });
    // Playwright releases its Electron remote object when the window closes.
    // Retain the actual child so we can still observe its exit on fast shutdown.
    const child = app.process();
    const running = () => child.exitCode === null && child.signalCode === null;
    async function waitForExit() {
        if (running()) await once(child, 'exit', {signal: AbortSignal.timeout(15000)});
    }
    let browser, web;
    app.on('console', msg => console.log('Main:', msg.text()));
    try {
        const page = await app.firstWindow();
        page.on('pageerror', err => console.error(err));
        page.on('console', msg => { if (msg.type() === 'error') console.error(msg.text()); });
        await app.evaluate(({ dialog }) => {
            dialog.showMessageBox = async (_window, settings) => {
                console.log('Dialog: ' + JSON.stringify(settings));
                return { response: settings.cancelId };
            };
            dialog.showErrorBox = (title, detail) => console.error(title, detail);
        });
        // Allow the packaged R runtime its full two-minute startup deadline.
        await page.locator('#open_network').waitFor({ timeout: 130000 });
        console.log('Desktop ready in ' + (Date.now() - start) + ' ms at ' + page.url());
        const url = new URL(page.url());
        assert.equal(url.hostname, '127.0.0.1');
        assert.equal(await page.evaluate(() => typeof window.require), 'undefined');
        assert.equal((await fetch(url)).ok, false);
        await page.click('#open_network');
        await page.locator('#start_web').waitFor();
        assert.equal(await page.locator('#apply_network_mode').count(), 0);
        if (process.env.STUDIO_SCREENSHOT) {
            const id = await app.evaluate(({ BrowserWindow }) =>
                BrowserWindow.getAllWindows()[0].getNativeWindowHandle().readUInt32LE(0));
            await delay(500);
            execFileSync('import', ['-window', String(id), process.env.STUDIO_SCREENSHOT]);
        }
        if (process.platform === 'linux') {
            await app.evaluate(({ dialog }) => { dialog.showMessageBox = async () => ({ response: 0 }); });
            await page.click('#start_web');
            for (let i = 0; i < 80 && !fs.existsSync(splash); i++) await delay(200);
            browser = await chromium.launch();
            web = await browser.newPage();
            await web.goto(fs.readFileSync(splash, 'utf8'));
            await web.locator('#open_network').waitFor();
            assert.notEqual(new URL(web.url()).port, url.port);
            assert.match(await web.locator('#open_network').innerText(), /Local only/);
        } else await page.getByRole('button', { name: 'Close', exact: true }).last().click();
        assert.equal(fs.readFileSync(config, 'utf8'), prefs);
        await page.click('#import-demo');
        await page.getByText('PBMC 3k Guided Tour', {exact: true}).waitFor();
        await page.locator('.studio-nav-link[data-studio-view="qc"]').click();
        await page.click('#qc-preset_10x');
        await page.waitForFunction(() => document.getElementById('qc-max_features')?.value === '2500');
        await page.click('#qc-apply');
        await page.locator('#project_status').getByText('QC applied').waitFor();
        const status = await page.locator('#project_status').innerText();
        await app.evaluate(({ dialog }, filePath) => {
            dialog.showSaveDialog = async () => ({ canceled: false, filePath });
            dialog.showOpenDialog = async () => ({ canceled: false, filePaths: [filePath] });
        }, project);
        await page.click('#save_project');
        await page.getByText('Saved My checkpoint.rds').waitFor();
        assert.ok(fs.statSync(project).size > 1000);
        const fromBrowser = path.join(temp, 'from-browser.rds');
        if (web) {
            await web.evaluate(() => Shiny.setInputValue('import-resume', {
                root: 'Home', files: [['My checkpoint.rds']]
            }, {priority: 'event'}));
            await web.locator('#project_status').getByText('QC applied').waitFor();
            assert.equal(await web.locator('#project_status').innerText(), status);
            const download = web.waitForEvent('download');
            await web.click('#save_project');
            await (await download).saveAs(fromBrowser);
        }
        await app.evaluate(({ BrowserWindow }, folder) => {
            BrowserWindow.getAllWindows()[0].webContents.session.on('will-download', (_event, item) => {
                item.setSavePath(folder + '/' + item.getFilename());
            });
        }, temp);
        await page.click('#export_project');
        await page.click('#export_metadata');
        const csv = path.join(temp, 'cell-metadata.csv');
        for (let i = 0; i < 80 && !fs.existsSync(csv); i++) await delay(150);
        assert.ok(fs.readFileSync(csv, 'utf8').trim().split('\n').length > 2000);
        await page.getByRole('button', {name:'Done', exact:true}).last().click();
        await page.locator('.studio-nav-link[data-studio-view="home"]').click();
        await app.evaluate(({ dialog }, folder) => {
            dialog.showMessageBox = async () => ({ response: 1 });
            dialog.showOpenDialog = async () => ({ canceled: false, filePaths: [folder] });
        }, path.join(root, 'tests/browser/plate'));
        await page.click('#import-load_home');
        await page.locator('#import-apply_barcode_labels').waitFor();
        await app.evaluate(({ dialog }, filePath) => {
            dialog.showMessageBox = async (_window, settings) => ({ response: settings.cancelId });
            dialog.showOpenDialog = async () => ({ canceled: false, filePaths: [filePath] });
        }, web ? fromBrowser : project);
        await page.click('#import-resume');
        await page.locator('#project_status').getByText('QC applied').waitFor();
        assert.equal(await page.locator('#project_status').innerText(), status);
        await page.locator('.studio-nav-link[data-studio-view="home"]').click();
        console.log('Passed private startup, PBMC QC and native save/reopen.');
        const guideOpened = app.waitForEvent('window');
        await page.locator('a[href="guide-slides.html?mode=handout"]').first().click();
        const guide = await guideOpened;
        await guide.locator('body.is-handout').waitFor();
        assert.equal(await guide.locator('.slide').count(), 16);
        const pdfSize = await app.evaluate(async ({ BrowserWindow }) => {
            const window = BrowserWindow.getAllWindows().find(w => w.webContents.getURL().includes('mode=handout'));
            return (await window.webContents.printToPDF({ printBackground: true })).length;
        });
        assert.ok(pdfSize > 10000);
        await guide.close();
        await app.evaluate(({ BrowserWindow }) => BrowserWindow.getAllWindows()[0].close());
        await page.locator('#project_status').getByText('QC applied').waitFor();
        await app.evaluate(({ dialog, BrowserWindow }, filePath) => {
            dialog.showMessageBox = async () => ({ response: 0 });
            dialog.showSaveDialog = async () => ({ canceled: false, filePath });
            BrowserWindow.getAllWindows()[0].close();
        }, path.join(temp, 'missing', 'error.rds'));
        await page.getByText(/Could not save project/).waitFor();
        const end = page.waitForEvent('close', {timeout: 15000});
        await app.evaluate(({ dialog }, filePath) => {
            dialog.showSaveDialog = async () => ({ canceled: false, filePath });
        }, path.join(temp, 'quit.rds'));
        await page.click('#quit_studio');
        await end;
        assert.ok(fs.existsSync(path.join(temp, 'quit.rds')));
        await waitForExit();
        assert.equal(child.exitCode, 0);
        await assert.rejects(fetch(url));
        console.log('Passed handout PDF, cancelled quit, failed save, save on quit and server shutdown.');
        if (web) {
            await web.click('#open_network');
            await web.locator('#apply_network_mode').waitFor();
            assert.equal(await web.locator('#start_web').count(), 0);
            await web.getByRole('button', {name:'Close', exact:true}).last().click();
            console.log('Passed independent browser server after desktop exit.');
        }
    } finally {
        if (running()) {
            await app.evaluate(({ app }) => app.exit(1)).catch(() => {});
            await waitForExit();
        }
        if (web) {
            await web.click('#quit_studio', { timeout: 3000 }).catch(() => {});
            await web.click('#confirm_quit', { timeout: 3000 }).catch(() => {});
        }
        await browser?.close();
    }
}

main().catch(error => { console.error(error); process.exitCode = 1; })
    // Chromium helpers may hold profile files briefly after Electron exits on Windows.
    .finally(() => fs.promises.rm(temp, {recursive: true, force: true, maxRetries: 10, retryDelay: 200}))
    .catch(error => { console.error('Desktop test cleanup failed:', error); process.exitCode = 1; });
