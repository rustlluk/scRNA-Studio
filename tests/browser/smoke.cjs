const assert = require('node:assert/strict');
const { execFileSync } = require('node:child_process');
const path = require('node:path');
const { setTimeout: delay } = require('node:timers/promises');
const { chromium } = require('playwright-core');

const root = path.resolve(__dirname, '../..');
const docker = (...args) => execFileSync('docker', args, { encoding: 'utf8' }).trim();

async function ready(url) {
    // Poll a static asset so slow first-time Sass compilation cannot queue
    // a second full page render behind each timed-out probe.
    for (let i = 0; i < 90; i++) {
        const response = await fetch(url + '/favicon.svg', { signal: AbortSignal.timeout(2000) }).catch(() => null);
        if (response?.ok) return;
        await delay(500);
    }
    throw new Error('Studio failed to start');
}

async function checkLoadingBanner(page) {
    const banner = page.locator('#studio-r-busy');
    const title = banner.locator('#studio-r-busy-title');
    const detail = banner.locator('#studio-r-busy-detail');
    const progress = job => page.evaluate(message =>
        Shiny.shinyapp.dispatchMessage(JSON.stringify({ custom: { studio_r_busy: message } })), job);

    await banner.waitFor({ state: 'hidden' });
    await page.evaluate(() => {
        // A plot waiting on a different tab must not label a general workspace update.
        const plot = document.createElement('div');
        plot.id = 'test-hidden-plot';
        plot.hidden = true;
        plot.className = 'shiny-plot-output recalculating';
        document.body.appendChild(plot);
        document.dispatchEvent(new Event('shiny:busy'));
    });
    await banner.waitFor({ timeout: 5000 });
    assert.equal(await title.innerText(), 'Loading…');
    assert.ok(await detail.isHidden());
    await progress({ active: true, title: 'R is running Clustering…', detail: 'Step 1/3 · PCA' });
    assert.equal(await title.innerText(), 'R is running Clustering…');
    assert.equal(await detail.innerText(), 'Step 1/3 · PCA');
    await progress({ active: false });
    assert.equal(await title.innerText(), 'Loading…');
    assert.ok(await detail.isHidden());
    await page.evaluate(() => {
        document.getElementById('test-hidden-plot').remove();
        document.dispatchEvent(new Event('shiny:idle'));
    });
    await banner.waitFor({ state: 'hidden' });
    console.log('Passed general loading, hidden plots and task-specific progress.');
}

async function checkStudio(page, url) {
    const errors = [];
    page.on('pageerror', err => errors.push(err.message));
    const find = selector => page.locator(selector);
    const visit = view => find('.studio-nav-link[data-studio-view="' + view + '"]').click();
    await page.goto(url, { timeout: 60000 });
    await page.waitForFunction(() => !document.getElementById('studio-splash') || document.getElementById('studio-splash').classList.contains('is-hidden'));
    await find('#sidebar_local_help').click();
    const aiDrawer = find('.studio-local-help');
    await aiDrawer.waitFor();
    await page.getByRole('button', { name: 'Close', exact: true }).last().click();
    await aiDrawer.waitFor({state: 'hidden'});
    console.log('Passed startup splash dismissal and left-sidebar Local AI Help drawer.');
    await checkLoadingBanner(page);

    await find('#open_network').click();
    const modal = find('.studio-network-modal');
    await modal.waitFor();
    assert.match(await modal.innerText(), /Local only/);
    assert.match(await modal.innerText(), /\.\/dev app --lan/);
    assert.equal(await find('#apply_network_mode').count(), 0);
    await page.getByRole('button', { name: 'Close', exact: true }).last().click();
    await modal.waitFor({state: 'hidden'});
    console.log('Passed local network dialog without changing network access.');

    await visit('help');
    await find('a[data-value=parameters]').click();
    const search = find('#studio-help-search');
    await search.fill('plate_range_mode');
    await find('[data-studio-param=plate_range_mode]').waitFor();
    assert.equal(await find('.studio-help-parameters .studio-help-entry:visible').count(), 1);
    await search.fill('no-such-parameter-123');
    await find('#studio-help-empty').waitFor();
    await find('a[data-value=faq]').click();
    await find('.studio-faq-list .studio-help-entry').first().waitFor();
    console.log('Passed parameter search, empty state and FAQ isolation.');

    await visit('home');
    await find('#import-demo').click();
    await page.getByText('PBMC 3k Guided Tour', { exact: true }).waitFor();
    await visit('qc');
    await find('#qc-preset_10x').click();
    await page.waitForFunction(() => document.querySelector('#qc-max_features')?.value === '2500'
        && document.querySelector('#qc-max_mito')?.value === '5');
    await find('#qc-apply').click();
    await find('#project_status').getByText('QC applied').waitFor();
    await visit('cluster');
    await find('#cluster-run').waitFor();
    console.log('Passed the PBMC demo, QC preset and transition to clustering.');

    await visit('home');
    await find('#import-load_home').click();
    for (const folder of ['tests', 'browser', 'plate']) {
        await find('.studio-file-row').getByText(folder, {exact: true}).click();
    }
    await find('.studio-file-row').getByText('mapping.csv', {exact: true}).waitFor();
    await page.getByRole('button', {name: 'Open this folder'}).click();
    await find('#import-apply_barcode_labels').click();
    const wells = find('.studio-plate-well');
    await wells.nth(5).waitFor();
    async function selected(positions) {
        await page.waitForFunction(expected => {
            const values = [...document.querySelectorAll('.studio-plate-well input:checked')].map(cb => +cb.value);
            return String(values) === String(expected) &&
                document.querySelector('.studio-plate-sel-count')?.textContent === String(expected.length);
        }, positions);
    }
    await wells.first().hover();
    await page.mouse.down();
    await wells.nth(1).hover();
    await page.mouse.up();
    await selected([1, 2]);
    await wells.nth(4).click({ modifiers: ['Shift'] });
    await selected([1, 2, 3, 4, 5]);
    await find('#import-sel_clear').click();
    await selected([]);
    await find('#import-plate_range').fill('A1:B2');
    await selected([1, 2, 3, 4, 5]);
    await find('#import-plate_range_mode').evaluate(el => el.selectize.setValue('rect'));
    await selected([1, 2, 4, 5]);
    await find('#import-plate_range').fill('');
    await selected([]);
    await wells.first().click();
    await wells.nth(4).click({ modifiers: ['Shift'] });
    await selected([1, 2, 4, 5]);
    console.log('Passed barcode mapping, brush, Shift-click and linear/rectangular ranges.');

    await visit('plots');
    for (const type of ['scatter', 'dot', 'histogram']) {
        const card = find('[data-studio-plot-card="' + type + '"]');
        await card.click();
        await page.waitForFunction(value => document.querySelector('#plots-plot_type')?.value === value, type);
        assert.equal(await card.getAttribute('aria-pressed'), 'true');
        assert.equal(await find('[data-studio-plot-card][aria-pressed=true]').count(), 1);
        await find('#bubble-panel').waitFor({state: type === 'dot' ? 'visible' : 'hidden'});
    }
    assert.deepEqual(errors, []);
    assert.equal(await find('.shiny-output-error:visible, #shiny-disconnected-overlay:visible').count(), 0);
    console.log('Passed plot picker and panel switching.');

    await page.goto(url + '/guide-slides.html');
    assert.equal(await find('.slide').count(), 16);
    await page.keyboard.press('ArrowRight');
    assert.equal(await find('#slide-counter').innerText(), '2 / 16');
    await page.goto(url + '/guide-slides.html?mode=handout');
    assert.equal(await find('body.is-handout .slide:visible').count(), 16);
    assert.deepEqual(errors, []);
    console.log('Passed the onboarding slides and printable handout.');
}

async function main() {
    // Use a clean, disposable instance and a random loopback port. Never point
    // this test at a user's session or their Ollama models.
    const id = docker('run', '-d', '--rm', '--init', '--user', process.getuid() + ':' + process.getgid(),
        '-p', '127.0.0.1::3838', '-e', 'SCRNA_STUDIO_CONTAINER=1', '-e', 'SCRNA_STUDIO_HOST=0.0.0.0',
        '-e', 'XDG_CACHE_HOME=/tmp/scrna-studio-cache',
        '--mount', 'type=bind,src=' + root + ',dst=/workspace,readonly',
        'scrna-studio-dev', 'Rscript', '--vanilla', 'run-app.R');
    let browser;
    try {
        const url = 'http://' + docker('port', id, '3838/tcp');
        await ready(url);
        browser = await chromium.launch();
        const page = await browser.newPage({ viewport: { width: 1500, height: 950 } });
        await checkStudio(page, url);
    } catch (error) {
        console.error(docker('logs', '--tail', '30', id));
        throw error;
    } finally {
        docker('stop', '--timeout', '3', id);
        await browser?.close();
    }
}
main().catch(error => { console.error(error); process.exitCode = 1; });
