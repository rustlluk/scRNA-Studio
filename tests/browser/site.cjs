const assert = require('node:assert/strict');
const path = require('node:path');
const fs = require('node:fs');
const { chromium } = require('playwright-core');

const dist = path.resolve(__dirname, '../../website/dist');
const site = 'http://localhost/scRNA-Studio/';
const releases = 'https://github.com/rustlluk/scRNA-Studio/releases';
const assets = [
    'scrna-studio-2.3.4-windows-x64.exe',
    'scrna-studio-2.3.4-macos-arm64.dmg',
    'scrna-studio-2.3.4-macos-x86_64.dmg',
    'scrna-studio_2.3.4_amd64.deb',
    'scRNA-Studio-2.3.4-x86_64.AppImage',
    'SHA256SUMS.txt',
].map(name => ({ name, browser_download_url: `${releases}/download/v2.3.4/${name}` }));

async function checkDownloads(page) {
    await page.getByText('Latest release v2.3.4 on GitHub').waitFor();
    assert.equal(await page.locator('.studio-downloads .studio-beta-label').innerText(), 'Beta');
    const cards = page.locator('.studio-dl-card');
    assert.equal(await cards.filter({ hasText: 'macOS 14+' }).count(), 2);
    assert.equal(await cards.filter({ hasText: 'Download .dmg' }).count(), 2);
    assert.equal(await cards.filter({ hasText: '22.04 / 24.04' }).count(), 1);
    assert.deepEqual(await cards.evaluateAll(links => links.map(link => link.href)),
        assets.slice(0, 5).map(asset => asset.browser_download_url));
    assert.equal(await page.getByRole('link', { name: 'SHA256SUMS.txt' }).getAttribute('href'),
        assets[5].browser_download_url);
}

async function checkBetaBanner(page) {
    const banner = page.locator('.studio-beta-banner');
    assert.equal(await banner.count(), 1, page.url());
    assert.ok(await banner.isVisible());
    assert.match(await banner.innerText(), /scRNA Studio is in beta/);
    assert.ok(await banner.evaluate(el => el.scrollWidth <= el.clientWidth &&
        el.getBoundingClientRect().right <= innerWidth + 1));
    assert.equal(await banner.getByText('GitHub').getAttribute('href'),
        'https://github.com/rustlluk/scRNA-Studio/issues/new');
    assert.equal(await banner.getByText('email').getAttribute('href'), 'mailto:lukas.rustler@fel.cvut.cz');
}

async function main() {
    assert.ok(fs.existsSync(path.join(dist, 'index.html')), 'Build website/ before running this check.');
    const browser = await chromium.launch();
    try {
        const page = await browser.newPage();
        const errors = [];
        page.on('pageerror', err => errors.push(err.message));
        // Serve the production output at its actual Pages base path without a
        // network listener or requests to the public site.
        await page.route('**/*', route => {
            const url = route.request().url();
            if (!url.startsWith(site)) return route.abort();
            const file = path.resolve(dist, decodeURIComponent(url.slice(site.length).split('?')[0]));
            if (file !== dist && !file.startsWith(dist + path.sep)) return route.abort();
            const asset = fs.statSync(file, { throwIfNoEntry: false })?.isDirectory() ?
                path.join(file, 'index.html') : file;
            if (fs.existsSync(asset)) return route.fulfill({ path: asset });
            errors.push(url);
            return route.abort();
        });

        const api = 'https://api.github.com/repos/rustlluk/scRNA-Studio/releases/latest';
        await page.route(api, route => route.fulfill({ json: { tag_name: 'v2.3.4', assets } }));
        await page.route(api, route => route.fulfill({ json: { tag_name: 'v2026-12-16', assets: [] } }), { times: 1 });
        await page.route(api, route => route.fulfill({ status: 404 }), { times: 1 });
        await page.goto(site);
        await page.getByText(/Public downloads will be available/).waitFor();
        assert.equal(await page.locator('.hero .actions a.primary').getAttribute('href'), '#downloads');
        assert.equal(await page.locator(`.studio-dl-card[href="${releases}/latest"]`).count(), 5);
        await page.reload();
        await page.getByText('No desktop installers are attached to this release yet.').waitFor();
        assert.equal(await page.locator('[data-file="SHA256SUMS.txt"]').getAttribute('href'), null);
        await page.reload();
        await checkDownloads(page);
        const heroHref = await page.locator('.hero .actions a.primary').getAttribute('href');
        assert.ok(heroHref === '#downloads' || assets.slice(0, 5).some(asset => asset.browser_download_url === heroHref),
            'Hero button should link directly to an installer or #downloads, not GitHub: ' + heroHref);
        assert.notEqual(heroHref, releases + '/latest');

        // Verify Windows visitors get a direct .exe link on the hero primary button
        const winCtx = await browser.newContext({
            userAgent: 'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/130.0.0.0 Safari/537.36',
        });
        try {
            const winPage = await winCtx.newPage();
            await winPage.route('**/*', route => {
                const url = route.request().url();
                if (url === api) return route.fulfill({ json: { tag_name: 'v2.3.4', assets } });
                if (!url.startsWith(site)) return route.abort();
                const file = path.resolve(dist, decodeURIComponent(url.slice(site.length).split('?')[0]));
                if (file !== dist && !file.startsWith(dist + path.sep)) return route.abort();
                const asset = fs.statSync(file, { throwIfNoEntry: false })?.isDirectory() ?
                    path.join(file, 'index.html') : file;
                return fs.existsSync(asset) ? route.fulfill({ path: asset }) : route.abort();
            });
            await winPage.goto(site);
            await winPage.waitForFunction(() => document.querySelector('.hero .actions a.primary')?.dataset.directDownload === 'true');
            const winHero = winPage.locator('.hero .actions a.primary');
            assert.equal(await winHero.getAttribute('href'), assets[0].browser_download_url);
            assert.match(await winHero.innerText(), /Download for Windows \(\.exe\)/);
            assert.equal(await winPage.locator('.studio-dl-card.is-recommended[data-platform="windows"]').count(), 1);
        } finally {
            await winCtx.close();
        }
        for (const tab of await page.locator('.studio-gallery-tab').all()) {
            await tab.click();
            await page.locator('[data-gallery-img]').evaluate(image => image.decode());
            assert.equal(await page.locator('[data-gallery-img]').getAttribute('alt'),
                await tab.getAttribute('data-shot-alt'));
        }
        await page.setViewportSize({ width: 375, height: 812 });
        await checkBetaBanner(page);
        assert.ok(await page.locator('.studio-download-grid').evaluate(grid =>
            grid.scrollWidth <= grid.clientWidth && grid.getBoundingClientRect().right <= innerWidth));
        await page.setViewportSize({ width: 1280, height: 800 });
        await page.getByText('How to install unsigned builds').click();
        await page.locator('#desktop-installers').waitFor();
        await checkDownloads(page);
        const intro = await page.locator('#how-studio-opens').evaluate(heading => {
            const tabs = document.querySelector('[role=tablist]');
            const section = document.createRange();
            section.setStartAfter(heading);
            section.setEndBefore(tabs);
            return section.toString();
        });
        assert.match(intro, /opens in its own desktop window/);
        assert.match(intro, /work offline/);
        assert.doesNotMatch(intro, /browser|preview/i);
        const instructions = page.getByRole('tabpanel').filter({visible: true});
        assert.match(await instructions.innerText(), /Start → scRNA Studio or use the desktop shortcut/);
        await page.getByText('Run anyway', { exact: true }).waitFor();
        await page.getByRole('tab', { name: /macOS/ }).click();
        await page.getByText(/drag scRNA Studio\.app to the Applications/i).waitFor();
        await page.getByText('Open Anyway', { exact: true }).waitFor();
        await page.getByText(/Studio requires macOS 14/).waitFor();
        assert.match(await instructions.innerText(), /open scRNA Studio from Applications/);
        await page.getByRole('tab', { name: /Ubuntu/ }).click();
        await page.getByText(/Both packages target Ubuntu 22.04 and 24.04/).waitFor();
        assert.match(await instructions.innerText(), /from Applications or run scrna-studio\./);
        assert.doesNotMatch(await instructions.innerText(), /--window|preview/i);
        await page.locator('#optional-browser-access').waitFor();
        await page.getByText('File → Start web app', { exact: true }).first().waitFor();
        await page.getByText(/Open the browser directly if/).click();
        await page.getByText('scrna-studio --browser', { exact: true }).waitFor();
        assert.match(await page.locator('main').innerText(), /Start → scRNA Studio \(Browser\)/);
        await page.getByText('Check the SHA-256 hash', { exact: true }).click();
        await page.locator('#installer-checks').waitFor();
        assert.equal(page.url(), site + 'guides/verification/#installer-checks');
        assert.match(await page.locator('main').innerText(), /\.\/dev eval qwen3\.5:4b/);
        await page.goto(site + 'guides/faq/');
        await page.getByRole('heading', { name: /Which computers can run the desktop app/ }).waitFor();
        assert.match(await page.locator('main').innerText(), /open the desktop window by default/);
        await page.goto(site + 'guides/analysis-handbook/');
        await page.getByText('Review the draft', { exact: true }).click();
        await page.locator('#review-an-r-draft-or-gene-gate').waitFor();
        assert.match(await page.locator('main').innerText(), /Fill population gene rules/);
        await page.getByText('test a model on known examples', { exact: true }).click();
        await page.locator('#local-model-checks').waitFor();
        assert.equal(page.url(), site + 'guides/verification/#local-model-checks');
        for (const section of ['getting-started', 'examples', 'guides']) {
            for (const entry of fs.readdirSync(path.join(dist, section), { withFileTypes: true })) {
                if (!entry.isDirectory()) continue;
                await page.goto(site + section + '/' + entry.name + '/');
                await checkBetaBanner(page);
                await page.setViewportSize({ width: 375, height: 812 });
                await checkBetaBanner(page);
                await page.setViewportSize({ width: 1280, height: 800 });
            }
        }
        assert.deepEqual(errors, []);
        console.log('Passed beta banners, installer availability and links, platform instructions, checksums, draft review and model verification.');
    } finally {
        await browser.close();
    }
}

main().catch(error => { console.error(error); process.exitCode = 1; });
