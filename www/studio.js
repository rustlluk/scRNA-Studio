// Startup splash loading screen lifecycle
(function () {
    let dismissed = false;
    let connected = false;
    let fallbackTimer = null;

    function setSplashStatus(text) {
        const el = document.getElementById("studio-splash-status");
        if (el) el.textContent = text;
    }

    function dismissSplash() {
        if (dismissed) return;
        dismissed = true;
        if (fallbackTimer) {
            clearTimeout(fallbackTimer);
            fallbackTimer = null;
        }
        const splash = document.getElementById("studio-splash");
        if (!splash) return;
        splash.classList.add("is-hidden");
        splash.setAttribute("aria-hidden", "true");
        document.dispatchEvent(new Event("studio:splash-dismissed"));
        setTimeout(() => { splash.remove(); }, 280);
    }

    function onConnected() {
        if (connected) return;
        connected = true;
        setSplashStatus("Initializing workspace…");
        if (!dismissed && !fallbackTimer) {
            fallbackTimer = setTimeout(dismissSplash, 650);
        }
    }

    document.addEventListener("DOMContentLoaded", () => {
        setSplashStatus("Connecting to R session…");
        if (window.Shiny?.shinyapp?.isConnected?.()) {
            onConnected();
        }
        if (window.$) {
            $(document).on("shiny:connected", onConnected);
            $(document).on("shiny:idle", () => {
                if (connected) dismissSplash();
            });
        }
    });

    document.addEventListener("shiny:connected", onConnected, { once: true });
    document.addEventListener("shiny:idle", () => {
        if (connected) dismissSplash();
    });

    // Safety fallback so splash can never block the interface if WebSocket stalls.
    setTimeout(dismissSplash, 8000);
})();

// Global prominent "R is working" banner for synchronous Shiny work and background R jobs
(function () {
    let shinyBusy = false;
    let bgJob = { active: false, title: "", detail: "" };
    let showTimer = null;
    let tickTimer = null;
    let startedAt = null;
    let visible = false;

    function splashVisible() {
        const splash = document.getElementById("studio-splash");
        return Boolean(splash && !splash.classList.contains("is-hidden"));
    }

    function formatElapsed(ms) {
        const secs = Math.max(0, Math.floor(ms / 1000));
        if (secs < 60) return secs + "s";
        const mins = Math.floor(secs / 60);
        const rem = secs % 60;
        return mins + "m " + String(rem).padStart(2, "0") + "s";
    }

    function updateElapsed() {
        const el = document.getElementById("studio-r-busy-elapsed");
        if (el && startedAt !== null) {
            el.textContent = formatElapsed(Date.now() - startedAt);
        }
    }

    function applyText() {
        const titleEl = document.getElementById("studio-r-busy-title");
        const detailEl = document.getElementById("studio-r-busy-detail");
        if (!titleEl || !detailEl) return;
        if (bgJob.active) {
            titleEl.textContent = bgJob.title || "R is running analysis…";
            detailEl.textContent = bgJob.detail || "Computing in R — results will appear automatically when ready.";
            return;
        }
        const renderingPlot = Boolean(document.querySelector(".shiny-plot-output.recalculating, .shiny-image-output.recalculating"));
        if (renderingPlot) {
            titleEl.textContent = "R is generating plots & figures…";
            detailEl.textContent = "Rendering updated figures in R. They will appear automatically when ready.";
        } else {
            titleEl.textContent = "R is working — generating outputs…";
            detailEl.textContent = "Computing in R. Plots, tables, and results will update automatically when ready.";
        }
    }

    function showBanner() {
        const banner = document.getElementById("studio-r-busy");
        const bar = document.getElementById("studio-r-top-bar");
        if (!banner || splashVisible()) return;
        applyText();
        if (!visible) {
            visible = true;
            startedAt = Date.now();
            updateElapsed();
            if (!tickTimer) {
                tickTimer = setInterval(() => {
                    updateElapsed();
                    if (!bgJob.active && shinyBusy) applyText();
                }, 1000);
            }
        }
        banner.hidden = false;
        if (bar) bar.hidden = false;
    }

    function hideBanner() {
        if (showTimer) {
            clearTimeout(showTimer);
            showTimer = null;
        }
        if (tickTimer) {
            clearInterval(tickTimer);
            tickTimer = null;
        }
        visible = false;
        startedAt = null;
        const banner = document.getElementById("studio-r-busy");
        const bar = document.getElementById("studio-r-top-bar");
        if (banner) banner.hidden = true;
        if (bar) bar.hidden = true;
    }

    function syncState() {
        if (bgJob.active) {
            if (showTimer) {
                clearTimeout(showTimer);
                showTimer = null;
            }
            showBanner();
            return;
        }
        if (shinyBusy) {
            if (visible) {
                applyText();
            } else if (!showTimer) {
                showTimer = setTimeout(() => {
                    showTimer = null;
                    if (shinyBusy || bgJob.active) showBanner();
                }, 220);
            }
            return;
        }
        hideBanner();
    }

    function onShinyBusy() {
        shinyBusy = true;
        syncState();
    }

    function onShinyIdle() {
        shinyBusy = false;
        syncState();
    }

    const registerBusyHandler = () => {
        if (!window.Shiny || typeof Shiny.addCustomMessageHandler !== "function") return;
        Shiny.addCustomMessageHandler("studio_r_busy", (msg) => {
            if (msg && msg.active) {
                bgJob = {
                    active: true,
                    title: String(msg.title || "R is running analysis…"),
                    detail: String(msg.detail || "Computing in R — results will appear automatically when ready.")
                };
            } else {
                bgJob = { active: false, title: "", detail: "" };
            }
            syncState();
        });
    };

    document.addEventListener("DOMContentLoaded", () => {
        if (window.$) {
            $(document).on("shiny:busy", onShinyBusy);
            $(document).on("shiny:idle", onShinyIdle);
            $(document).on("shiny:disconnected", () => {
                shinyBusy = false;
                bgJob = { active: false, title: "", detail: "" };
                hideBanner();
            });
        }
    });
    document.addEventListener("shiny:busy", onShinyBusy);
    document.addEventListener("shiny:idle", onShinyIdle);
    document.addEventListener("studio:splash-dismissed", syncState);

    if (window.Shiny && typeof Shiny.addCustomMessageHandler === "function") {
        registerBusyHandler();
    } else {
        document.addEventListener("shiny:connected", registerBusyHandler, { once: true });
    }
})();

document.addEventListener("click", (event) => {
    const navAction = event.target.closest(".studio-nav-action");
    if (navAction) {
        const sidebar = navAction.closest(".bslib-sidebar-layout");
        const toggle = sidebar?.querySelector(".collapse-toggle[aria-expanded=true]");
        if (toggle && window.matchMedia("(max-width: 767.98px)").matches) toggle.click();
        return;
    }
    const link = event.target.closest("[data-studio-view]");
    if (!link || !window.Shiny || !window.Shiny.shinyapp?.isConnected()) return;
    if (event.button !== 0 || event.metaKey || event.ctrlKey || event.shiftKey || event.altKey) return;
    event.preventDefault();
    Shiny.setInputValue("studio_navigate", link.dataset.studioView, { priority: "event" });
    const sidebar = link.closest(".bslib-sidebar-layout");
    const toggle = sidebar?.querySelector(".collapse-toggle[aria-expanded=true]");
    if (toggle && window.matchMedia("(max-width: 767.98px)").matches) toggle.click();
});

const answerFormatting = new Set([
    "A", "B", "BLOCKQUOTE", "BR", "CODE", "DEL", "EM", "H1", "H2", "H3", "H4", "H5", "H6",
    "HR", "I", "LI", "OL", "P", "PRE", "S", "STRONG", "TABLE", "TBODY", "TD", "TH", "THEAD", "TR", "UL"
]);

function appendAnswerContent(from, to) {
    for (const node of from.childNodes) {
        if (node.nodeType === Node.TEXT_NODE) {
            to.append(node.textContent);
            continue;
        }
        if (node.nodeType !== Node.ELEMENT_NODE) continue;
        if (node.tagName === "IMG") {
            to.append(node.getAttribute("alt") ?? "");
            continue;
        }
        if (!answerFormatting.has(node.tagName)) continue;
        const element = document.createElement(node.tagName);
        if (node.tagName === "A") {
            const href = node.getAttribute("href") ?? "";
            if (/^https?:\/\//i.test(href)) {
                element.href = href;
                element.target = "_blank";
                element.rel = "noopener noreferrer";
            }
        }
        if (node.tagName === "OL" && /^-?\d+$/.test(node.getAttribute("start") ?? "")) {
            element.setAttribute("start", node.getAttribute("start"));
        }
        if (node.tagName === "CODE" && /^language-[\w+-]+$/.test(node.className)) {
            element.className = node.className;
        }
        appendAnswerContent(node, element);
        to.append(element);
    }
}

function renderAnswerMarkdown(root) {
    if (!(root instanceof Element)) return;
    const selector = "[data-studio-markdown]";
    const answers = root.matches(selector) ? [root] : root.querySelectorAll(selector);
    for (const answer of answers) {
        // A template keeps model-authored elements inert while we copy text and formatting.
        const template = document.createElement("template");
        template.innerHTML = answer.getAttribute("data-studio-markdown");
        answer.removeAttribute("data-studio-markdown");
        answer.replaceChildren();
        appendAnswerContent(template.content, answer);
    }
}

document.addEventListener("DOMContentLoaded", () => {
    renderAnswerMarkdown(document.body);
    new MutationObserver((mutations) => {
        for (const mutation of mutations) {
            for (const node of mutation.addedNodes) renderAnswerMarkdown(node);
        }
    }).observe(document.body, { childList: true, subtree: true });

    $(document).on("shiny:bound", "select[data-studio-gene-selector], select[data-studio-server-selectize], select#counts-genes, select#bubble-genes, select#plots-x_gene, select#plots-y_gene", (event) => {
        Shiny.setInputValue(event.target.id + "_ready", true, { priority: "event" });
    });
    $(document).on("shiny:inputchanged", (event) => {
        if (event.name !== "workspace") return;
        document.querySelectorAll(".studio-nav-link").forEach((link) => {
            if (link.dataset.studioView === event.value) {
                link.setAttribute("aria-current", "page");
            } else {
                link.removeAttribute("aria-current");
            }
        });
        const main = document.querySelector(".studio-main");
        main?.closest(".main")?.scrollTo(0, 0);
    });
});

const studioFormControls = "input:not([type=hidden]), textarea, select";
const disableStudioAutofill = (field) => {
    field.setAttribute("autocomplete", "off");
    field.setAttribute("data-bwignore", "true");
};

// Selectize, DataTables, and the file picker can create additional controls in the browser.
const markStudioFields = (root) => {
    if (root instanceof Element && root.matches(studioFormControls)) disableStudioAutofill(root);
    root.querySelectorAll(studioFormControls).forEach(disableStudioAutofill);
};
new MutationObserver((mutations) => {
    for (const mutation of mutations) {
        for (const node of mutation.addedNodes) {
            if (node instanceof Element) markStudioFields(node);
        }
    }
}).observe(document.documentElement, { childList: true, subtree: true });

document.addEventListener("DOMContentLoaded", () => markStudioFields(document));
document.addEventListener("focus", (event) => {
    if (event.target instanceof Element && event.target.matches(studioFormControls)) {
        disableStudioAutofill(event.target);
    }
}, true);

document.addEventListener("click", (event) => {
    const button = event.target.closest("[data-code-editor]");
    if (!button || !window.Shiny?.shinyapp?.isConnected()) return;
    const editor = document.getElementById(button.dataset.codeEditor);
    if (!editor) return;
    const mode = button.dataset.codeMode;
    const code = mode === "selection"
        ? editor.value.slice(editor.selectionStart, editor.selectionEnd)
        : editor.value;
    Shiny.setInputValue(button.dataset.codeEvent, { code, mode, script: editor.value }, { priority: "event" });
});

document.addEventListener("click", (event) => {
    const button = event.target.closest("[data-studio-picker]");
    if (!button || !window.Shiny?.shinyapp?.isConnected()) return;
    if (button.hasAttribute("aria-pressed")) {
        button.closest(".studio-file-list").querySelectorAll("[aria-pressed]").forEach((row) => {
            row.setAttribute("aria-pressed", String(row === button));
        });
    }
    Shiny.setInputValue(button.dataset.studioPicker, button.dataset.entry, { priority: "event" });
});

document.addEventListener("click", (event) => {
    const action = event.target.closest("[data-studio-action]");
    if (action) document.getElementById(action.dataset.studioAction)?.click();
    const button = event.target.closest("[data-studio-ask]");
    if (!button || !window.Shiny) return;
    Shiny.setInputValue("studio_ask_parameter", { key: button.dataset.studioAsk, label: button.dataset.studioAskLabel },
                        { priority: "event" });
});

// Plot type visual picker cards
document.addEventListener("click", (event) => {
    const card = event.target.closest("[data-studio-plot-card]");
    if (!card || !window.Shiny) return;
    const inputId = card.dataset.studioPlotTarget;
    const value = card.dataset.studioPlotCard;
    const select = document.getElementById(inputId);
    if (select?.selectize) {
        select.selectize.setValue(value, false);
    } else if (select && window.$) {
        $(select).val(value).trigger("change");
    } else {
        Shiny.setInputValue(inputId, value, { priority: "event" });
    }
    card.closest(".studio-plot-picker")?.querySelectorAll("[data-studio-plot-card]").forEach((item) => {
        item.setAttribute("aria-pressed", String(item === card));
    });
});

// Guide & Reference AI prompt starter chips
document.addEventListener("click", (event) => {
    const chip = event.target.closest("[data-studio-ai-prompt]");
    if (!chip || !window.Shiny) return;
    Shiny.setInputValue("studio_ai_prompt", { prompt: chip.dataset.studioAiPrompt, ts: Date.now() },
                        { priority: "event" });
});

// Copy LAN URL chips & handle live network-mode restart reconnection
document.addEventListener("click", async (event) => {
    const btn = event.target.closest("[data-studio-copy]");
    if (!btn) return;
    const value = btn.dataset.studioCopy;
    try {
        await navigator.clipboard.writeText(value);
        const prev = btn.textContent;
        btn.textContent = "Copied";
        setTimeout(() => { btn.textContent = prev; }, 1400);
    } catch (e) {
        // Clipboard API may be unavailable on non-HTTPS LAN origins; leave selectable <code>
    }
});

(function () {
    const registerNet = () => {
        if (!window.Shiny) return;
        Shiny.addCustomMessageHandler("studio_reconnecting", (msg) => {
            const overlay = document.createElement("div");
            overlay.className = "studio-reconnect-overlay";
            const card = document.createElement("div");
            card.className = "studio-reconnect-card";
            const h = document.createElement("h3");
            h.textContent = msg.url ? "Restarting server & reconnecting..." : "Switched to Local only (127.0.0.1)";
            const p = document.createElement("p");
            p.textContent = msg.url
                ? `Switching to ${msg.lan ? "Local network (0.0.0.0)" : "Local only (127.0.0.1)"} on port ${msg.port}.`
                : "Remote connections have been closed. Reopen scRNA Studio on the host machine.";
            card.append(h, p);
            overlay.appendChild(card);
            document.body.appendChild(overlay);
            if (msg.url) {
                setTimeout(() => { window.location.replace(msg.url); }, 750);
            }
        });
    };
    if (window.Shiny && typeof Shiny.addCustomMessageHandler === "function") {
        registerNet();
    } else {
        document.addEventListener("shiny:connected", registerNet, { once: true });
    }
})();

// Interactive Plate Designer: click, Shift+Click, drag-brush, row/col headers, legend filter
(function () {
    let plateDrag = null;
    let lastAnchorPos = null;
    let savedScroll = null;

    function updateSelCounts(designer, count) {
        if (!designer) return;
        designer.querySelectorAll(".studio-plate-sel-count").forEach((el) => {
            el.textContent = String(count);
        });
    }

    function emitPlateSelection(grid) {
        if (!grid || !window.Shiny) return;
        const positions = Array.from(grid.querySelectorAll("input[type=checkbox]:checked"), (well) => well.value);
        Shiny.setInputValue(grid.dataset.studioPlateInput, { key: grid.dataset.studioPlateKey, positions },
                            { priority: "event" });
        updateSelCounts(grid.closest(".studio-plate-designer"), positions.length);
    }

    function applyCheckboxes(boxes, checked) {
        boxes.forEach((cb) => { cb.checked = checked; });
    }

    document.addEventListener("pointerdown", (event) => {
        const label = event.target.closest(".studio-plate-well");
        if (!label || event.button !== 0) return;
        const grid = label.closest("[data-studio-plate-input]");
        const cb = label.querySelector("input[type=checkbox]");
        if (!grid || !cb) return;
        event.preventDefault();

        const pos = Number(cb.value);
        const nCols = Number(grid.dataset.studioPlateCols || "1");
        if (event.shiftKey && lastAnchorPos !== null && Number.isFinite(pos)) {
            const mode = grid.dataset.studioRangeMode || "linear";
            const allBoxes = Array.from(grid.querySelectorAll("input[type=checkbox]"));
            if (mode === "rect" && nCols > 0) {
                const r1 = Math.floor((lastAnchorPos - 1) / nCols);
                const c1 = (lastAnchorPos - 1) % nCols;
                const r2 = Math.floor((pos - 1) / nCols);
                const c2 = (pos - 1) % nCols;
                const rMin = Math.min(r1, r2), rMax = Math.max(r1, r2);
                const cMin = Math.min(c1, c2), cMax = Math.max(c1, c2);
                allBoxes.forEach((box) => {
                    const p = Number(box.value);
                    const r = Math.floor((p - 1) / nCols);
                    const c = (p - 1) % nCols;
                    if (r >= rMin && r <= rMax && c >= cMin && c <= cMax) box.checked = true;
                });
            } else {
                const lo = Math.min(lastAnchorPos, pos);
                const hi = Math.max(lastAnchorPos, pos);
                allBoxes.forEach((box) => {
                    const p = Number(box.value);
                    if (p >= lo && p <= hi) box.checked = true;
                });
            }
            emitPlateSelection(grid);
            return;
        }

        const targetState = !cb.checked;
        cb.checked = targetState;
        lastAnchorPos = pos;
        plateDrag = { grid, targetState };
        grid.classList.add("is-dragging");
        emitPlateSelection(grid);
    });

    document.addEventListener("pointerenter", (event) => {
        if (!plateDrag) return;
        const label = event.target.closest?.(".studio-plate-well");
        if (!label) return;
        const grid = label.closest("[data-studio-plate-input]");
        if (grid !== plateDrag.grid) return;
        const cb = label.querySelector("input[type=checkbox]");
        if (cb && cb.checked !== plateDrag.targetState) {
            cb.checked = plateDrag.targetState;
            emitPlateSelection(grid);
        }
    }, true);

    document.addEventListener("pointerup", () => {
        if (!plateDrag) return;
        plateDrag.grid.classList.remove("is-dragging");
        plateDrag = null;
    });

    // Prevent native checkbox click from double-toggling after pointerdown handled it
    document.addEventListener("click", (event) => {
        const label = event.target.closest(".studio-plate-well");
        if (label && event.detail > 0) {
            event.preventDefault();
            return;
        }
        const rowHeader = event.target.closest("[data-plate-row-header]");
        if (rowHeader) {
            const grid = rowHeader.closest("[data-studio-plate-input]");
            const row = rowHeader.closest("tr");
            if (!grid || !row) return;
            const boxes = Array.from(row.querySelectorAll("input[type=checkbox]"));
            if (!boxes.length) return;
            const allChecked = boxes.every((b) => b.checked);
            applyCheckboxes(boxes, !allChecked);
            emitPlateSelection(grid);
            return;
        }
        const colHeader = event.target.closest("[data-plate-col-header]");
        if (colHeader) {
            const grid = colHeader.closest("[data-studio-plate-input]");
            const colIndex = colHeader.dataset.plateColHeader;
            if (!grid) return;
            const boxes = Array.from(grid.querySelectorAll(`td[data-plate-col="${colIndex}"] input[type=checkbox]`));
            if (!boxes.length) return;
            const allChecked = boxes.every((b) => b.checked);
            applyCheckboxes(boxes, !allChecked);
            emitPlateSelection(grid);
            return;
        }
        const allHeader = event.target.closest("[data-plate-all-header]");
        if (allHeader) {
            const grid = allHeader.closest("[data-studio-plate-input]");
            if (!grid) return;
            const boxes = Array.from(grid.querySelectorAll("input[type=checkbox]"));
            if (!boxes.length) return;
            const allChecked = boxes.every((b) => b.checked);
            applyCheckboxes(boxes, !allChecked);
            emitPlateSelection(grid);
            return;
        }
        const legendChip = event.target.closest("[data-plate-legend-positions]");
        if (legendChip) {
            const designer = legendChip.closest(".studio-plate-designer");
            const grid = designer?.querySelector("[data-studio-plate-input]");
            if (!grid) return;
            const wanted = new Set(legendChip.dataset.plateLegendPositions.split(",").filter(Boolean));
            grid.querySelectorAll("input[type=checkbox]").forEach((cb) => {
                cb.checked = event.shiftKey ? (cb.checked || wanted.has(cb.value)) : wanted.has(cb.value);
            });
            emitPlateSelection(grid);
        }
    });

    // Fallback for keyboard / screen-reader / programmatic checkbox change
    document.addEventListener("change", (event) => {
        const grid = event.target.closest("[data-studio-plate-input]");
        if (!grid || !event.target.matches("input[type=checkbox]") || !window.Shiny) return;
        emitPlateSelection(grid);
    });

    function snapshotScroll(designer) {
        if (!designer) return;
        const main = document.querySelector(".studio-shell > .bslib-sidebar-layout > .main");
        const plateScroll = designer.querySelector(".studio-plate-scroll");
        savedScroll = {
            mainTop: main ? main.scrollTop : null,
            winY: window.scrollY,
            plateTop: plateScroll ? plateScroll.scrollTop : null,
            plateLeft: plateScroll ? plateScroll.scrollLeft : null
        };
    }

    document.addEventListener("click", (event) => {
        const btn = event.target.closest(".studio-plate-designer button");
        if (btn) snapshotScroll(btn.closest(".studio-plate-designer"));
    }, true);

    document.addEventListener("DOMContentLoaded", () => {
        $(document).on("shiny:value", (event) => {
            if (typeof event.name === "string" && event.name.endsWith("plate_grid")) {
                lastAnchorPos = null;
                const designer = document.getElementById(event.name)?.closest(".studio-plate-designer");
                updateSelCounts(designer, 0);
                if (savedScroll) {
                    const s = savedScroll;
                    savedScroll = null;
                    requestAnimationFrame(() => {
                        const main = document.querySelector(".studio-shell > .bslib-sidebar-layout > .main");
                        const plateScroll = designer?.querySelector(".studio-plate-scroll");
                        if (main && s.mainTop !== null) main.scrollTop = s.mainTop;
                        if (plateScroll && s.plateTop !== null) { plateScroll.scrollTop = s.plateTop; plateScroll.scrollLeft = s.plateLeft; }
                        if (window.scrollY !== s.winY) window.scrollTo(window.scrollX, s.winY);
                    });
                }
            } else if (typeof event.name === "string" && event.name.endsWith("multi_editor_ui")) {
                requestAnimationFrame(() => {
                    const designer = document.getElementById(event.name)?.closest(".studio-plate-designer");
                    const grid = designer?.querySelector("[data-studio-plate-input]");
                    const applyAll = designer?.querySelector('input[type="checkbox"][id$="plate_apply_all"]')?.checked;
                    if (grid && !applyAll) {
                        const checkedCount = grid.querySelectorAll("input[type=checkbox]:checked").length;
                        updateSelCounts(designer, checkedCount);
                    }
                });
            }
        });
    });

    const registerHandler = () => {
        if (!window.Shiny) return;
        Shiny.addCustomMessageHandler("studio_plate_select", (msg) => {
            const grid = document.querySelector(`[data-studio-plate-input="${msg.input}"]`);
            if (!grid || (msg.key && grid.dataset.studioPlateKey !== msg.key)) return;
            const wanted = new Set((msg.positions || []).map(String));
            grid.querySelectorAll("input[type=checkbox]").forEach((cb) => {
                cb.checked = wanted.has(String(cb.value));
            });
            emitPlateSelection(grid);
        });
        Shiny.addCustomMessageHandler("studio_plate_sel_count", (msg) => {
            const target = msg.input ? document.getElementById(msg.input) : null;
            const designer = target?.closest(".studio-plate-designer") || document.querySelector(".studio-plate-designer");
            updateSelCounts(designer, msg.count ?? 0);
        });
        Shiny.addCustomMessageHandler("studio_plate_placeholders", (msg) => {
            if (!msg || typeof msg !== "object") return;
            Object.entries(msg).forEach(([id, text]) => {
                const el = document.getElementById(id);
                if (el) el.placeholder = String(text || "");
            });
        });
        Shiny.addCustomMessageHandler("studio_plate_range_mode", (msg) => {
            const grid = document.querySelector(`[data-studio-plate-input="${msg.input}"]`);
            if (grid && msg.mode) grid.dataset.studioRangeMode = String(msg.mode);
        });
    };
    if (window.Shiny && typeof Shiny.addCustomMessageHandler === "function") {
        registerHandler();
    } else {
        document.addEventListener("shiny:connected", registerHandler, { once: true });
    }
})();

document.addEventListener("input", (event) => {
    if (event.target.id !== "studio-help-search") return;
    const words = event.target.value.toLowerCase().trim().split(/\s+/).filter(Boolean);
    let matches = 0;
    document.querySelectorAll(".studio-help-parameters .studio-help-entry").forEach((entry) => {
        const haystack = (entry.textContent + " " + (entry.dataset.studioParam || "")).toLowerCase();
        entry.hidden = words.length > 0 && !words.every((word) => haystack.includes(word));
        if (!entry.hidden) matches++;
    });
    document.querySelectorAll(".studio-help-parameters .studio-help-group").forEach((group) => {
        const visible = group.querySelectorAll(".studio-help-entry:not([hidden])").length;
        group.hidden = visible === 0;
    });
    const emptyEl = document.getElementById("studio-help-empty");
    if (emptyEl) emptyEl.hidden = matches > 0;
});

document.addEventListener("DOMContentLoaded", () => {
    const toggle = document.getElementById("studio-theme");
    const applyTheme = (dark) => {
        document.documentElement.dataset.bsTheme = dark ? "dark" : "light";
        toggle.setAttribute("aria-pressed", String(dark));
    };
    let dark = false;
    try {
        dark = localStorage.getItem("scrna-studio-theme") === "dark";
    } catch (error) {
        // The appearance toggle still works when browser storage is disabled.
    }
    applyTheme(dark);
    toggle.addEventListener("click", () => {
        dark = !dark;
        applyTheme(dark);
        try {
            localStorage.setItem("scrna-studio-theme", dark ? "dark" : "light");
        } catch (error) {
            // Keep the new appearance for the current page.
        }
    });

    const canvas = document.querySelector(".studio-hero-plot");
    const context = canvas?.getContext("2d");
    if (!context) return;
    const groups = [
        { x: .28, y: .36, width: .083, height: .11, skew: -.48, color: "#bc9bff", size: 120 },
        { x: .52, y: .66, width: .10, height: .075, skew: .57, color: "#81e6dd", size: 148 },
        { x: .60, y: .25, width: .093, height: .072, skew: .33, color: "#8fadff", size: 95 },
        { x: .83, y: .45, width: .065, height: .116, skew: -.42, color: "#f6aaf0", size: 98 },
        { x: .80, y: .76, width: .053, height: .061, skew: .17, color: "#b8a5ff", size: 43 }
    ];
    // A deterministic illustration of a cellular embedding, independent of the loaded data.
    let seed = 431;
    const random = () => {
        seed = (1664525 * seed + 1013904223) >>> 0;
        return (seed + 1) / 4294967297;
    };
    const normal = () => ((random() + random() + random() + random()) - 2) * Math.sqrt(3);
    const points = groups.flatMap((group) => Array.from({ length: group.size }, () => {
        const horizontal = normal();
        return {
            x: group.x + horizontal * group.width,
            y: group.y + (normal() + group.skew * horizontal) * group.height,
            color: group.color,
            alpha: .22 + random() * .69,
            radius: .75 + random() * 1.65
        };
    }));
    new ResizeObserver(() => {
        const width = canvas.clientWidth;
        const height = canvas.clientHeight;
        if (!width || !height) return;
        const scale = window.devicePixelRatio || 1;
        canvas.width = width * scale;
        canvas.height = height * scale;
        context.scale(scale, scale);
        context.strokeStyle = "#b4a9f013";
        context.lineWidth = 1;
        for (let x = 26; x < width; x += 32) {
            context.beginPath();
            context.moveTo(x, 0);
            context.lineTo(x, height);
            context.stroke();
        }
        for (let y = 16; y < height; y += 32) {
            context.beginPath();
            context.moveTo(0, y);
            context.lineTo(width, y);
            context.stroke();
        }
        for (const point of points) {
            context.globalAlpha = point.alpha * Math.min(1, Math.max(0, point.x * 6));
            context.fillStyle = point.color;
            context.beginPath();
            context.arc(point.x * width, point.y * height, point.radius, 0, Math.PI * 2);
            context.fill();
        }
    }).observe(canvas);
});
