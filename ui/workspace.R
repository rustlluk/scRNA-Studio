studio_icon <- function(name) shiny::icon(name, "fa-fw")

studio_link <- function(label, view, target = paste0("#", view, "-panel"), class = "btn btn-outline-secondary") {
    tags$a(class = class, href = target, "data-studio-view" = view, label)
}

studio_sidebar_link <- function(label, view, icon) {
    tags$a(class = "studio-nav-link", href = if (view == "home") "#studio-home" else paste0("#", view, "-panel"),
           "data-studio-view" = view, "aria-current" = if (view == "home") "page",
           studio_icon(icon), tags$span(label),
           if (view %in% c("data", "qc", "cell_filter", "cluster", "integration")) {
               uiOutput(paste0("nav_status_", view), inline = TRUE, class = "studio-nav-status")
           })
}

studio_workflow_guide <- function(goal, look_for, pitfall) {
    tags$details(class = "studio-screen-guide",
        tags$summary(studio_icon("circle-info"), " How to use & interpret this screen"),
        tags$div(class = "studio-guide-grid",
            tags$div(tags$strong("Goal"), tags$p(goal)),
            tags$div(tags$strong("What to look for"), tags$p(look_for)),
            tags$div(tags$strong("Common pitfall"), tags$p(pitfall))
        )
    )
}

studio_home <- function() {
    tagList(
        tags$header(id = "studio-home", class = "studio-hero",
            tags$div(class = "studio-hero-copy",
                tags$h1("Explore your single-cell data."),
                tags$p("Explore expression, review cell quality, and run guided Seurat analyses in one local workspace."),
                actionButton(NS("import", "load_home"), "Load data", icon = studio_icon("folder-open"),
                             class = "btn-primary")),
            tags$canvas(class = "studio-hero-plot", "aria-hidden" = "true")),
        tags$div(class = "studio-start-grid",
            if (studio_window()) tags$button(id = "resume_home", type = "button", class = "studio-start-card",
                tags$span(class = "studio-feature-icon", studio_icon("folder-open")),
                tags$span(tags$strong("Resume a project"), tags$small("Open a saved .rds file on this computer.")),
                studio_icon("arrow-right")) else
            studio_link(tagList(tags$span(class = "studio-feature-icon", studio_icon("folder-open")),
                                tags$span(tags$strong("Resume a project"), tags$small("Restore a saved scRNA Studio workspace.")),
                                studio_icon("arrow-right")), "data", "#open-data", "studio-start-card"),
            tags$button(id = NS("import", "demo"), type = "button", class = "action-button studio-start-card",
                tags$span(class = "studio-feature-icon", studio_icon("flask")),
                tags$span(tags$strong("Try the PBMC 3k demo"), tags$small("Explore the bundled 10x dataset.")),
                studio_icon("arrow-right"))),
        uiOutput("home_pipeline"),
        uiOutput("home_demo"),
        analysis_chooser_ui("analysis")
    )
}

studio_help_ui <- function() {
    workflow_order <- c(
        "Data & Well Assignment", "Quality Control", "Well & Cell Filtering",
        "Gene Counts", "Population Gating", "Plots & Dot Plots",
        "Clustering & Markers", "Cell Cycle", "Integration", "R Code", "General"
    )
    param_workflows <- vapply(studio_parameters, function(e) e$workflow %||% "General", character(1L))
    ordered_groups <- unique(c(intersect(workflow_order, param_workflows), setdiff(param_workflows, workflow_order)))

    faq_items <- list(
        list(
            q = "Do I need a web browser to use Studio?",
            a = "No. The installed app opens in its own desktop window on Windows, macOS and Linux. File → Start web app opens a separate browser tab if you want one. An address starting with 127.0.0.1 points to your computer. To switch sessions, save your project as an .rds file and choose Resume a project in the other window."
        ),
        list(
            q = "Why are my gene symbols marked 'Unavailable' or returning 0%?",
            a = "Gene symbols are case-sensitive in count matrices. Human symbols are typically uppercase (CD3D, MS4A1), while Mouse symbols are title-case (Cd3d, Ms4a1). Use the autocomplete dropdown or click 'Use matching gene symbols' when a case-mismatch warning appears."
        ),
        list(
            q = "Why is Mitochondrial % showing 'None detected' or 'Unavailable'?",
            a = "scRNA Studio calculates percent.mt from genes prefixed with 'MT-' (Human) or 'mt-' (Mouse). If your matrix uses Ensembl IDs (ENSG...) or pre-filtered counts without mitochondrial genes, mito filtering is unavailable—enable 'Skip the reference mitochondrial cutoff if unavailable' during Integration if needed."
        ),
        list(
            q = "I clicked Apply QC filters and 100% (or almost 0%) of my cells were kept/dropped.",
            a = "Avoid leaving default no-op limits (min_features = 1, max_mito = 100) unchanged, and always check the preview banner before applying. Use a QC starter preset ('Standard 10x starter' or 'Plate / Full-length starter') and inspect per-sample retention in 'Compare QC filters' first."
        ),
        list(
            q = "Why does Population Gating say percentages are 'undefined for groups with unresolved cells'?",
            a = "When a rule gene is absent from your count matrix and 'Missing rule genes' is set to 'Mark affected cells unresolved', cells where the missing gene could change the AND/OR/NOT result cannot be classified honestly. Check the gene spelling first; switch to 'Ignore missing rule genes' only if the gene truly is not in your panel."
        ),
        list(
            q = "My UMAP clusters split cleanly by donor, sample, or plate instead of cell type.",
            a = "Color your UMAP by metadata (subject_id, plate_id, batch) in Clustering & Markers or Plots. If technical batch effects separate the same cell types across donors or plates, run the Reference Integration add-on to align datasets onto a shared embedding."
        ),
        list(
            q = "I have too few clusters (different cell types merged) or too many tiny clusters.",
            a = "Adjust 'Resolution' in Clustering & Markers: lower values (0.2–0.4) merge subtypes into broad classes; higher values (0.8–1.2) split finer states. If rare lineages fail to separate, check the Elbow plot and ensure 'Principal components (dims)' covers the main bend."
        ),
        list(
            q = "Changing UMAP neighbors or min_dist did not change my cluster assignments.",
            a = "By design in Seurat, UMAP parameters (n.neighbors and min.dist) affect only the 2D visual layout. Cluster membership is determined solely by 'dims' and 'resolution' in FindNeighbors() and FindClusters()."
        ),
        list(
            q = "Top marker genes for a cluster are cell-cycle genes like MKI67, TOP2A, or PCNA.",
            a = "Proliferating cells often cluster by cell-cycle phase rather than lineage. Enable 'Cell-cycle scoring' in Clustering & Markers, inspect 'Phase UMAP', and test 'S minus G2M' or 'Both scores' regression if phase variation masks cell identity."
        ),
        list(
            q = "When should I use Raw counts vs. Log-normalized data?",
            a = "Use Raw counts (> 0) for strict binary presence/absence detection in Gene Counts and Population Gating. Use Log-normalized expression ('data') when comparing expression intensity across cells with different sequencing depths, or for Violin and Dot Plots."
        ),
        list(
            q = "Why did Clustering show 'QC filters changed' or ask before editing metadata?",
            a = "Clustering and Integration depend on the exact cell set and annotations present when they ran. If you update QC filters, rerun Clustering with one click; if you edit metadata after running QC/Clustering, scRNA Studio warns you before resetting stale downstream results."
        )
    )

    ai_prompts <- c(
        "Suggest QC cutoffs for my dataset and explain how to avoid dropping real biology.",
        "How many principal components should I choose from my Elbow plot?",
        "Help me interpret cluster marker genes and choose confident cell-type labels.",
        "Why do my clusters separate by donor or plate, and how should I set up Integration?",
        "Explain when to use raw counts vs. log-normalized data in Population Gating."
    )

    tags$div(id = "help-panel",
        tags$header(class = "studio-workflow-header",
            tags$h1("Guide & Reference"),
            tags$p("Step-by-step analysis roadmap, onboarding presentation, printable researcher handout, grouped parameter reference, troubleshooting FAQ, and offline AI assistance."),
            tags$div(class = "actions studio-help-actions",
                tags$a(href = "guide-slides.html", target = "_blank", rel = "noopener noreferrer",
                       class = "btn btn-sm btn-primary",
                       studio_icon("person-chalkboard"), "Open presentation (16 slides)"),
                tags$a(href = "guide-slides.html?mode=handout", target = "_blank", rel = "noopener noreferrer",
                       class = "btn btn-sm btn-outline-primary",
                       studio_icon("print"), "Printable handout (PDF / Print)"),
                tags$a(href = "analysis-guide.md", download = "scRNA-Studio-Analysis-Guide.md",
                       class = "btn btn-sm btn-outline-secondary",
                       studio_icon("file-lines"), "Download handbook (.md)")
            )
        ),
        bslib::navset_card_underline(id = "help_tabs", selected = "roadmap",
            bslib::nav_panel("Analysis Roadmap", value = "roadmap",
                tags$div(class = "studio-roadmap-section",
                    tags$h2("The Analysis Roadmap: What to Do First"),
                    tags$p(class = "studio-muted",
                        "Follow the numbered Core Pipeline left-to-right for discovery, or use Quick Exploration anytime after loading data."),
                    tags$div(class = "studio-roadmap-cards",
                        tags$div(class = "studio-roadmap-card",
                            tags$span(class = "studio-pill", "Step 1"),
                            tags$h3("Load Data & Assign Wells/Metadata"),
                            tags$p("Import 10x folders, H5, CSV/TSV, or RDS. Rename raw barcodes to plate wells if applicable and assign subject_id, condition, tissue, and well_type (Empty/Control vs. Sample)."),
                            studio_link("Go to 1. Data & Well Assignment", "data", class = "btn btn-sm btn-outline-primary")
                        ),
                        tags$div(class = "studio-roadmap-card",
                            tags$span(class = "studio-pill", "Step 2"),
                            tags$h3("Quality Control"),
                            tags$p("Inspect detected genes, total counts, and mitochondrial % histograms. Exclude Empty/Control wells, compare candidate cutoffs by sample, and click Apply QC filters."),
                            studio_link("Go to 2. Quality Control", "qc", class = "btn btn-sm btn-outline-primary")
                        ),
                        tags$div(class = "studio-roadmap-card",
                            tags$span(class = "studio-pill", "Step 3"),
                            tags$h3("Well & Cell Filtering"),
                            tags$p("Remove specific wells, assigned metadata groups (e.g. subject_id or tissue), or cells expressing selected contaminant/doublet genes before clustering."),
                            studio_link("Go to 3. Well & Cell Filtering", "cell_filter", class = "btn btn-sm btn-outline-primary")
                        ),
                        tags$div(class = "studio-roadmap-card",
                            tags$span(class = "studio-pill", "Step 4"),
                            tags$h3("Clustering, Markers & Labeling"),
                            tags$p("Start with 2,000 variable genes, 10–20 PCs (verify with the Elbow plot), and resolution 0.5. Run Find Markers, confirm canonical markers visually, and label clusters."),
                            studio_link("Go to 4. Clustering & Markers", "cluster", class = "btn btn-sm btn-outline-primary")
                        ),
                        tags$div(class = "studio-roadmap-card",
                            tags$span(class = "studio-pill", "Step 5 · Export"),
                            tags$h3("Publication Plots & R Scripts"),
                            tags$p("Jump to Gene Counts, Population Gating (AND/OR/NOT), publication-ready Dot/Violin/UMAP exports, or align batches in the Reference Integration add-on."),
                            tags$div(class = "actions",
                                studio_link("Plots & Dot Plots", "plots", class = "btn btn-sm btn-outline-primary"),
                                studio_link("Reference Integration", "integration", class = "btn btn-sm btn-outline-secondary")
                            )
                        )
                    )
                ),
                tags$div(class = "studio-roadmap-section",
                    tags$h2("Pre-Flight & Parameter Cheat Sheet"),
                    tags$div(class = "studio-guide-grid",
                        tags$div(
                            tags$strong("1. Pre-flight file checklist"),
                            tags$ul(
                                tags$li("Counts: 10x folder / multi-sample folder, .h5, CSV/TSV, or .rds matrix."),
                                tags$li("Optional barcode mapping CSV (Sequence, wellID) for plate protocols."),
                                tags$li("Recommended metadata: subject_id, age, sex, tissue, condition, well_type, qc_exclude.")
                            )
                        ),
                        tags$div(
                            tags$strong("2. Three clustering levers that steer results"),
                            tags$ul(
                                tags$li(tags$strong("nfeatures (2,000): "), "Highly variable genes driving PCA."),
                                tags$li(tags$strong("dims (10–20 PCs): "), "Pick just past the bend on the Elbow plot."),
                                tags$li(tags$strong("resolution (0.5): "), "0.2–0.4 for broad lineages; 0.8–1.2 for subtypes.")
                            )
                        ),
                        tags$div(
                            tags$strong("3. Choosing the right plot"),
                            tags$ul(
                                tags$li(tags$strong("Histogram / Violin / Box: "), "Compare QC or expression distributions across groups."),
                                tags$li(tags$strong("Cell-count bar chart: "), "Composition per donor, condition, or cluster."),
                                tags$li(tags$strong("Scatter / Dot plot: "), "Co-expression, embeddings, or multi-gene × multi-group panels.")
                            )
                        )
                    )
                ),
                tags$div(class = "studio-roadmap-section",
                    tags$h2("Official Seurat Workflow Tutorials"),
                    tags$div(class = "studio-help-links", Map(function(label, key) {
                        tags$a(class = "studio-start-card", href = seurat_tutorials[[key]], target = "_blank",
                               rel = "noopener noreferrer", studio_icon("book-open"), tags$strong(label), studio_icon("arrow-up-right-from-square"))
                    }, c("Quality control", "Essential Seurat commands", "Clustering", "Cell-cycle scoring",
                         "Differential expression", "Integration", "Visualization"),
                       c("qc", "commands", "clustering", "cycle", "markers", "integration", "visualization")))
                )
            ),
            bslib::nav_panel("Presentation & Handout", value = "presentation",
                tags$div(class = "studio-roadmap-section",
                    tags$p(class = "studio-muted",
                        "Use the interactive 16-slide onboarding presentation below (arrow keys or Space to advance), or switch to Handout View to print/save a researcher handbook as PDF."),
                    tags$div(class = "actions mb-3",
                        tags$a(href = "guide-slides.html", target = "_blank", rel = "noopener noreferrer",
                               class = "btn btn-sm btn-primary",
                               studio_icon("up-right-from-square"), "Open full-screen slides"),
                        tags$a(href = "guide-slides.html?mode=handout", target = "_blank", rel = "noopener noreferrer",
                               class = "btn btn-sm btn-outline-primary",
                               studio_icon("print"), "Open printable handout"),
                        tags$a(href = "analysis-guide.md", download = "scRNA-Studio-Analysis-Guide.md",
                               class = "btn btn-sm btn-outline-secondary",
                               studio_icon("download"), "Download Markdown (.md)")
                    ),
                    tags$iframe(src = "guide-slides.html", class = "studio-slides-frame",
                                title = "scRNA Studio Onboarding Presentation & Handout")
                )
            ),
            bslib::nav_panel("Parameter Reference", value = "parameters",
                tags$div(class = "mb-3",
                    tags$label("Filter parameters by name, workflow, or explanation", `for` = "studio-help-search"),
                    tags$input(id = "studio-help-search", type = "search", class = "form-control",
                               placeholder = "Search settings, arguments (e.g. resolution, min_features), or concepts")),
                tags$p(id = "studio-help-empty", hidden = NA, "No parameters match that search."),
                tags$div(class = "studio-help-parameters", lapply(ordered_groups, function(wf_name) {
                    keys <- names(studio_parameters)[param_workflows == wf_name]
                    tags$section(class = "studio-help-group",
                        tags$h3(wf_name),
                        lapply(keys, function(key) {
                            entry <- studio_parameters[[key]]
                            def_txt <- if (is.null(entry$default)) NULL else if (is.na(entry$default)) "No limit" else
                                if (is.logical(entry$default)) if (entry$default) "On" else "Off" else
                                    if (identical(entry$default, "")) "Empty" else format(entry$default, big.mark = ",", trim = TRUE)
                            tags$details(class = "studio-help-entry", "data-studio-param" = key,
                                tags$summary(
                                    entry$label %||% gsub("_", " ", key),
                                    if (!is.null(entry$argument)) tags$code(entry$argument),
                                    if (!is.null(def_txt)) tags$span(class = "studio-pill ms-2", paste("Default:", def_txt))
                                ),
                                tags$p(tags$strong(entry$hint)),
                                if (!is.null(entry$detail)) tags$p(entry$detail),
                                if (!is.null(entry$low_high)) tags$p(tags$strong("Lower vs. higher: "), entry$low_high),
                                if (!is.null(entry$typical_range)) tags$p(tags$strong("Typical range: "), entry$typical_range),
                                if (!is.null(entry$when_to_change)) tags$p(tags$strong("When to change: "), entry$when_to_change),
                                if (!is.null(entry$tutorial)) tags$a("Read Seurat tutorial", href = seurat_tutorials[[entry$tutorial]],
                                                                   target = "_blank", rel = "noopener noreferrer")
                            )
                        })
                    )
                }))
            ),
            bslib::nav_panel("Troubleshooting & FAQ", value = "faq",
                tags$h2("Common Questions & First-Aid Fixes"),
                tags$div(class = "studio-faq-list", lapply(faq_items, function(item) {
                    tags$details(class = "studio-help-entry", open = "open",
                        tags$summary(item$q),
                        tags$p(item$a))
                }))
            ),
            bslib::nav_panel("Local AI Help", value = "ai",
                tags$h2("Ask a Local Offline Assistant"),
                tags$p("Connect to a local Ollama model in private mode with zero cloud uploads. Click a starter prompt below or open the assistant drawer directly."),
                tags$div(class = "studio-ai-starters",
                    lapply(ai_prompts, function(prompt) {
                        tags$button(type = "button", class = "btn btn-sm btn-outline-primary studio-ai-chip",
                                    "data-studio-ai-prompt" = prompt, prompt)
                    })
                ),
                tags$div(class = "actions mt-3",
                    actionButton("open_local_help", "Open Local AI Help", icon = studio_icon("robot"), class = "btn-primary")
                )
            )
        )
    )
}

studio_workflow <- function(id, title, description, functions, tutorial, tutorial_title, guide = NULL) {
    saved <- c(
        "scRNAStudio::query_gene_counts" = "Summarizes expression and detection for each selected gene and group.",
        "scRNAStudio::query_population" = "Combines gene detection rules and reports frequencies with their denominators.",
        "scRNAStudio::bubble_plot_data" = "Calculates detection frequency and mean expression for each gene and group.",
        "scRNAStudio::build_cell_plot" = "Selects cells and draws numeric distributions, scatter plots, or category counts.",
        "scRNAStudio::qc_metrics" = "Counts detected features and calculates mitochondrial reads as a percentage of total counts.",
        "scRNAStudio::compare_qc" = "Compares overlap and downstream detection after each candidate filter.",
        "scRNAStudio::evaluate_cell_filter" = "Evaluates post-QC well ID, assigned metadata, and gene-expression exclusion/inclusion rules.",
        "Seurat::NormalizeData" = "Adjusts expression for per-cell library size.",
        "Seurat::RunPCA" = "Summarizes variation across genes into principal components.",
        "Seurat::FindClusters" = "Finds communities in a graph of neighboring cells.",
        "Seurat::RunUMAP" = "Projects the principal components into a two-dimensional view.",
        "Seurat::FindMarkers" = "Tests for differences in expression between groups of cells.",
        "Seurat::FindIntegrationAnchors" = "Identifies corresponding cells across datasets.",
        "Seurat::IntegrateData" = "Uses anchors to align datasets for joint analysis."
    )
    tagList(
        tags$header(class = "studio-workflow-header",
            tags$h1(title), tags$p(description),
            tags$div(class = "studio-function-list",
                lapply(functions, function(name) {
                    tags$details(class = "studio-function",
                        tags$summary(tags$code(name)), tags$p(saved[[name]]))
                }),
                tags$a(class = "studio-tutorial", href = tutorial, target = "_blank",
                       rel = "noopener noreferrer", tutorial_title, studio_icon("arrow-up-right-from-square")))
        ),
        if (!is.null(guide)) studio_workflow_guide(guide$goal, guide$look_for, guide$pitfall),
        conditionalPanel("output.studio_has_data", uiOutput(NS(id, "panel"))),
        conditionalPanel("!output.studio_has_data",
            bslib::card(class = "studio-empty", bslib::card_body(
                tags$div(class = "studio-feature-icon", studio_icon("database")),
                tags$h2("Open a dataset to get started"),
                tags$p("Import raw counts or resume a saved project to use this workspace."),
                studio_link("Open data", "data", "#open-data", "btn btn-primary")
            ))
        )
    )
}

studio_ui <- function() {
    bslib::page_fillable(
        title = "scRNA Studio", fillable_mobile = FALSE, class = "studio-shell",
        padding = 0, gap = 0,
        theme = bslib::bs_theme(version = 5, primary = "#5946ce", bg = "#f6f7fb", fg = "#20233b",
                                base_font = "Inter, system-ui, sans-serif", border_radius = ".6rem"),
        tags$head(
            tags$script(HTML(
                'try{if(localStorage.getItem("scrna-studio-theme")==="dark")document.documentElement.dataset.bsTheme="dark";}catch(e){}'
            )),
            tags$style(HTML(
                '#studio-splash{position:fixed;inset:0;z-index:10000;display:grid;place-items:center;background:#f6f7fb;color:#20233b;transition:opacity .24s ease,visibility .24s ease;}',
                '[data-bs-theme="dark"] #studio-splash{background:#151624;color:#f0effb;}',
                '#studio-splash.is-hidden{opacity:0;visibility:hidden;pointer-events:none;}'
            )),
            tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
            tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = "favicon-32.png"),
            tags$link(rel = "apple-touch-icon", href = "apple-touch-icon.png"),
            tags$link(rel = "stylesheet", href = "studio.css"),
            tags$script(src = "studio.js")
        ),
        tags$div(id = "studio-splash", class = "studio-splash", role = "status", "aria-live" = "polite",
            tags$div(class = "studio-splash-card",
                tags$img(src = "favicon.svg", class = "studio-splash-logo", width = "76", height = "76", alt = ""),
                tags$div(class = "studio-splash-title", "scRNA Studio"),
                tags$p(class = "studio-splash-sub", "Local Single-Cell & Plate RNA-seq Workspace"),
                tags$div(class = "studio-splash-bar", "aria-hidden" = "true"),
                tags$p(id = "studio-splash-status", class = "studio-splash-status", "Loading workspace…")
            )
        ),
        tags$div(id = "studio-r-top-bar", class = "studio-r-top-bar", "aria-hidden" = "true", hidden = NA),
        tags$div(id = "studio-r-busy", class = "studio-r-busy", role = "status", "aria-live" = "polite", hidden = NA,
            tags$div(class = "studio-r-busy-card",
                tags$span(class = "studio-r-spinner", "aria-hidden" = "true"),
                tags$div(class = "studio-r-busy-copy",
                    tags$div(class = "studio-r-busy-head",
                        tags$strong(id = "studio-r-busy-title", "Loading…"),
                        tags$span(id = "studio-r-busy-elapsed", class = "studio-r-busy-elapsed", "0s")
                    ),
                    tags$p(id = "studio-r-busy-detail", class = "studio-r-busy-detail", hidden = NA)
                )
            ),
            tags$div(class = "studio-r-busy-track", "aria-hidden" = "true",
                tags$div(class = "studio-r-busy-bar")
            )
        ),
        tags$header(class = "studio-project-bar",
            studio_link(tagList(tags$span(class = "studio-brand-mark",
                                          tags$img(src = "favicon.svg", class = "studio-brand-img",
                                                   alt = "", width = "32", height = "32")),
                                "scRNA Studio"), "home", "#studio-home", "studio-wordmark"),
            uiOutput("project_status", class = "studio-project-status"),
            tags$div(class = "studio-project-actions",
                conditionalPanel("output.studio_has_data",
                    tags$div(class = "studio-project-actions",
                        downloadButton("save_project", "Save project", class = "btn-sm", icon = studio_icon("floppy-disk")),
                        actionButton("export_project", "Export", class = "btn-sm", icon = studio_icon("arrow-up-from-bracket")))),
                uiOutput("network_button_ui", inline = TRUE),
                if (identical(Sys.getenv("SCRNA_STUDIO_DESKTOP"), "1")) {
                    actionButton("quit_studio", "Quit", class = "btn-sm", icon = studio_icon("power-off"))
                },
                tags$button(id = "studio-theme", class = "btn btn-sm studio-theme-toggle", type = "button",
                    "aria-pressed" = "false", "aria-label" = "Dark appearance", studio_icon("moon"))
            )
        ),
        bslib::layout_sidebar(
            fillable = TRUE,
            sidebar = bslib::sidebar(
                width = 248, padding = c("1.25rem", ".75rem"), open = list(desktop = "open", mobile = "closed"),
                class = "studio-sidebar",
                tags$nav("aria-label" = "Workflows", class = "studio-nav",
                    studio_sidebar_link("Home", "home", "house"),
                    tags$div(class = "studio-nav-group", "Core pipeline"),
                    studio_sidebar_link("1. Data & Metadata", "data", "database"),
                    studio_sidebar_link("2. Quality Control", "qc", "sliders"),
                    studio_sidebar_link("3. Cell & Metadata Filtering", "cell_filter", "scissors"),
                    studio_sidebar_link("4. Clustering & Markers", "cluster", "diagram-project"),
                    tags$div(class = "studio-nav-group", "Quick exploration"),
                    studio_sidebar_link("Gene Counts", "counts", "chart-simple"),
                    studio_sidebar_link("Population Gating", "population", "filter"),
                    studio_sidebar_link("Plots & Dot Plots", "plots", "chart-column"),
                    tags$div(class = "studio-nav-group", "Add-ons"),
                    studio_sidebar_link("Reference Integration", "integration", "layer-group"),
                    tags$div(class = "studio-nav-divider"),
                    studio_sidebar_link("R Code", "code", "terminal"),
                    tags$button(id = "sidebar_local_help", type = "button",
                                class = "action-button studio-nav-link studio-nav-action studio-nav-ai",
                                title = "Open offline Local AI Help assistant",
                                studio_icon("robot"), tags$span("Local AI Help"),
                                tags$span(class = "studio-nav-badge", "AI")),
                    studio_sidebar_link("Guide & Reference", "help", "circle-question")
                )
            ),
            tags$main(class = "studio-main",
                bslib::navset_hidden(id = "workspace", selected = "home",
                    bslib::nav_panel_hidden("home", studio_home()),
                    bslib::nav_panel_hidden("data", import_ui("import")),
                    bslib::nav_panel_hidden("qc", studio_workflow(
                        "qc", "Quality control", "Check which cells meet your quality thresholds before running downstream analyses.",
                        c("scRNAStudio::qc_metrics", "scRNAStudio::compare_qc"),
                        "https://satijalab.org/seurat/articles/pbmc3k_tutorial#qc-and-selecting-cells-for-further-analysis",
                        "Seurat tutorial · Quality control",
                        guide = list(
                            goal = "Remove empty droplets/wells, dying or lysed cells (high mitochondrial %), and extreme high-count doublets without discarding real biology.",
                            look_for = "Main cell peak on the gene/count histograms, a clean mitochondrial mode, and balanced retention across samples in Compare QC filters.",
                            pitfall = "Leaving default min_features = 1 and max_mito = 100 applies no filtering; check starter presets and apply a threshold tailored to your tissue."
                        )
                    )),
                    bslib::nav_panel_hidden("cell_filter", studio_workflow(
                        "cell_filter", "Cell & metadata filtering",
                        "Remove specific cells or wells, assigned metadata groups (e.g. subject ID, sample, or tissue), or cells expressing selected genes after Quality Control.",
                        c("scRNAStudio::evaluate_cell_filter", "scRNAStudio::qc_metrics"),
                        "https://satijalab.org/seurat/articles/essential_commands",
                        "Seurat tutorial · Subsetting cells",
                        guide = list(
                            goal = "Cleanly exclude unwanted samples, donors/conditions, contaminated wells, or cells expressing selected marker/contaminant genes before clustering and downstream plots.",
                            look_for = "Balanced retention across samples/subjects in the group breakdown table and zero accidental depletion of valid biological groups.",
                            pitfall = "Watch gene-symbol casing (Human CD3D vs. Mouse Cd3d) and check the removed-cells preview table before applying."
                        )
                    )),
                    bslib::nav_panel_hidden("counts", studio_workflow(
                        "counts", "Gene counts", "Measure how often selected genes are detected and inspect expression in each cell.",
                        "scRNAStudio::query_gene_counts",
                        "https://satijalab.org/seurat/articles/essential_commands", "Seurat tutorial · Essential commands",
                        guide = list(
                            goal = "Quickly quantify how many cells express specific genes across samples, donors, or conditions.",
                            look_for = "Positive (%), total counts, and mean count in positive cells; click any summary row to inspect individual cells.",
                            pitfall = "Watch gene symbol casing (Human CD4 vs. Mouse Cd4) and choose Raw counts (> 0) for presence vs. Log-normalized data for intensity."
                        )
                    )),
                    bslib::nav_panel_hidden("population", studio_workflow(
                        "population", "Population gating", "Combine gene detection rules to define populations and measure a target panel within them.",
                        "scRNAStudio::query_population",
                        "https://satijalab.org/seurat/articles/essential_commands", "Seurat tutorial · Essential commands",
                        guide = list(
                            goal = "Isolate cells matching boolean AND/OR/NOT gene rules (e.g. CD3D+ CD4+ CD8A-) and measure target markers inside that subset.",
                            look_for = "Clear denominator types (all selected cells for the gate, vs. matched gate cells for target panel genes).",
                            pitfall = "Missing rule genes mark affected cells Unresolved—double-check species symbol casing before deciding to ignore missing genes."
                        )
                    )),
                    bslib::nav_panel_hidden("plots", studio_workflow(
                        "plots", "Plots & Dot Plots", "Choose a visual chart type, data source, and cells to include.",
                        c("scRNAStudio::build_cell_plot", "scRNAStudio::bubble_plot_data"),
                        "https://satijalab.org/seurat/articles/visualization_vignette", "Seurat tutorial · Visualization",
                        guide = list(
                            goal = "Create publication-ready histograms, violin/box plots, bar charts, scatter/UMAP overlays, and multi-gene dot plots.",
                            look_for = "Use Dot plot to compare % expressing (dot size) and mean expression (color) across clusters, tissues, or custom gates.",
                            pitfall = "Select 'Clustering result' as the data source when you want to plot UMAP coordinates colored by any metadata field."
                        )
                    )),
                    bslib::nav_panel_hidden("cluster", studio_workflow(
                        "cluster", "Clustering and markers", "Identify groups of similar cells, inspect cell-cycle scores, and find genes that distinguish clusters.",
                        c("Seurat::NormalizeData", "Seurat::RunPCA", "Seurat::FindClusters", "Seurat::RunUMAP", "Seurat::FindMarkers"),
                        "https://satijalab.org/seurat/articles/pbmc3k_tutorial#perform-linear-dimensional-reduction",
                        "Seurat tutorial · Dimensional reduction and clustering",
                        guide = list(
                            goal = "Discover cell populations unsupervised with PCA, graph clustering, and UMAP, then validate cell types with Find Markers.",
                            look_for = "An Elbow bend matching your dims setting, distinct cluster markers in Violin/FeaturePlots, and any unexpected donor/plate segregation.",
                            pitfall = "UMAP neighbors and min_dist only change visual layout—adjust dims and resolution to change actual cluster boundaries."
                        )
                    )),
                    bslib::nav_panel_hidden("integration", studio_workflow(
                        "integration", "Reference integration", "Align two datasets and explore their cells together in a joint UMAP.",
                        c("Seurat::FindIntegrationAnchors", "Seurat::IntegrateData"),
                        "https://satijalab.org/seurat/articles/integration_introduction", "Seurat tutorial · Integration",
                        guide = list(
                            goal = "Correct batch effects or project your cells onto a reference dataset using CCA anchors.",
                            look_for = "Strong shared gene overlap in pre-flight QC comparison and well-mixed Project + Reference cells within shared biological clusters on the joint UMAP.",
                            pitfall = "Integrating Human with Mouse matrices without matching symbol case yields very few shared genes—check the case-folding warning first."
                        )
                    )),
                    bslib::nav_panel_hidden("code", r_code_ui("code")),
                    bslib::nav_panel_hidden("help", studio_help_ui())
                )
            )
        )
    )
}
