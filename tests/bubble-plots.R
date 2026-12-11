bubbles <- bubble_plot_data(project, c("Cd4", "Zero", "Missing"), group_by = "donor group", layer = "counts")
first <- subset(bubbles$table, population == "01" & gene == "Cd4")
expected <- as.numeric(project$counts["Cd4", project$wells[["donor group"]] == "01"])
stopifnot(nrow(bubbles$table) == 6L, first$denominator == 90L, first$numerator == sum(expected > 0),
          first$mean_expression == mean(expected), identical(bubbles$missing_genes, "Missing"))
gate <- list(required = "Cd4")
gates <- list("Repeated component" = list(gate, gate), "Second gate" = list(list(required = "Cd8a")))
unique_cells <- bubble_plot_data(project, "Ccr7", gates = gates, layer = "counts")
per_component <- bubble_plot_data(project, "Ccr7", gates = gates, layer = "counts", overlap = "Per component")
stopifnot(per_component$table$denominator[1L] == 2L * unique_cells$table$denominator[1L],
          per_component$table$percent[1L] == unique_cells$table$percent[1L])
one_group <- bubble_plot_data(project, "Cd4", filters = list("donor group" = "02"))
stopifnot(nrow(one_group$table) == 1L, one_group$table$denominator == 90L)

source("ui/bubble-plots.R")
bubble_project <- reactiveVal(list(sample = project))
bubble_checkpoint <- tempfile(fileext = ".rds")
testServer(bubble_plots_server, args = list(project = bubble_project, qc = reactiveVal()), {
    session$flushReact()
    session$setInputs(source = "Metadata groups", genes = "Cd4, Zero, Missing", group_by = "donor group", run = 1)
    stopifnot(nrow(result()$table) == 6L, file.info(output$png)$size > 0L,
              file.info(output$pdf)$size > 0L, file.info(output$svg)$size > 0L)
    session$setInputs(source = "Custom populations", gate_name = "Custom", required = "Cd4", add_gate = 1)
    session$setInputs(duplicate_gate = 1)
    stopifnot(identical(names(gates()), c("Custom", "Custom.1")))
    session$setInputs(gate_id = 2L, up_gate = 1)
    stopifnot(identical(names(gates()), c("Custom.1", "Custom")))
    session$setInputs(genes = "Cd4", sizing = "Percentage bins", bins = "20, 100", run = 2)
    stopifnot(nrow(result()$table) == 2L, file.info(output$pdf)$size > 0L)
    save_count_project(bubble_checkpoint, bubble_project()$sample, bubble_plot = applied())
    reopened <- open_count_project(bubble_checkpoint)
    stopifnot(identical(reopened$bubble_plot, applied()))
    bubble_project(reopened)
    session$flushReact()
    stopifnot(identical(unique(result()$table$population), c("Custom.1", "Custom")))
})

# Phase 3.10 enhanced dot plot options & pure ggplot2 R code export
z_plot <- plot_expression_bubbles(
    bubbles$table, scale_mode = "zscore", palette = "blue_white_red",
    cluster_order = TRUE, cluster_genes = TRUE, dot_stroke = TRUE,
    theme_name = "classic", x_angle = 90, legend_position = "bottom",
    title = "Marker Dot Plot", subtitle = "Synthetic dataset",
    x_lab = "Gene", y_lab = "Donor group", color_lab = "Z-score", size_lab = "% Positive"
)
custom_plot <- plot_expression_bubbles(
    bubbles$table, palette = "custom", color_low = "#f1f5f9", color_mid = "#ffffff", color_high = "#5946ce",
    flip = TRUE, theme_name = "bw"
)
stopifnot(inherits(z_plot, "ggplot"), inherits(custom_plot, "ggplot"))
bubble_code <- r_code_script("bubble", list(
    query = list(genes = c("Cd4", "Zero"), group_by = "donor group", layer = "counts"),
    figure = list(scale_mode = "zscore", palette = "purple_white_teal", dot_stroke = TRUE,
                  cluster_order = TRUE, cluster_genes = TRUE, theme_name = "classic",
                  title = "Editable Dot Plot")
))
stopifnot(grepl("ggplot(", bubble_code, fixed = TRUE),
          !grepl("plot_expression_bubbles", bubble_code, fixed = TRUE))
bubble_env <- new.env(parent = globalenv())
bubble_env$studio_sample <- project
eval(parse(text = bubble_code), envir = bubble_env)
stopifnot(inherits(bubble_env$p, "ggplot"))
