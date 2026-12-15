library(ggplot2)

groups <- levels(A$employment)
short_groups <- setNames(c("Full-time", "Part-time", "Seeking", "Not seeking"), groups)
colours <- setNames(c("#146C60", "#3669A8", "#A66B29", "#7C5A8C"), groups)
domain_colours <- setNames(unname(colours), labels_domain)
emp <- function(x) factor(x, levels = groups)
need <- function(x) factor(x, levels = domains, labels = labels_domain)
emp_short <- function(x) factor(short_groups[as.character(x)], levels = unname(short_groups))

paper_theme <- theme_classic(base_size = 10) +
  theme(legend.position = "bottom", legend.title = element_blank(),
        panel.grid.major.y = element_line(colour = "grey91", linewidth = .25),
        plot.margin = margin(8, 12, 8, 8))
theme_set(paper_theme)
emp_fill <- scale_fill_manual(values = colours, labels = short_groups)
emp_colour <- scale_colour_manual(values = colours, labels = short_groups)
need_fill <- scale_fill_manual(values = domain_colours)

figure_status <- data.frame(figure = character(), saved = logical(),
                            displayed = logical(), error = character())
plot_result <- function(p, file, width = 7.5, height = 4.8) {
  path <- file.path(output_dir, "figures", paste0(file, ".svg"))
  saved <- displayed <- FALSE
  err <- tryCatch({
    p <- force(p)
    ggsave(path, p, device = svglite::svglite, width = width,
           height = height, bg = "white")
    saved <- TRUE
    if (show_plots && interactive()) {
      print(p)
      displayed <- TRUE
    }
    ""
  }, error = function(e) conditionMessage(e))
  if (!saved && file.exists(path)) unlink(path)
  figure_status <<- rbind(figure_status, data.frame(figure = file,
    saved = saved, displayed = displayed, error = err))
  write.csv(figure_status, file.path(output_dir, "diagnostics", "figure_status.csv"),
            row.names = FALSE)
  if (nzchar(err)) message("Figure ", file, ": ", err)
  invisible(saved)
}
