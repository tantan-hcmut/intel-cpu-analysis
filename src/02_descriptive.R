cat("\nThống kê mô tả\n")
suppressPackageStartupMessages({
  library(ggplot2)
  library(corrplot)
})

cpu <- read.csv("output/Intel_CPUs_Clean.csv", fileEncoding = "UTF-8")
groups <- c("Vertical_Segment", "Status")
cpu$Vertical_Segment <- factor(cpu$Vertical_Segment,
  levels = c("Desktop", "Mobile", "Embedded", "Server"))
cpu$Status <- factor(cpu$Status,
  levels = c("End of Interactive Support", "End of Life", "Launched"))

labels <- c(Recommended_Customer_Price = "Giá bán đề xuất (USD)",
  nb_of_Cores = "Số nhân", nb_of_Threads = "Số luồng",
  Max_Turbo_Frequency = "Xung nhịp tối đa dùng trong phân tích (GHz)",
  Processor_Base_Frequency = "Xung nhịp cơ bản (GHz)",
  TDP = "Công suất thiết kế nhiệt (W)", Cache = "Dung lượng bộ nhớ đệm (MB)",
  Launch_Year = "Năm ra mắt")
fields <- names(labels)
stopifnot(!anyNA(cpu[c(fields, groups)]))
descriptive <- do.call(rbind, lapply(fields, function(field) {
  x <- cpu[[field]]
  q <- quantile(x, c(.25, .5, .75), type = 7, names = FALSE)
  data.frame(variable = field, n = length(x), mean = mean(x), sd = sd(x),
    Q1 = q[1], median = q[2], Q3 = q[3], min = min(x), max = max(x))
}))
frequencies <- lapply(cpu[groups], function(group) {
  counts <- table(group)
  rbind(n = counts, percent = 100 * prop.table(counts))
})
status_by_segment <- table(cpu$Vertical_Segment, cpu$Status)

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
segment_colors <- c(Desktop = "#2775A5", Mobile = "#258268",
  Embedded = "#A76518", Server = "#9C3C71")
status_colors <- c("#A76518", "#2775A5", "#258268")
blue <- segment_colors[["Desktop"]]
price_breaks <- c(10, 30, 100, 300, 1000, 3000, 10000)
price_ticks <- function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
report_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom")
save_plot <- function(plot, name) {
  ggsave(file.path("output/figures", paste0(name, ".png")),
    plot + report_theme, width = 8.2, height = 4.2, dpi = 240, bg = "white")
}
price <- "Recommended_Customer_Price"
for (field in fields) {
  plot <- ggplot(cpu, aes(x = .data[[field]]))
  if (field == price) {
    plot <- plot +
      geom_histogram(binwidth = log10(2), boundary = log10(8), fill = blue, colour = "white") +
      scale_x_log10(breaks = price_breaks, labels = price_ticks)
  } else if (field %in% c("nb_of_Cores", "nb_of_Threads")) {
    plot <- ggplot(cpu, aes(x = factor(.data[[field]]))) + geom_bar(fill = blue) +
      scale_x_discrete(guide = guide_axis(angle = 45))
  } else if (field == "Launch_Year") {
    plot <- plot + geom_histogram(binwidth = 1, boundary = .5, fill = blue, colour = "white") +
      scale_x_continuous(breaks = seq(2002, 2017, by = 3))
  } else {
    plot <- plot + geom_histogram(bins = 25, fill = blue, colour = "white")
  }
  save_plot(plot + labs(x = labels[[field]], y = "Số CPU"), paste0("hist_", field))
}

cpu$Turbo_Source <- factor(cpu$Max_Turbo_Frequency_Source,
  levels = c("Observed", "Base_Frequency"),
  labels = c("Turbo ghi nhận", "Dùng xung nhịp cơ bản"))
for (field in setdiff(fields, price)) {
  plot <- ggplot(cpu, aes(x = .data[[field]], y = Recommended_Customer_Price))
  if (field == "Max_Turbo_Frequency") {
    plot <- plot + geom_point(aes(colour = Turbo_Source, shape = Turbo_Source), alpha = .55, size = 1.5) +
      scale_colour_manual(values = c(blue, "#258268"))
  } else {
    plot <- plot + geom_point(aes(colour = Vertical_Segment), alpha = .5, size = 1.5) +
      scale_colour_manual(values = segment_colors)
  }
  plot <- plot + scale_y_log10(breaks = price_breaks, labels = price_ticks) +
    labs(x = labels[[field]], y = labels[[price]], colour = NULL, shape = NULL)
  save_plot(plot, paste0("rel_price_", field))
}

log_coord <- if ("coord_transform" %in% getNamespaceExports("ggplot2")) {
  ggplot2::coord_transform
} else {
  ggplot2::coord_trans
}
for (group in groups) {
  # Tính hộp theo USD trước khi đổi trục hiển thị sang log.
  fills <- if (group == "Status") status_colors else segment_colors
  plot <- ggplot(cpu, aes(x = .data[[group]], y = Recommended_Customer_Price, fill = .data[[group]])) +
    geom_boxplot(alpha = .45, width = .55) + scale_fill_manual(values = fills, guide = "none") +
    scale_y_continuous(breaks = price_breaks, labels = price_ticks) +
    log_coord(y = "log10") + labs(x = NULL, y = labels[[price]])
  save_plot(plot, if (group == "Status") "box_price_status" else "box_price_segment")
}

pearson <- cor(cpu[fields])
by_segment <- do.call(rbind, lapply(split(cpu, cpu$Vertical_Segment), function(group) {
  data.frame(segment = group$Vertical_Segment[1], n = nrow(group),
    tdp = cor(group$TDP, group$Recommended_Customer_Price),
    cache = cor(group$Cache, group$Recommended_Customer_Price))
}))
png("output/figures/correlation_pearson.png", width = 1800, height = 1550, res = 230)
short_labels <- c("Giá", "Số nhân", "Số luồng", "Turbo", "Xung cơ bản", "TDP", "Cache", "Năm ra mắt")
dimnames(pearson) <- list(short_labels, short_labels)
corrplot(pearson, method = "color", addCoef.col = "#172A3A", number.cex = .75,
  tl.col = "#172A3A", tl.cex = .85, tl.srt = 45,
  col = colorRampPalette(c("#DF918A", "white", "#7CAACF"))(200))
invisible(dev.off())

# Lưu các bảng thống kê mô tả.
frequency_table <- function(x) {
  data.frame(group = colnames(x), n = as.integer(x["n", ]),
    percent = as.numeric(x["percent", ]))
}
tables <- list(
  descriptive = descriptive,
  frequency_Vertical_Segment = frequency_table(frequencies$Vertical_Segment),
  frequency_Status = frequency_table(frequencies$Status),
  status_by_segment = as.data.frame(status_by_segment),
  pearson = data.frame(variable = fields,
    setNames(as.data.frame(pearson), fields), check.names = FALSE),
  correlation_by_segment = by_segment
)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
for (name in names(tables)) {
  write.csv(tables[[name]], file.path("output/tables", paste0(name, ".csv")),
    row.names = FALSE, fileEncoding = "UTF-8")
  cat("\n", name, "\n", sep = "")
  print(tables[[name]], row.names = FALSE, digits = 5)
}
