cat("\nThống kê suy diễn và hồi quy\n")
suppressPackageStartupMessages({
  library(car)
  library(sandwich)
  library(ggplot2)
})

reg <- read.csv("output/Intel_CPUs_Clean.csv", fileEncoding = "UTF-8")
reg$Vertical_Segment <- factor(reg$Vertical_Segment,
  levels = c("Desktop", "Mobile", "Embedded", "Server"))
reg$Status <- relevel(factor(reg$Status), ref = "End of Life")
reg$Launch_Year_C <- reg$Launch_Year - 2013
reg$Turbo_Observed <- as.integer(reg$Max_Turbo_Frequency_Source == "Observed")
stopifnot(!anyNA(reg[c("Vertical_Segment", "Status", "Product_Collection")]))
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

review_prices <- function(data, field) {
  prices <- split(data$Recommended_Customer_Price, data[[field]], drop = TRUE)
  for (group in names(prices)) {
    values <- prices[[group]]
    filename <- paste0("output/figures/qq_rcp_", gsub(" ", "_", tolower(group)), ".png")
    png(filename, width = 1760, height = 920, res = 220)
    par(mar = c(4.5, 4.5, 2.5, 1))
    qqnorm(values, main = group, xlab = "Phân vị chuẩn lý thuyết",
      ylab = "Giá quan sát (USD)", pch = 19, cex = .6, col = "#276A96")
    qqline(values, col = "#A3443B", lwd = 2)
    invisible(dev.off())
  }
  summary <- data.frame(group = names(prices), n = lengths(prices),
    mean = vapply(prices, mean, numeric(1)), sd = vapply(prices, sd, numeric(1)),
    median = vapply(prices, median, numeric(1)))
  list(summary = summary, shapiro = lapply(prices, shapiro.test),
    levene = leveneTest(reformulate(field, "Recommended_Customer_Price"),
      data = data, center = median))
}

status_data <- subset(reg, Status %in% c("Launched", "End of Life"))
status_data$Status <- factor(status_data$Status, levels = c("Launched", "End of Life"))
status_checks <- review_prices(status_data, "Status")
status_summary <- status_checks$summary
launched <- subset(status_data, Status == "Launched")$Recommended_Customer_Price
eol <- subset(status_data, Status == "End of Life")$Recommended_Customer_Price
welch <- t.test(launched, eol, alternative = "two.sided", var.equal = FALSE)
status_difference <- mean(launched) - mean(eol)
segment_checks <- review_prices(reg, "Vertical_Segment")
segment_summary <- segment_checks$summary
welch_anova <- oneway.test(Recommended_Customer_Price ~ Vertical_Segment,
  data = reg, var.equal = FALSE)

# Games--Howell: phương sai và bậc tự do riêng cho từng cặp.
n_groups <- nrow(segment_summary)
games_howell <- do.call(rbind, combn(n_groups, 2, simplify = FALSE, FUN = function(pair) {
  groups <- segment_summary[pair, ]
  estimate <- groups$mean[1] - groups$mean[2]
  variance <- groups$sd^2 / groups$n
  df <- sum(variance)^2 / sum(variance^2 / (groups$n - 1))
  scale <- sqrt(sum(variance) / 2)
  margin <- qtukey(.95, n_groups, df) * scale
  data.frame(group1 = groups$group[1], group2 = groups$group[2], estimate = estimate,
    lower = estimate - margin, upper = estimate + margin,
    p_adj = ptukey(abs(estimate) / scale, n_groups, df, lower.tail = FALSE), df = df)
}))

coef_table <- function(model, V = hccm(model, type = "hc3"), df = df.residual(model)) {
  estimate <- coef(model)
  se <- sqrt(diag(V))
  statistic <- estimate / se
  margin <- qt(.975, df) * se
  data.frame(term = names(estimate), estimate, se, t = statistic,
    p = 2 * pt(abs(statistic), df, lower.tail = FALSE),
    lower = estimate - margin, upper = estimate + margin, row.names = NULL)
}
wald <- function(model, terms, V = hccm(model, type = "hc3"), df = df.residual(model)) {
  test <- linearHypothesis(model, terms, vcov. = V, test = "F", error.df = df)
  data.frame(df1 = test[2, "Df"], df2 = df, F = test[2, "F"], p = test[2, "Pr(>F)"])
}

model1 <- lm(Recommended_Customer_Price ~ nb_of_Cores + Processor_Base_Frequency +
  TDP + Vertical_Segment + Status, data = reg, na.action = na.fail)
model2 <- update(model1, . ~ . + nb_of_Threads + Max_Turbo_Frequency + Cache + Launch_Year_C)
drop_tests <- drop1(model2, test = "F")
model_candidate <- update(model2, . ~ . - Processor_Base_Frequency - Status - Max_Turbo_Frequency)
# Bỏ thêm số luồng để giảm đa cộng tuyến, chấp nhận giảm độ phù hợp.
model_final <- update(model_candidate, . ~ . - nb_of_Threads)
models <- list(M1 = model1, M2 = model2, Candidate = model_candidate, Final = model_final)
covariance <- lapply(models, hccm, type = "hc3")
coefficients <- lapply(models, coef_table)
vif_results <- lapply(models[c("M2", "Candidate", "Final")], function(model) {
  v <- vif(model)
  data.frame(term = rownames(v), GVIF = v[, 1], df = v[, 2],
    adjusted = v[, 3], GVIF_per_df = v[, 3]^2, row.names = NULL)
})
fit_summary <- do.call(rbind, lapply(names(models), function(name) {
  model <- models[[name]]
  fit <- summary(model)
  data.frame(model = name, n = nobs(model), coefficients = length(coef(model)),
    residual_df = df.residual(model), RSS = deviance(model), R2 = fit$r.squared,
    adjusted_R2 = fit$adj.r.squared, RMSE = sqrt(mean(resid(model)^2)),
    MAE = mean(abs(resid(model))), negative_fitted = sum(fitted(model) < 0))
}))
anova_m1_m2 <- anova(model1, model2)
anova_final_m2 <- anova(model_final, model2)
added_terms <- setdiff(names(coef(model2)), names(coef(model1)))
removed_terms <- setdiff(names(coef(model2)), names(coef(model_final)))
wald_rq2 <- wald(model2, added_terms)
wald_final <- wald(model2, removed_terms)
joint_tests <- do.call(rbind, lapply(names(models), function(name) {
  model <- models[[name]]
  sets <- list(Overall = names(coef(model))[-1],
    Segment = grep("^Vertical_Segment", names(coef(model)), value = TRUE),
    Status = grep("^Status", names(coef(model)), value = TRUE))
  do.call(rbind, lapply(names(sets)[lengths(sets) > 0], function(test) {
    cbind(model = name, test = test, wald(model, sets[[test]]))
  }))
}))

prediction <- fitted(model_final)
errors <- residuals(model_final)
png("output/figures/residuals_final.png", width = 1968, height = 1008, res = 240)
par(mar = c(4.4, 4.8, 1, 1))
plot(prediction, errors, xlab = "Giá ước lượng (USD)", ylab = "Phần dư (USD)",
  pch = 19, cex = .65, col = adjustcolor("#276A96", .48))
abline(h = 0, col = "#A3443B", lwd = 2)
abline(v = 0, col = "#647682", lty = 3)
invisible(dev.off())
rank <- order(round(prediction, 8), reg$Row_ID)
quarter <- ceiling(4 * seq_along(rank) / length(rank))
residual_sd <- tapply(errors[rank], quarter, sd)

# Giữ công thức khi đổi mẫu; xét chỉ báo nguồn Turbo trên cùng mẫu.
model_turbo_observed <- update(model2, data = subset(reg, Turbo_Observed == 1))
model_turbo_source <- update(model2, . ~ . + Turbo_Observed)
model_without_phi <- update(model_candidate, data = subset(reg, CPU_Family != "Xeon Phi"))
sensitivity_models <- list(Turbo_M2 = model2, Turbo_observed = model_turbo_observed,
  Turbo_source = model_turbo_source, Threads_candidate = model_candidate,
  Threads_without_Phi = model_without_phi)
sensitivity_summary <- do.call(rbind, lapply(names(sensitivity_models), function(name) {
  model <- sensitivity_models[[name]]
  term <- if (startsWith(name, "Turbo")) "Max_Turbo_Frequency" else "nb_of_Threads"
  tab <- coef_table(model)
  cbind(check = name, n = nobs(model), tab[tab$term == term, ])
}))

# Độ nhạy với giá khoảng và các giá trị điền theo nhóm.
observed_groups <- with(reg, Processor_Base_Frequency_Source == "Observed" &
  TDP_Source == "Observed" & Launch_Year_Source == "Observed" &
  !startsWith(nb_of_Threads_Source, "Group_"))
data_checks <- list(Price_low = update(model2, Price_Low ~ .),
  Price_high = update(model2, Price_High ~ .),
  No_group_imputation = update(model2, data = reg[observed_groups, ]))
data_sensitivity <- do.call(rbind, lapply(names(data_checks), function(name) {
  model <- data_checks[[name]]
  tab <- coef_table(model)
  cbind(check = name, n = nobs(model), tab[tab$term %in% c("Cache", "nb_of_Threads",
    "Max_Turbo_Frequency", "Launch_Year_C"), ])
}))

# Sai số có thể phụ thuộc trong cùng dòng sản phẩm; tham chiếu df = G - 1.
cluster_df <- length(unique(reg$Product_Collection)) - 1L
cluster_vcov <- lapply(models, vcovCL, cluster = reg$Product_Collection,
  type = "HC1", cadjust = TRUE)
cluster_coefficients <- lapply(names(models), function(name) {
  coef_table(models[[name]], cluster_vcov[[name]], cluster_df)
})
names(cluster_coefficients) <- names(models)
cluster_rq2 <- wald(model2, added_terms, cluster_vcov$M2, cluster_df)
cluster_final <- wald(model2, removed_terms, cluster_vcov$M2, cluster_df)

status_model <- lm(Recommended_Customer_Price ~ Status,
  data = transform(status_data, Status = relevel(Status, "End of Life")))
status_cluster_df <- length(unique(status_data$Product_Collection)) - 1L
status_cluster_vcov <- vcovCL(status_model, cluster = status_data$Product_Collection,
  type = "HC1", cadjust = TRUE)
status_cluster <- coef_table(status_model, status_cluster_vcov, status_cluster_df)
segment_model <- lm(Recommended_Customer_Price ~ Vertical_Segment, data = reg)
segment_cluster_vcov <- vcovCL(segment_model, cluster = reg$Product_Collection,
  type = "HC1", cadjust = TRUE)
segment_cluster <- wald(segment_model, names(coef(segment_model))[-1],
  segment_cluster_vcov, cluster_df)
cluster_tests <- data.frame(test = c("Status", "Segment", "RQ2", "Reduction"),
  p_independent = c(welch$p.value, welch_anova$p.value, wald_rq2$p, wald_final$p),
  p_cluster = c(status_cluster$p[2], segment_cluster$p, cluster_rq2$p, cluster_final$p))

segment_means_model <- lm(Recommended_Customer_Price ~ 0 + Vertical_Segment, data = reg)
V <- vcovCL(segment_means_model, cluster = reg$Product_Collection, type = "HC1", cadjust = TRUE)
cluster_pairs <- do.call(rbind, combn(n_groups, 2, simplify = FALSE, FUN = function(pair) {
  contrast <- rep(0, n_groups)
  contrast[pair] <- c(1, -1)
  estimate <- sum(contrast * coef(segment_means_model))
  se <- sqrt(drop(t(contrast) %*% V %*% contrast))
  data.frame(group1 = levels(reg$Vertical_Segment)[pair[1]],
    group2 = levels(reg$Vertical_Segment)[pair[2]], estimate, se,
    p = 2 * pt(abs(estimate / se), cluster_df, lower.tail = FALSE))
}))
cluster_pairs$p_holm <- p.adjust(cluster_pairs$p, method = "holm")

# Chẩn đoán hồi quy và so sánh đa cộng tuyến.
plot_reg <- function(p, name, height = 4.2) {
  ggsave(file.path("output/figures", paste0(name, ".png")),
    p + theme_minimal(base_size = 12) +
      theme(panel.grid.minor = element_blank(), legend.position = "bottom"),
    width = 8.2, height = height, dpi = 240, bg = "white")
}
term_labels <- c(nb_of_Cores = "Số nhân (1 nhân)",
  Processor_Base_Frequency = "Xung cơ bản (GHz)", TDP = "TDP (W)",
  nb_of_Threads = "Số luồng (1 luồng)", Max_Turbo_Frequency = "Xung tối đa (GHz)",
  Cache = "Cache (MB)", Launch_Year_C = "Năm ra mắt (1 năm)",
  Vertical_SegmentMobile = "Mobile – Desktop", Vertical_SegmentEmbedded = "Embedded – Desktop",
  Vertical_SegmentServer = "Server – Desktop",
  "StatusEnd of Interactive Support" = "End of Interactive Support – EOL",
  StatusLaunched = "Launched – EOL")
coef_plot <- subset(coefficients$M2, term != "(Intercept)")
coef_plot$label <- factor(term_labels[coef_plot$term], levels = rev(unname(term_labels)))
coef_plot$contains_zero <- ifelse(coef_plot$lower <= 0 & coef_plot$upper >= 0,
  "Chứa 0", "Không chứa 0")
plot_reg(ggplot(coef_plot, aes(x = estimate, y = label, colour = contains_zero)) +
  geom_vline(xintercept = 0, linetype = 2, colour = "#647682") +
  geom_segment(aes(x = lower, xend = upper, yend = label), linewidth = .8) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = c("Chứa 0" = "#8A9299", "Không chứa 0" = "#2775A5")) +
  labs(x = "Hệ số và khoảng tin cậy 95% HC3 (USD/đơn vị)", y = NULL, colour = NULL),
  "coef_m2_ci", height = 5.3)

vif_labels <- c(nb_of_Cores = "Số nhân", nb_of_Threads = "Số luồng", TDP = "TDP",
  Cache = "Cache", Launch_Year_C = "Năm ra mắt")
vif_plot <- do.call(rbind, lapply(c("Candidate", "Final"), function(name) {
  tab <- subset(vif_results[[name]], term %in% names(vif_labels))
  transform(tab, model = name, label = vif_labels[term])
}))
vif_plot$label <- factor(vif_plot$label, levels = rev(unname(vif_labels)))
vif_plot$model <- factor(vif_plot$model, levels = c("Candidate", "Final"),
  labels = c("Ứng viên", "Mô hình cuối"))
plot_reg(ggplot(vif_plot, aes(x = GVIF, y = label, fill = model)) +
  geom_col(position = position_dodge2(width = .8, preserve = "single"), width = .65) +
  scale_fill_manual(values = c("Ứng viên" = "#8B9EAA", "Mô hình cuối" = "#2775A5")) +
  labs(x = "VIF", y = NULL, fill = NULL), "vif_reduction")

influence_m2 <- data.frame(row_id = reg$Row_ID, cook = cooks.distance(model2),
  family = ifelse(reg$CPU_Family == "Xeon Phi", "Xeon Phi", "CPU khác"))
cook_cutoff <- 4 / nrow(influence_m2)
plot_reg(ggplot(subset(influence_m2, cook > 0), aes(x = row_id, y = cook, colour = family)) +
  geom_hline(data = data.frame(cutoff = cook_cutoff),
    aes(yintercept = cutoff, linetype = "4/n"), colour = "#A3443B") +
  scale_linetype_manual(values = c("4/n" = "dashed")) +
  geom_point(alpha = .65, size = 1.5) + scale_y_log10() +
  scale_colour_manual(values = c("Xeon Phi" = "#A76518", "CPU khác" = "#2775A5")) +
  labs(x = "Row_ID sau loại trùng", y = "Cook's distance (thang logarit)", colour = NULL, linetype = NULL),
  "cooks_m2")

fitted_data <- data.frame(observed = reg$Recommended_Customer_Price,
  fitted = prediction, standardized = rstandard(model_final))
plot_reg(ggplot(fitted_data, aes(x = observed, y = fitted)) +
  geom_abline(slope = 1, intercept = 0, colour = "#647682", linetype = 2) +
  geom_hline(yintercept = 0, colour = "#A3443B", linetype = 3) +
  geom_point(colour = "#276A96", alpha = .45, size = 1.6) +
  coord_fixed(ratio = 1, xlim = c(0, max(fitted_data$observed)),
    ylim = range(fitted_data$fitted)) +
  labs(x = "Giá quan sát (USD)", y = "Giá ước lượng (USD)"), "observed_fitted_final", height = 4.6)
plot_reg(ggplot(fitted_data, aes(sample = standardized)) +
  stat_qq(colour = "#276A96", alpha = .65, size = 1.4) +
  stat_qq_line(colour = "#A3443B", linewidth = .8) +
  labs(x = "Phân vị chuẩn lý thuyết", y = "Phần dư chuẩn hóa"), "qq_residuals_final")

# Lưu các bảng kiểm định, hồi quy và chẩn đoán.
shapiro_table <- function(checks) {
  tests <- checks$shapiro
  data.frame(group = names(tests),
    W = vapply(tests, function(x) unname(x$statistic), numeric(1)),
    p = vapply(tests, function(x) x$p.value, numeric(1)))
}
levene_table <- function(checks) {
  x <- checks$levene
  data.frame(df1 = x$Df[1], df2 = x$Df[2], F = x[["F value"]][1],
    p = x[["Pr(>F)"]][1])
}
model_tables <- function(x) {
  do.call(rbind, lapply(names(x), function(name) cbind(model = name, x[[name]])))
}
tables <- list(
  status_summary = status_summary,
  status_shapiro = shapiro_table(status_checks),
  status_levene = levene_table(status_checks),
  welch_status = data.frame(t = unname(welch$statistic), df = unname(welch$parameter),
    p = welch$p.value, difference = status_difference,
    lower = welch$conf.int[1], upper = welch$conf.int[2]),
  segment_summary = segment_summary,
  segment_shapiro = shapiro_table(segment_checks),
  segment_levene = levene_table(segment_checks),
  welch_anova = data.frame(F = unname(welch_anova$statistic),
    df1 = unname(welch_anova$parameter[1]), df2 = unname(welch_anova$parameter[2]),
    p = welch_anova$p.value),
  games_howell = games_howell,
  coefficients_HC3 = model_tables(coefficients),
  model_fit = fit_summary,
  vif = model_tables(vif_results),
  drop_terms = data.frame(term = rownames(drop_tests), as.data.frame(drop_tests),
    check.names = FALSE),
  anova_M1_M2 = data.frame(model = c("M1", "M2"), as.data.frame(anova_m1_m2),
    check.names = FALSE),
  anova_Final_M2 = data.frame(model = c("Final", "M2"), as.data.frame(anova_final_m2),
    check.names = FALSE),
  model_comparisons_HC3 = rbind(cbind(test = "RQ2", wald_rq2),
    cbind(test = "Reduction", wald_final)),
  joint_tests_HC3 = joint_tests,
  sensitivity = sensitivity_summary,
  data_sensitivity = data_sensitivity,
  cluster_tests = cluster_tests,
  coefficients_cluster = model_tables(cluster_coefficients),
  status_cluster = status_cluster,
  cluster_pairs = cluster_pairs,
  residual_sd = data.frame(quartile = as.integer(names(residual_sd)),
    residual_sd = as.numeric(residual_sd)),
  influence_m2 = data.frame(Row_ID = reg$Row_ID, Processor_Number = reg$Processor_Number,
    CPU_Family = reg$CPU_Family, Cook_D = influence_m2$cook,
    leverage = unname(hatvalues(model2)), above_cutoff = influence_m2$cook > cook_cutoff),
  fitted_final = data.frame(Row_ID = reg$Row_ID, Processor_Number = reg$Processor_Number,
    observed = fitted_data$observed, fitted = fitted_data$fitted,
    residual = unname(errors), standardized = fitted_data$standardized)
)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
for (name in names(tables)) {
  write.csv(tables[[name]], file.path("output/tables", paste0(name, ".csv")),
    row.names = FALSE, fileEncoding = "UTF-8")
}
for (name in setdiff(names(tables), c("coefficients_cluster", "influence_m2", "fitted_final"))) {
  cat("\n", name, "\n", sep = "")
  print(tables[[name]], row.names = FALSE, digits = 5)
}
cat("\nCook's distance > 4/n: ", sum(influence_m2$cook > cook_cutoff), "\n", sep = "")
print(head(tables$influence_m2[order(-tables$influence_m2$Cook_D), ], 5), row.names = FALSE)
cat("\nNegative fitted prices: ", sum(prediction < 0), "\n", sep = "")
