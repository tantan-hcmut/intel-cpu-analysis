cat("\nTiền xử lý dữ liệu\n")
raw <- read.csv("data/Intel_CPUs.csv", colClasses = "character",
  check.names = FALSE, na.strings = character(0), fileEncoding = "UTF-8")

raw[] <- lapply(raw, function(values) {
  values <- trimws(values)
  replace(values, toupper(values) %in% c("", "N/A", "NA", "NULL", "-"), NA_character_)
})

cpu <- unique(raw)
row.names(cpu) <- NULL
cpu$Row_ID <- seq_len(nrow(cpu))

# Kiểm tra định dạng trước khi tách số và quy đổi đơn vị.
formats <- c(Lithography = "^[0-9]+ nm$", nb_of_Cores = "^[0-9]+$",
  nb_of_Threads = "^[0-9]+$", TDP = "^[0-9]+(\\.[0-9]+)? W$",
  Processor_Base_Frequency = "^[0-9]+(\\.[0-9]+)? (GHz|MHz)$",
  Max_Turbo_Frequency = "^[0-9]+(\\.[0-9]+)? (GHz|MHz)$",
  Cache = "^[0-9]+(\\.[0-9]+)? (KB|MB)( |$)",
  Launch_Date = "'\\s*[0-9]{2}$",
  Recommended_Customer_Price = "^\\$[0-9,]+(\\.[0-9]+)?( - \\$[0-9,]+(\\.[0-9]+)?)?$")
for (field in names(formats)) {
  if (any(!is.na(cpu[[field]]) & !grepl(formats[[field]], cpu[[field]]))) {
    stop("Dinh dang chua duoc xu ly: ", field)
  }
}

first_number <- function(x) {
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x) & grepl("[0-9]", x)
  out[ok] <- as.numeric(regmatches(x[ok], regexpr("[0-9]+(\\.[0-9]+)?", x[ok])))
  out
}

to_ghz <- function(x) {
  out <- first_number(x)
  is_mhz <- !is.na(x) & grepl("MHz", x, ignore.case = TRUE)
  out[is_mhz] <- out[is_mhz] / 1000
  out
}

parse_price <- function(x) {
  if (is.na(x)) return(c(NA_real_, NA_real_))
  tokens <- regmatches(x, gregexpr("\\$[0-9,]+(\\.[0-9]+)?", x))[[1]]
  if (length(tokens) == 0L) return(c(NA_real_, NA_real_))
  vals <- as.numeric(gsub("[$,]", "", tokens))
  c(min(vals), max(vals))
}

# Giá dạng khoảng được lấy trung điểm theo USD.
price_mat <- do.call(rbind, lapply(cpu$Recommended_Customer_Price, parse_price))
cpu$Price_Low <- price_mat[, 1]
cpu$Price_High <- price_mat[, 2]
cpu$Price_Is_Range <- !is.na(cpu$Price_Low) & cpu$Price_High > cpu$Price_Low
cpu$Recommended_Customer_Price <- rowMeans(price_mat)
numeric_fields <- c("Lithography", "nb_of_Cores", "nb_of_Threads", "TDP")
frequency_fields <- c("Processor_Base_Frequency", "Max_Turbo_Frequency")
cpu[numeric_fields] <- lapply(cpu[numeric_fields], first_number)
cpu[frequency_fields] <- lapply(cpu[frequency_fields], to_ghz)

cache_raw <- cpu$Cache
cpu$Cache <- first_number(cache_raw)
is_kb <- !is.na(cache_raw) & grepl("KB", cache_raw, ignore.case = TRUE)
cpu$Cache[is_kb] <- cpu$Cache[is_kb] / 1024
cpu$Cache_Source_Type <- ifelse(
  is.na(cache_raw), "Missing",
  ifelse(grepl("SmartCache|Last Level", cache_raw, ignore.case = TRUE), "SmartCache/LLC",
    ifelse(grepl("\\bL3\\b", cache_raw, ignore.case = TRUE, perl = TRUE), "L3",
      ifelse(grepl("\\bL2\\b", cache_raw, ignore.case = TRUE, perl = TRUE), "L2", "Unspecified")))
)

year_two <- rep(NA_real_, nrow(cpu))
has_year <- !is.na(cpu$Launch_Date) & grepl("'\\s*[0-9]{2}$", cpu$Launch_Date)
year_two[has_year] <- as.numeric(sub(".*'\\s*([0-9]{2})$", "\\1", cpu$Launch_Date[has_year]))
cpu$Launch_Year <- ifelse(year_two <= 30, 2000 + year_two, 1900 + year_two)

# Tách Xeon Phi trước Xeon vì hai tên có chung phần đầu.
families <- c("Xeon Phi", "Xeon", "Atom", "Quark", "Celeron", "Pentium", "Core", "Itanium")
cpu$CPU_Family <- "Other"
for (family in families) {
  matches <- grepl(family, cpu$Product_Collection, ignore.case = TRUE)
  cpu$CPU_Family[cpu$CPU_Family == "Other" & matches] <- family
}

model_fields <- c("Recommended_Customer_Price", "nb_of_Cores", "Processor_Base_Frequency",
  "TDP", "Vertical_Segment", "Status", "nb_of_Threads", "Max_Turbo_Frequency", "Cache", "Launch_Year")
priced_mask <- is.finite(cpu$Recommended_Customer_Price) & cpu$Recommended_Customer_Price > 0
missing_before <- is.na(cpu[, model_fields])

# Xeon Phi được điền 4 luồng/nhân. Các dòng còn lại dùng Hyper-Threading khi có ghi nhận.
is_phi <- cpu$CPU_Family == "Xeon Phi"
ht_yes <- !is_phi & tolower(cpu$Intel_Hyper_Threading_Technology_) %in% "yes"
ht_no <- !is_phi & tolower(cpu$Intel_Hyper_Threading_Technology_) %in% "no"

expected_threads <- rep(NA_real_, nrow(cpu))
expected_threads[is_phi] <- 4 * cpu$nb_of_Cores[is_phi]
expected_threads[ht_yes] <- 2 * cpu$nb_of_Cores[ht_yes]
expected_threads[ht_no] <- cpu$nb_of_Cores[ht_no]

checked <- !is_phi & !is.na(cpu$nb_of_Threads) & !is.na(expected_threads)
matched <- cpu$nb_of_Threads[checked] == expected_threads[checked]
stopifnot(all(matched))
threads_missing <- is.na(cpu$nb_of_Threads)
fill_threads <- threads_missing & !is.na(expected_threads)
cpu$nb_of_Threads_Source <- ifelse(threads_missing, "Missing", "Observed")
cpu$nb_of_Threads[fill_threads] <- expected_threads[fill_threads]
cpu$nb_of_Threads_Source[fill_threads & is_phi] <- "Rule_XeonPhi"
cpu$nb_of_Threads_Source[fill_threads & ht_yes] <- "Rule_HT_Yes"
cpu$nb_of_Threads_Source[fill_threads & ht_no] <- "Rule_HT_No"

priced <- cpu[priced_mask, , drop = FALSE]
for (field in c("Processor_Base_Frequency", "TDP", "Cache", "Launch_Year")) {
  priced[[paste0(field, "_Source")]] <- ifelse(is.na(priced[[field]]), "Missing", "Observed")
}
same_group <- function(pool, row, keys) {
  keep <- rep(TRUE, nrow(pool))
  for (key in keys) {
    value <- row[[key]]
    keep <- keep & !is.na(pool[[key]]) & !is.na(value) & pool[[key]] == value
  }
  keep
}

# Chỉ suy ra theo nhóm Xeon nếu ít nhất hai CPU có cùng tỉ lệ luồng/nhân.
for (i in which(is.na(priced$nb_of_Threads) & priced$CPU_Family == "Xeon")) {
  keys <- c("Product_Collection", "Vertical_Segment", "Lithography", "nb_of_Cores")
  matches <- same_group(cpu, priced[i, , drop = FALSE], keys)
  ratios <- cpu$nb_of_Threads[matches] / cpu$nb_of_Cores[matches]
  ratios <- ratios[is.finite(ratios)]
  if (length(ratios) >= 2 && length(unique(ratios)) == 1) {
    priced$nb_of_Threads[i] <- priced$nb_of_Cores[i] * ratios[1]
    priced$nb_of_Threads_Source[i] <- "Group_CollectionSegmentLithoCores_HT"
  }
}

atom_z <- function(x) !is.na(x) & grepl("^(Z|x[357]-Z)", x, ignore.case = TRUE)
atom_ref <- cpu$CPU_Family == "Atom" & !is.na(cpu$Vertical_Segment) & cpu$Vertical_Segment == "Mobile" &
  atom_z(cpu$Processor_Number)
j_series <- function(x) !is.na(x) & grepl("Processor J Series", x, fixed = TRUE)
keys_by_field <- list(
  Processor_Base_Frequency = c("Product_Collection", "Vertical_Segment", "nb_of_Cores"),
  TDP = c("CPU_Family", "Vertical_Segment", "nb_of_Cores"),
  Cache = c("Product_Collection", "Vertical_Segment", "nb_of_Cores"),
  Launch_Year = c("Product_Collection", "Vertical_Segment", "Lithography")
)
# Tra nhóm trên toàn bộ mẫu sau bỏ trùng, kể cả CPU không có giá.
for (field in names(keys_by_field)) {
  for (i in which(is.na(priced[[field]]))) {
    row <- priced[i, , drop = FALSE]
    matches <- same_group(cpu, row, keys_by_field[[field]])
    source <- "Median_Group"
    # Các mẫu Quark khác dòng không được dùng làm giá trị tham chiếu.
    if (field %in% c("TDP", "Cache") && row$CPU_Family == "Quark") next
    if (field == "TDP" && row$CPU_Family == "Atom" &&
        isTRUE(row$Vertical_Segment == "Mobile") && atom_z(row$Processor_Number)) {
      matches <- atom_ref
      source <- "Median_AtomMobileZ"
    }
    if (field == "Launch_Year" && j_series(row$Product_Collection) &&
        row$CPU_Family %in% c("Pentium", "Celeron")) {
      matches <- same_group(cpu, row, c("Vertical_Segment", "Lithography", "nb_of_Cores")) &
        cpu$CPU_Family %in% c("Pentium", "Celeron") & j_series(cpu$Product_Collection)
    }
    matches <- matches & is.finite(cpu[[field]])
    values <- cpu[[field]][matches]
    if (length(values) < 2) next
    if (field == "Cache" && length(unique(cpu$Cache_Source_Type[matches])) != 1) next
    estimate <- median(values)
    if (field == "Launch_Year") estimate <- round(estimate)
    priced[[field]][i] <- estimate
    priced[[paste0(field, "_Source")]][i] <- source
  }
}

# Giữ nguồn để phân biệt Turbo ghi nhận với giá trị đại diện.
missing_turbo <- is.na(priced$Max_Turbo_Frequency)
fill_turbo <- missing_turbo & !is.na(priced$Processor_Base_Frequency)
priced$Max_Turbo_Frequency_Source <- ifelse(missing_turbo, "Missing", "Observed")
priced$Max_Turbo_Frequency[fill_turbo] <- priced$Processor_Base_Frequency[fill_turbo]
priced$Max_Turbo_Frequency_Source[fill_turbo] <- "Base_Frequency"

complete <- complete.cases(priced[, model_fields])
removed <- priced[!complete, c("Row_ID", "Processor_Number", "Product_Collection",
  "Vertical_Segment", "Recommended_Customer_Price", "TDP", "Cache")]
analysis <- priced[complete, , drop = FALSE]
row.names(analysis) <- NULL

analysis$Vertical_Segment <- factor(analysis$Vertical_Segment,
  levels = c("Desktop", "Mobile", "Embedded", "Server"))
analysis$Status <- factor(analysis$Status,
  levels = c("End of Interactive Support", "End of Life", "Launched"))

stopifnot(
  nrow(analysis) > 0, !anyNA(analysis[model_fields]),
  all(is.finite(analysis$Recommended_Customer_Price) & analysis$Recommended_Customer_Price > 0),
  all(analysis$Max_Turbo_Frequency > 0 & analysis$Processor_Base_Frequency > 0),
  all(analysis$Max_Turbo_Frequency >= analysis$Processor_Base_Frequency),
  all(analysis$nb_of_Cores >= 1 & analysis$nb_of_Cores == round(analysis$nb_of_Cores)),
  all(analysis$nb_of_Threads >= analysis$nb_of_Cores),
  all(analysis$nb_of_Threads == round(analysis$nb_of_Threads)),
  all(analysis$TDP > 0 & analysis$Cache >= 0),
  all(analysis$Launch_Year >= 1900 & analysis$Launch_Year <= 2030)
)

source_fields <- c("nb_of_Threads", "Processor_Base_Frequency", "TDP", "Cache",
  "Launch_Year", "Max_Turbo_Frequency")
export_cols <- c(model_fields, "Lithography", "Processor_Number",
  "Product_Collection", "CPU_Family", "Price_Low", "Price_High", "Price_Is_Range",
  "Cache_Source_Type", paste0(source_fields, "_Source"), "Row_ID")

output_file <- "output/Intel_CPUs_Clean.csv"
dir.create("output", showWarnings = FALSE)
write.csv(analysis[, export_cols], output_file, row.names = FALSE, na = "", fileEncoding = "UTF-8")

sample_flow <- c(raw = nrow(raw), deduplicated = nrow(cpu),
  priced = nrow(priced), analysis = nrow(analysis))
missing_counts <- data.frame(
  deduplicated = colSums(missing_before),
  before_imputation = colSums(missing_before[priced_mask, , drop = FALSE]),
  after_imputation = colSums(is.na(priced[model_fields])))
thread_rule <- c(checked = length(matched), matched = sum(matched))

segment_levels <- levels(analysis$Vertical_Segment)
coverage_by_segment <- table(factor(cpu$Vertical_Segment, levels = segment_levels))
coverage_by_segment <- data.frame(
  segment = segment_levels,
  deduplicated = as.integer(coverage_by_segment),
  priced = as.integer(table(factor(priced$Vertical_Segment, levels = segment_levels))),
  analysis = as.integer(table(analysis$Vertical_Segment)),
  turbo_recorded = as.integer(table(analysis$Vertical_Segment[
    analysis$Max_Turbo_Frequency_Source == "Observed"])))
coverage_by_segment$priced_percent <- 100 * coverage_by_segment$priced /
  coverage_by_segment$deduplicated
coverage_by_segment$turbo_proxy <- coverage_by_segment$analysis -
  coverage_by_segment$turbo_recorded

# Lưu kết quả tiền xử lý và kiểm tra dữ liệu.
imputation_sources <- do.call(rbind, lapply(source_fields, function(field) {
  counts <- table(analysis[[paste0(field, "_Source")]])
  data.frame(variable = field, source = names(counts), n = as.integer(counts))
}))
tables <- list(
  sample_flow = data.frame(stage = names(sample_flow), n = as.integer(sample_flow)),
  missing_counts = data.frame(variable = rownames(missing_counts), missing_counts),
  coverage = coverage_by_segment,
  removed_rows = removed,
  thread_rule = data.frame(check = names(thread_rule), n = as.integer(thread_rule)),
  imputation_sources = imputation_sources
)
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
for (name in names(tables)) {
  write.csv(tables[[name]], file.path("output/tables", paste0(name, ".csv")),
    row.names = FALSE, fileEncoding = "UTF-8")
  cat("\n", name, "\n", sep = "")
  print(tables[[name]], row.names = FALSE, digits = 6)
}
