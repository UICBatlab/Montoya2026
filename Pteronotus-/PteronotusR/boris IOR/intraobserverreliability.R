library(dplyr)
library(tidyr)
library(irr)
library(irrCAC)

# =========================================================
# STEP 1: Read in both rating sessions (BORIS CSV export format)
# =========================================================
rater1 <- read.csv("C:\\Users\\sloth\\Documents\\GitHub\\Montoya2026\\Pteronotus-\\PteronotusR\\boris IOR\\rater_try1.csv", stringsAsFactors = FALSE)
rater2 <- read.csv("C:\\Users\\sloth\\Documents\\GitHub\\Montoya2026\\Pteronotus-\\PteronotusR\\boris IOR\\rater_try2.csv", stringsAsFactors = FALSE)

# Keep only the columns we need
rater1 <- rater1 %>% select(Behavior, Behavioral.category, Behavior.type, Time)
rater2 <- rater2 %>% select(Behavior, Behavioral.category, Behavior.type, Time)

cat("Rater 1 (Try 1) rows:", nrow(rater1), "\n")
cat("Rater 2 (Try 2) rows:", nrow(rater2), "\n")

# =========================================================
# STEP 2: Build START/STOP intervals per behavior
# =========================================================
build_intervals <- function(df) {
  df <- df %>% arrange(Time)
  behaviors <- unique(df$Behavior)
  intervals_list <- list()
  
  for (b in behaviors) {
    sub <- df %>% filter(Behavior == b) %>% arrange(Time)
    starts <- sub$Time[sub$Behavior.type == "START"]
    stops  <- sub$Time[sub$Behavior.type == "STOP"]
    
    n <- min(length(starts), length(stops))
    if (length(starts) != length(stops)) {
      warning(paste0("Mismatched START/STOP count for '", b, "': ",
                     length(starts), " starts vs ", length(stops),
                     " stops. Using first ", n, " matched pairs."))
    }
    if (n > 0) {
      intervals_list[[b]] <- data.frame(
        behavior = b,
        start = starts[1:n],
        stop = stops[1:n]
      )
    }
  }
  
  bind_rows(intervals_list)
}

intervals1 <- build_intervals(rater1)
intervals2 <- build_intervals(rater2)

cat("\nRater 1 intervals by behavior:\n")
print(table(intervals1$behavior))
cat("\nRater 2 intervals by behavior:\n")
print(table(intervals2$behavior))

# =========================================================
# STEP 3: Define behavior groups
# =========================================================
# Behaviors that can co-occur with others (e.g. "Contact") get their own
# binary channel. Everything else is treated as mutually exclusive.
COOCCURRING_LABELS <- c("Contact")  # add more labels here if needed

all_behaviors <- union(intervals1$behavior, intervals2$behavior)
cooccurring_present <- intersect(COOCCURRING_LABELS, all_behaviors)
mutually_exclusive_behaviors <- setdiff(all_behaviors, cooccurring_present)

cat("\nMutually exclusive behavior set:", paste(mutually_exclusive_behaviors, collapse = ", "), "\n")
if (length(cooccurring_present) > 0) {
  cat("Co-occurring behaviors (separate channel):", paste(cooccurring_present, collapse = ", "), "\n")
} else {
  cat("No co-occurring behaviors (e.g. Contact) found in this dataset -- skipping that analysis.\n")
}

# =========================================================
# STEP 4: Epoch binning
# =========================================================
bin_size <- 0.5  # seconds -- shorter bouts (e.g. Echolocating) benefit from finer resolution

max_time <- max(
  max(intervals1$stop, na.rm = TRUE),
  max(intervals2$stop, na.rm = TRUE)
)
bins <- seq(0, max_time, by = bin_size)
cat("\nTotal observation length:", round(max_time, 1), "s |", length(bins), "epochs at", bin_size, "s bins\n")

# ---- 4a: Single-label epoch series for mutually exclusive behaviors ----
label_epochs <- function(intervals, bins, behavior_set) {
  intervals <- intervals %>% filter(behavior %in% behavior_set) %>% arrange(start)
  labels <- rep("None", length(bins))
  for (i in seq_len(nrow(intervals))) {
    idx <- which(bins >= intervals$start[i] & bins < intervals$stop[i])
    labels[idx] <- intervals$behavior[i]
  }
  labels
}

epochs1_excl <- label_epochs(intervals1, bins, mutually_exclusive_behaviors)
epochs2_excl <- label_epochs(intervals2, bins, mutually_exclusive_behaviors)

excl_df <- data.frame(time = bins, rater1 = epochs1_excl, rater2 = epochs2_excl)

# ---- 4b: Binary present/absent epoch series for co-occurring behaviors ----
cooccur_results <- list()
if (length(cooccurring_present) > 0) {
  for (lbl in cooccurring_present) {
    mark_epochs <- function(intervals, bins, label) {
      sub <- intervals %>% filter(behavior == label)
      present <- rep(0, length(bins))
      for (i in seq_len(nrow(sub))) {
        idx <- which(bins >= sub$start[i] & bins < sub$stop[i])
        present[idx] <- 1
      }
      present
    }
    c1 <- mark_epochs(intervals1, bins, lbl)
    c2 <- mark_epochs(intervals2, bins, lbl)
    cooccur_results[[lbl]] <- data.frame(time = bins, rater1 = c1, rater2 = c2)
  }
}

# =========================================================
# STEP 5: Reliability for mutually exclusive behaviors
# =========================================================
cat("\n========================================================\n")
cat("MUTUALLY EXCLUSIVE BEHAVIORS (epoch-based agreement)\n")
cat("========================================================\n")

cat("\n--- Cohen's Kappa ---\n")
kappa_excl <- kappa2(excl_df[, c("rater1", "rater2")])
print(kappa_excl)

cat("\n--- Gwet's AC1 ---\n")
ac1_excl <- gwet.ac1.raw(excl_df[, c("rater1", "rater2")])
print(ac1_excl)

cat("\n--- Confusion matrix (Rater1 rows vs Rater2 columns) ---\n")
print(table(excl_df$rater1, excl_df$rater2))

# =========================================================
# STEP 6: Reliability for co-occurring behaviors (if any)
# =========================================================
if (length(cooccur_results) > 0) {
  for (lbl in names(cooccur_results)) {
    cat("\n========================================================\n")
    cat(paste0(toupper(lbl), " (binary co-occurring channel)\n"))
    cat("========================================================\n")
    cdf <- cooccur_results[[lbl]]
    
    cat("\n--- Cohen's Kappa ---\n")
    print(kappa2(cdf[, c("rater1", "rater2")]))
    
    cat("\n--- Gwet's AC1 ---\n")
    print(gwet.ac1.raw(cdf[, c("rater1", "rater2")]))
  }
}

# =========================================================
# STEP 7: Supplementary duration-based ICC
# =========================================================
cat("\n========================================================\n")
cat("SUPPLEMENTARY: TOTAL DURATION PER BEHAVIOR (ICC)\n")
cat("========================================================\n")

duration_summary <- function(intervals) {
  intervals %>%
    group_by(behavior) %>%
    summarise(total_duration = sum(stop - start), .groups = "drop")
}

dur1 <- duration_summary(intervals1)
dur2 <- duration_summary(intervals2)

duration_compare <- full_join(dur1, dur2, by = "behavior", suffix = c("_try1", "_try2")) %>%
  mutate(across(starts_with("total_duration"), ~replace_na(., 0)))

cat("\nDuration comparison (seconds):\n")
print(duration_compare)

icc_result <- icc(duration_compare[, c("total_duration_try1", "total_duration_try2")],
                  model = "twoway", type = "agreement")
cat("\n--- ICC on total durations ---\n")
print(icc_result)

# =========================================================
# STEP 8: Save results summary to file
# =========================================================
sink("reliability_results_summary.txt")
cat("INTRA-OBSERVER RELIABILITY RESULTS\n")
cat("Subject: BZ2240 | Video: 20230427_122216\n")
cat("=====================================================\n\n")

cat("--- Mutually Exclusive Behaviors (epoch-based,", bin_size, "s bins) ---\n")
cat("Cohen's Kappa:", round(kappa_excl$value, 3), "| z =", round(kappa_excl$statistic, 3),
    "| p =", signif(kappa_excl$p.value, 3), "\n")
cat("Gwet's AC1:", round(ac1_excl$est$coeff.val, 3), "\n\n")

if (length(cooccur_results) > 0) {
  for (lbl in names(cooccur_results)) {
    cdf <- cooccur_results[[lbl]]
    k <- kappa2(cdf[, c("rater1", "rater2")])
    a <- gwet.ac1.raw(cdf[, c("rater1", "rater2")])
    cat("---", lbl, "(co-occurring binary channel) ---\n")
    cat("Cohen's Kappa:", round(k$value, 3), "| p =", signif(k$p.value, 3), "\n")
    cat("Gwet's AC1:", round(a$est$coeff.val, 3), "\n\n")
  }
} else {
  cat("--- No co-occurring behaviors (e.g. Contact) present in this observation ---\n\n")
}

cat("--- Duration Comparison (seconds) ---\n")
print(duration_compare)
cat("\n--- ICC on Total Durations ---\n")
print(icc_result)

sink()

cat("\n\nDone. Full results saved to absolutely nothing")