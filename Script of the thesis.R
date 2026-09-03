# ============================================================
# MASTER'S THESIS — FINAL ANALYSIS SCRIPT
# Pelagic deep-sea fauna among Mid-Atlantic Ridge vent fields
#
# Final analytical unit:
#   - Individual dataset contains PELAGIC observations only.
#   - Community/richness/depth inference uses ROV dives as sampling units.
#   - Formal vent-field tests use fields with replicated dives:
#       Lucky Strike, Rainbow, Broken Spur
#   - Lost City and Menez Gwen are retained descriptively because each
#     currently has only one sampled dive.
# ============================================================


# ============================================================
# 0. PACKAGES, REPRODUCIBILITY, AND OUTPUT FOLDER
# ============================================================

required_packages <- c(
  "readxl",
  "dplyr",
  "tidyr",
  "vegan",
  "permute",
  "ggplot2",
  "lme4",
  "emmeans"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Install the following packages before running the script: ",
    paste(missing_packages, collapse = ", "),
    "\nExample: install.packages(c(",
    paste(sprintf('"%s"', missing_packages), collapse = ", "),
    "))"
  )
}

library(readxl)
library(dplyr)
library(tidyr)
library(vegan)
library(ggplot2)
library(lme4)
library(emmeans)

SEED <- 20260903
N_PERM <- 9999
set.seed(SEED)

output_dir <- "thesis_outputs"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

cat("Output folder:", normalizePath(output_dir), "\n")


# ============================================================
# 1. IMPORT FINAL PELAGIC DATASET
# ============================================================

data_file <- "final_master_individual_dataset_vent.xlsm"

if (!file.exists(data_file)) {
  message(
    "\nThe workbook was not found in the current working directory.\n",
    "Select final_master_individual_dataset.xlsm manually."
  )
  data_file <- file.choose()
}

dat_raw <- read_excel(
  path = data_file,
  sheet = "Pelagic"
)

required_columns <- c(
  "Image_ID",
  "Expedition",
  "Dive",
  "Vent field",
  "Source_Image",
  "Time",
  "Depth_m",
  "Altitude_m",
  "Taxon",
  "Confidence",
  "Position_class"
)

missing_columns <- setdiff(required_columns, names(dat_raw))

if (length(missing_columns) > 0) {
  stop(
    "Required columns are missing from the Pelagic sheet: ",
    paste(missing_columns, collapse = ", ")
  )
}

to_numeric_safe <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

dat <- dat_raw %>%
  rename(Vent_field = `Vent field`) %>%
  mutate(
    Image_ID = trimws(as.character(Image_ID)),
    Expedition = trimws(as.character(Expedition)),
    Dive = trimws(as.character(Dive)),
    Vent_field = trimws(as.character(Vent_field)),
    Source_Image = trimws(as.character(Source_Image)),
    Taxon = trimws(as.character(Taxon)),
    Confidence = trimws(as.character(Confidence)),
    Position_class = tolower(trimws(as.character(Position_class))),
    Depth_m = to_numeric_safe(Depth_m),
    Altitude_m = to_numeric_safe(Altitude_m),

    # Standardize labels that should not be split by capitalization.
    Taxon = case_when(
      tolower(Taxon) == "unknown" ~ "unknown",
      tolower(Taxon) == "cnidaria" ~ "Cnidaria",
      TRUE ~ Taxon
    ),

    # Expedition + Dive guarantees a unique sampling-unit identifier.
    Dive_ID = paste(Expedition, Dive, sep = "__")
  )

vent_field_order <- c(
  "Menez Gwen",
  "Lucky Strike",
  "Rainbow",
  "Lost City",
  "Broken Spur"
)

dat <- dat %>%
  mutate(
    Vent_field = factor(Vent_field, levels = vent_field_order)
  )


# ============================================================
# 2. DATA QUALITY CONTROL
# ============================================================

cat("\n================ DATA QC ================\n")

cat("Number of pelagic observations:", nrow(dat), "\n")
cat("Number of unique Image_IDs:", dplyr::n_distinct(dat$Image_ID), "\n")
cat("Number of unique dives:", dplyr::n_distinct(dat$Dive_ID), "\n")

if (nrow(dat) != 918) {
  warning(
    "Current dataset contains ", nrow(dat),
    " rows rather than the expected 918. ",
    "If you intentionally edited the final dataset, update this QC expectation."
  )
}

if (anyDuplicated(dat$Image_ID) > 0) {
  dup_ids <- unique(dat$Image_ID[duplicated(dat$Image_ID)])
  write.csv(
    data.frame(Image_ID = dup_ids),
    file.path(output_dir, "QC_duplicate_Image_IDs.csv"),
    row.names = FALSE
  )
  stop("Duplicate Image_ID values were detected. Check QC_duplicate_Image_IDs.csv.")
}

if (any(is.na(dat$Vent_field))) {
  stop("At least one observation has a missing or unrecognized Vent_field.")
}

if (any(is.na(dat$Depth_m))) {
  stop("At least one observation has missing/non-numeric Depth_m.")
}

if (any(is.na(dat$Taxon) | dat$Taxon == "")) {
  stop("At least one observation has a missing Taxon.")
}

if (any(dat$Position_class != "pelagic")) {
  stop(
    "The Pelagic sheet contains one or more rows not classified as pelagic. ",
    "Review Position_class before analysis."
  )
}

unexpected_fields <- setdiff(
  unique(as.character(dat$Vent_field)),
  vent_field_order
)

if (length(unexpected_fields) > 0) {
  warning(
    "Unexpected vent-field labels detected: ",
    paste(unexpected_fields, collapse = ", ")
  )
}

qc_summary <- data.frame(
  Metric = c(
    "Pelagic observations",
    "Unique Image_IDs",
    "Unique dives",
    "Missing depth",
    "Missing altitude",
    "Missing vent field",
    "Unknown taxon observations",
    "Duplicate Image_IDs"
  ),
  Value = c(
    nrow(dat),
    n_distinct(dat$Image_ID),
    n_distinct(dat$Dive_ID),
    sum(is.na(dat$Depth_m)),
    sum(is.na(dat$Altitude_m)),
    sum(is.na(dat$Vent_field)),
    sum(dat$Taxon == "unknown"),
    sum(duplicated(dat$Image_ID))
  )
)

print(qc_summary)

write.csv(
  qc_summary,
  file.path(output_dir, "QC_summary.csv"),
  row.names = FALSE
)

# Save a plain CSV snapshot used by this analysis.
write.csv(
  dat,
  file.path(output_dir, "pelagic_dataset_analysis_snapshot.csv"),
  row.names = FALSE
)


# ============================================================
# 3. DESCRIPTIVE DATASET SUMMARY
# ============================================================

cat("\n================ DESCRIPTIVE SUMMARY ================\n")

field_summary <- dat %>%
  group_by(Vent_field) %>%
  summarise(
    Pelagic_observations = n(),
    Dives = n_distinct(Dive_ID),
    Expeditions = n_distinct(Expedition),
    Depth_available = sum(!is.na(Depth_m)),
    Altitude_available = sum(!is.na(Altitude_m)),
    .groups = "drop"
  )

print(field_summary)

write.csv(
  field_summary,
  file.path(output_dir, "Table_dataset_summary_by_vent_field.csv"),
  row.names = FALSE
)

expedition_summary <- dat %>%
  group_by(Expedition) %>%
  summarise(
    Pelagic_observations = n(),
    Dives = n_distinct(Dive_ID),
    Altitude_available = sum(!is.na(Altitude_m)),
    .groups = "drop"
  )

write.csv(
  expedition_summary,
  file.path(output_dir, "Table_dataset_summary_by_expedition.csv"),
  row.names = FALSE
)

taxon_summary <- dat %>%
  count(Taxon, name = "Pelagic_observations", sort = TRUE)

print(taxon_summary)

write.csv(
  taxon_summary,
  file.path(output_dir, "Table_pelagic_taxon_counts.csv"),
  row.names = FALSE
)

confidence_summary <- dat %>%
  count(Confidence, name = "Observations", sort = TRUE)

write.csv(
  confidence_summary,
  file.path(output_dir, "Table_identification_confidence.csv"),
  row.names = FALSE
)

field_taxon_counts <- dat %>%
  count(Vent_field, Taxon, name = "Observations") %>%
  arrange(Vent_field, desc(Observations))

write.csv(
  field_taxon_counts,
  file.path(output_dir, "Table_taxon_counts_by_vent_field.csv"),
  row.names = FALSE
)


# ============================================================
# 4. DEFINE REPLICATED VENT FIELDS FOR FORMAL INFERENCE
# ============================================================

replicated_fields <- c(
  "Lucky Strike",
  "Rainbow",
  "Broken Spur"
)

dat_rep <- dat %>%
  filter(as.character(Vent_field) %in% replicated_fields) %>%
  mutate(
    Vent_field = factor(
      as.character(Vent_field),
      levels = replicated_fields
    )
  )

replication_check <- dat_rep %>%
  group_by(Vent_field) %>%
  summarise(
    Observations = n(),
    Dives = n_distinct(Dive_ID),
    .groups = "drop"
  )

cat("\nReplicated fields used for formal inference:\n")
print(replication_check)

if (any(replication_check$Dives < 2)) {
  stop("A vent field selected for formal inference has fewer than two dives.")
}

write.csv(
  replication_check,
  file.path(output_dir, "QC_replicated_vent_fields.csv"),
  row.names = FALSE
)


# ============================================================
# 5. TAXONOMIC OCCURRENCE / NON-DETECTION BY DIVE
# ============================================================
# This section does NOT create artificial video-level zeros.
# It simply summarizes whether each identified taxonomic category
# was or was not recorded within each sampled dive.

all_dive_meta <- dat %>%
  distinct(Dive_ID, Expedition, Dive, Vent_field)

identified_taxa <- sort(unique(dat$Taxon[dat$Taxon != "unknown"]))

taxon_occurrence_dive <- expand_grid(
  Dive_ID = all_dive_meta$Dive_ID,
  Taxon = identified_taxa
) %>%
  left_join(
    all_dive_meta,
    by = "Dive_ID"
  ) %>%
  left_join(
    dat %>%
      filter(Taxon != "unknown") %>%
      count(Dive_ID, Taxon, name = "N_observations"),
    by = c("Dive_ID", "Taxon")
  ) %>%
  mutate(
    N_observations = replace_na(N_observations, 0L),
    Present = as.integer(N_observations > 0)
  )

taxon_occurrence_field <- taxon_occurrence_dive %>%
  group_by(Vent_field, Taxon) %>%
  summarise(
    Dives_sampled = n_distinct(Dive_ID),
    Dives_present = sum(Present),
    Dives_not_detected = Dives_sampled - Dives_present,
    Proportion_dives_present = Dives_present / Dives_sampled,
    .groups = "drop"
  )

write.csv(
  taxon_occurrence_field,
  file.path(output_dir, "Table_taxon_occurrence_by_vent_field.csv"),
  row.names = FALSE
)


# ============================================================
# 6. OBSERVED TAXONOMIC-GROUP RICHNESS PER DIVE
# ============================================================

richness_counts <- dat %>%
  filter(Taxon != "unknown") %>%
  distinct(Dive_ID, Taxon) %>%
  count(Dive_ID, name = "Richness")

richness_all <- all_dive_meta %>%
  left_join(richness_counts, by = "Dive_ID") %>%
  mutate(
    Richness = replace_na(Richness, 0L)
  )

richness_field_summary <- richness_all %>%
  group_by(Vent_field) %>%
  summarise(
    Dives = n(),
    Median_richness = median(Richness),
    Q1 = quantile(Richness, 0.25),
    Q3 = quantile(Richness, 0.75),
    IQR = IQR(Richness),
    Minimum = min(Richness),
    Maximum = max(Richness),
    .groups = "drop"
  )

print(richness_field_summary)

write.csv(
  richness_all,
  file.path(output_dir, "Data_dive_level_richness.csv"),
  row.names = FALSE
)

write.csv(
  richness_field_summary,
  file.path(output_dir, "Table_richness_summary_all_vent_fields.csv"),
  row.names = FALSE
)

richness_rep <- richness_all %>%
  filter(as.character(Vent_field) %in% replicated_fields) %>%
  mutate(
    Vent_field = factor(as.character(Vent_field), levels = replicated_fields)
  )

kw_richness <- kruskal.test(Richness ~ Vent_field, data = richness_rep)

H_rich <- unname(kw_richness$statistic)
df_rich <- unname(kw_richness$parameter)
p_rich <- kw_richness$p.value
n_rich <- nrow(richness_rep)
k_rich <- nlevels(richness_rep$Vent_field)

epsilon2_rich <- max(
  0,
  (H_rich - k_rich + 1) / (n_rich - k_rich)
)

richness_test <- data.frame(
  Test = "Kruskal-Wallis",
  Statistic_H = H_rich,
  df = df_rich,
  p_value = p_rich,
  epsilon_squared = epsilon2_rich
)

cat("\nRichness Kruskal-Wallis test:\n")
print(richness_test)

write.csv(
  richness_test,
  file.path(output_dir, "Result_richness_Kruskal_Wallis.csv"),
  row.names = FALSE
)

if (p_rich < 0.05) {
  pw_richness <- pairwise.wilcox.test(
    richness_rep$Richness,
    richness_rep$Vent_field,
    p.adjust.method = "holm",
    exact = FALSE
  )

  pw_richness_df <- as.data.frame(as.table(pw_richness$p.value))
  names(pw_richness_df) <- c("Group1", "Group2", "Holm_adjusted_p")
  pw_richness_df <- pw_richness_df %>% filter(!is.na(Holm_adjusted_p))

  write.csv(
    pw_richness_df,
    file.path(output_dir, "Result_richness_pairwise_Wilcoxon.csv"),
    row.names = FALSE
  )
}

p_richness <- ggplot(
  richness_all,
  aes(x = Vent_field, y = Richness)
) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.12, height = 0, size = 2) +
  labs(
    x = "Vent field",
    y = "Observed taxonomic-group richness per dive"
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 25, hjust = 1)
  )

ggsave(
  file.path(output_dir, "Figure_richness_by_vent_field.png"),
  p_richness,
  width = 7.2,
  height = 5.0,
  dpi = 300
)


# ============================================================
# 7. BUILD DIVE × TAXON COMMUNITY MATRIX
# ============================================================

community_counts <- dat_rep %>%
  filter(Taxon != "unknown") %>%
  count(Dive_ID, Vent_field, Taxon, name = "N")

community_wide <- community_counts %>%
  pivot_wider(
    names_from = Taxon,
    values_from = N,
    values_fill = 0
  ) %>%
  arrange(Vent_field, Dive_ID)

community_meta <- community_wide %>%
  select(Dive_ID, Vent_field) %>%
  as.data.frame()

community_meta$Vent_field <- factor(
  community_meta$Vent_field,
  levels = replicated_fields
)

community_mat <- community_wide %>%
  select(-Dive_ID, -Vent_field) %>%
  as.data.frame()

rownames(community_mat) <- community_wide$Dive_ID
rownames(community_meta) <- community_wide$Dive_ID

if (!identical(rownames(community_mat), rownames(community_meta))) {
  stop("Community matrix and metadata are not aligned.")
}

if (any(rowSums(community_mat) == 0)) {
  stop("At least one dive contains no identified taxa after excluding 'unknown'.")
}

write.csv(
  cbind(
    Dive_ID = rownames(community_mat),
    community_meta["Vent_field"],
    community_mat
  ),
  file.path(output_dir, "Data_dive_taxon_community_matrix.csv"),
  row.names = FALSE
)


# ============================================================
# 8. BRAY-CURTIS: RELATIVE TAXONOMIC COMPOSITION
# ============================================================

community_rel <- vegan::decostand(
  community_mat,
  method = "total"
)

bray_dist <- vegan::vegdist(
  community_rel,
  method = "bray"
)

set.seed(SEED)
bray_permanova <- vegan::adonis2(
  bray_dist ~ Vent_field,
  data = community_meta,
  permutations = N_PERM
)

bray_permanova_df <- data.frame(
  Term = rownames(as.data.frame(bray_permanova)),
  as.data.frame(bray_permanova),
  row.names = NULL
)

cat("\nBray-Curtis PERMANOVA:\n")
print(bray_permanova_df)

write.csv(
  bray_permanova_df,
  file.path(output_dir, "Result_Bray_PERMANOVA.csv"),
  row.names = FALSE
)

set.seed(SEED)
bray_dispersion <- vegan::betadisper(
  bray_dist,
  group = community_meta$Vent_field,
  type = "median"
)

bray_permdisp <- vegan::permutest(
  bray_dispersion,
  permutations = N_PERM
)

bray_permdisp_df <- data.frame(
  Term = rownames(as.data.frame(bray_permdisp$tab)),
  as.data.frame(bray_permdisp$tab),
  row.names = NULL
)

cat("\nBray-Curtis PERMDISP:\n")
print(bray_permdisp_df)

write.csv(
  bray_permdisp_df,
  file.path(output_dir, "Result_Bray_PERMDISP.csv"),
  row.names = FALSE
)

bray_summary <- data.frame(
  Minimum = min(bray_dist),
  Q1 = unname(quantile(bray_dist, 0.25)),
  Median = median(bray_dist),
  Mean = mean(bray_dist),
  Q3 = unname(quantile(bray_dist, 0.75)),
  Maximum = max(bray_dist)
)

write.csv(
  bray_summary,
  file.path(output_dir, "Result_Bray_dissimilarity_summary.csv"),
  row.names = FALSE
)


# ============================================================
# 9. JACCARD: PRESENCE-ABSENCE COMPOSITION
# ============================================================

community_pa <- (community_mat > 0) * 1

jaccard_dist <- vegan::vegdist(
  community_pa,
  method = "jaccard",
  binary = TRUE
)

set.seed(SEED)
jaccard_permanova <- vegan::adonis2(
  jaccard_dist ~ Vent_field,
  data = community_meta,
  permutations = N_PERM
)

jaccard_permanova_df <- data.frame(
  Term = rownames(as.data.frame(jaccard_permanova)),
  as.data.frame(jaccard_permanova),
  row.names = NULL
)

cat("\nJaccard PERMANOVA:\n")
print(jaccard_permanova_df)

write.csv(
  jaccard_permanova_df,
  file.path(output_dir, "Result_Jaccard_PERMANOVA.csv"),
  row.names = FALSE
)

set.seed(SEED)
jaccard_dispersion <- vegan::betadisper(
  jaccard_dist,
  group = community_meta$Vent_field,
  type = "median"
)

jaccard_permdisp <- vegan::permutest(
  jaccard_dispersion,
  permutations = N_PERM
)

jaccard_permdisp_df <- data.frame(
  Term = rownames(as.data.frame(jaccard_permdisp$tab)),
  as.data.frame(jaccard_permdisp$tab),
  row.names = NULL
)

cat("\nJaccard PERMDISP:\n")
print(jaccard_permdisp_df)

write.csv(
  jaccard_permdisp_df,
  file.path(output_dir, "Result_Jaccard_PERMDISP.csv"),
  row.names = FALSE
)


# ============================================================
# 10. PAIRWISE PERMANOVA WITH HOLM CORRECTION
# ============================================================

pairwise_permanova <- function(
    mat,
    meta,
    method = "bray",
    binary = FALSE,
    permutations = N_PERM,
    seed = SEED) {

  groups <- levels(droplevels(meta$Vent_field))
  pairs <- combn(groups, 2, simplify = FALSE)

  out <- vector("list", length(pairs))

  for (i in seq_along(pairs)) {

    g <- pairs[[i]]
    keep <- meta$Vent_field %in% g

    sub_meta <- droplevels(meta[keep, , drop = FALSE])
    sub_mat <- mat[keep, , drop = FALSE]

    d <- vegan::vegdist(
      sub_mat,
      method = method,
      binary = binary
    )

    set.seed(seed + i)

    fit <- vegan::adonis2(
      d ~ Vent_field,
      data = sub_meta,
      permutations = permutations
    )

    fit_df <- as.data.frame(fit)

    # adonis2 may label the tested row "Model" rather than by the
    # predictor name when the response is a precomputed distance object.
    # The first row is the tested model term; Residual and Total follow.
    model_row <- fit_df[1, , drop = FALSE]

    out[[i]] <- data.frame(
      Group1 = g[1],
      Group2 = g[2],
      pseudo_F = model_row$F,
      R2 = model_row$R2,
      Raw_p = model_row$`Pr(>F)`
    )
  }

  result <- bind_rows(out)
  result$Holm_adjusted_p <- p.adjust(result$Raw_p, method = "holm")
  result
}

bray_overall_p <- as.data.frame(bray_permanova)[1, "Pr(>F)"]

if (!is.na(bray_overall_p) && bray_overall_p < 0.05) {

  bray_pairwise <- pairwise_permanova(
    mat = community_rel,
    meta = community_meta,
    method = "bray",
    binary = FALSE
  )

  cat("\nPairwise Bray-Curtis PERMANOVA:\n")
  print(bray_pairwise)

  write.csv(
    bray_pairwise,
    file.path(output_dir, "Result_Bray_pairwise_PERMANOVA_Holm.csv"),
    row.names = FALSE
  )

} else {
  cat(
    "\nBray-Curtis omnibus PERMANOVA was not significant; ",
    "pairwise Bray tests were not treated as primary follow-up tests.\n",
    sep = ""
  )
}

jaccard_overall_p <- as.data.frame(jaccard_permanova)[1, "Pr(>F)"]

if (!is.na(jaccard_overall_p) && jaccard_overall_p < 0.05) {

  jaccard_pairwise <- pairwise_permanova(
    mat = community_pa,
    meta = community_meta,
    method = "jaccard",
    binary = TRUE
  )

  cat("\nPairwise Jaccard PERMANOVA:\n")
  print(jaccard_pairwise)

  write.csv(
    jaccard_pairwise,
    file.path(output_dir, "Result_Jaccard_pairwise_PERMANOVA_Holm.csv"),
    row.names = FALSE
  )

} else {
  cat(
    "\nJaccard omnibus PERMANOVA was not significant; ",
    "pairwise Jaccard tests were not treated as primary follow-up tests.\n",
    sep = ""
  )
}


# ============================================================
# 11. NMDS ORDINATION
# ============================================================

set.seed(SEED)

nmds <- vegan::metaMDS(
  bray_dist,
  k = 2,
  trymax = 200,
  autotransform = FALSE,
  trace = FALSE
)

nmds_scores <- as.data.frame(vegan::scores(nmds, display = "sites"))
nmds_scores$Dive_ID <- rownames(nmds_scores)
nmds_scores$Vent_field <- community_meta[
  nmds_scores$Dive_ID,
  "Vent_field"
]

cat("\nNMDS stress:", nmds$stress, "\n")

write.csv(
  nmds_scores,
  file.path(output_dir, "Data_NMDS_scores.csv"),
  row.names = FALSE
)

write.csv(
  data.frame(Stress = nmds$stress),
  file.path(output_dir, "Result_NMDS_stress.csv"),
  row.names = FALSE
)

p_nmds <- ggplot(
  nmds_scores,
  aes(x = NMDS1, y = NMDS2, shape = Vent_field)
) +
  geom_point(size = 3) +
  labs(
    x = "NMDS1",
    y = "NMDS2",
    shape = "Vent field"
  ) +
  theme_classic(base_size = 12)

ggsave(
  file.path(output_dir, "Figure_NMDS_vent_fields.png"),
  p_nmds,
  width = 6.5,
  height = 5.2,
  dpi = 300
)


# ============================================================
# 12. OBSERVATION DEPTH BY VENT FIELD
# ============================================================
# This is the depth associated with pelagic observations.
# It is not interpreted as an animal depth preference in isolation.

depth_dive <- dat %>%
  group_by(Dive_ID, Expedition, Dive, Vent_field) %>%
  summarise(
    Median_observation_depth_m = median(Depth_m, na.rm = TRUE),
    Q1_observation_depth_m = quantile(Depth_m, 0.25, na.rm = TRUE),
    Q3_observation_depth_m = quantile(Depth_m, 0.75, na.rm = TRUE),
    Minimum_observation_depth_m = min(Depth_m, na.rm = TRUE),
    Maximum_observation_depth_m = max(Depth_m, na.rm = TRUE),
    Pelagic_observations = n(),
    .groups = "drop"
  )

depth_field_summary <- depth_dive %>%
  group_by(Vent_field) %>%
  summarise(
    Dives = n(),
    Median_of_dive_medians_m = median(Median_observation_depth_m),
    Q1 = quantile(Median_observation_depth_m, 0.25),
    Q3 = quantile(Median_observation_depth_m, 0.75),
    IQR = IQR(Median_observation_depth_m),
    Minimum = min(Median_observation_depth_m),
    Maximum = max(Median_observation_depth_m),
    .groups = "drop"
  )

print(depth_field_summary)

write.csv(
  depth_dive,
  file.path(output_dir, "Data_dive_level_observation_depth.csv"),
  row.names = FALSE
)

write.csv(
  depth_field_summary,
  file.path(output_dir, "Table_depth_summary_by_vent_field.csv"),
  row.names = FALSE
)

depth_rep <- depth_dive %>%
  filter(as.character(Vent_field) %in% replicated_fields) %>%
  mutate(
    Vent_field = factor(as.character(Vent_field), levels = replicated_fields)
  )

kw_depth <- kruskal.test(
  Median_observation_depth_m ~ Vent_field,
  data = depth_rep
)

H_depth <- unname(kw_depth$statistic)
df_depth <- unname(kw_depth$parameter)
p_depth <- kw_depth$p.value
n_depth <- nrow(depth_rep)
k_depth <- nlevels(depth_rep$Vent_field)

epsilon2_depth <- max(
  0,
  (H_depth - k_depth + 1) / (n_depth - k_depth)
)

depth_test <- data.frame(
  Test = "Kruskal-Wallis",
  Statistic_H = H_depth,
  df = df_depth,
  p_value = p_depth,
  epsilon_squared = epsilon2_depth
)

cat("\nObservation-depth Kruskal-Wallis test:\n")
print(depth_test)

write.csv(
  depth_test,
  file.path(output_dir, "Result_depth_Kruskal_Wallis.csv"),
  row.names = FALSE
)

if (p_depth < 0.05) {

  pw_depth <- pairwise.wilcox.test(
    depth_rep$Median_observation_depth_m,
    depth_rep$Vent_field,
    p.adjust.method = "holm",
    exact = FALSE
  )

  pw_depth_df <- as.data.frame(as.table(pw_depth$p.value))
  names(pw_depth_df) <- c("Group1", "Group2", "Holm_adjusted_p")
  pw_depth_df <- pw_depth_df %>% filter(!is.na(Holm_adjusted_p))

  print(pw_depth_df)

  write.csv(
    pw_depth_df,
    file.path(output_dir, "Result_depth_pairwise_Wilcoxon_Holm.csv"),
    row.names = FALSE
  )
}

p_depth <- ggplot(
  depth_dive,
  aes(x = Vent_field, y = Median_observation_depth_m)
) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.12, height = 0, size = 2) +
  scale_y_reverse() +
  labs(
    x = "Vent field",
    y = "Median pelagic observation depth per dive (m)"
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 25, hjust = 1)
  )

ggsave(
  file.path(output_dir, "Figure_dive_median_depth_by_vent_field.png"),
  p_depth,
  width = 7.2,
  height = 5.0,
  dpi = 300
)


# ============================================================
# 13. OBSERVATION-ASSOCIATED ROV ALTITUDE: DESCRIPTIVE CONTEXT
# ============================================================
# Altitude_m is vehicle altitude above the seabed, NOT exact animal height.
# M210 has no validated ROV-altitude data.

altitude_dive <- dat %>%
  filter(!is.na(Altitude_m)) %>%
  group_by(Dive_ID, Expedition, Dive, Vent_field) %>%
  summarise(
    Median_ROV_altitude_m = median(Altitude_m, na.rm = TRUE),
    Q1_ROV_altitude_m = quantile(Altitude_m, 0.25, na.rm = TRUE),
    Q3_ROV_altitude_m = quantile(Altitude_m, 0.75, na.rm = TRUE),
    Minimum_ROV_altitude_m = min(Altitude_m, na.rm = TRUE),
    Maximum_ROV_altitude_m = max(Altitude_m, na.rm = TRUE),
    Pelagic_observations_with_altitude = n(),
    .groups = "drop"
  )

altitude_field_summary <- altitude_dive %>%
  group_by(Vent_field) %>%
  summarise(
    Dives_with_altitude = n(),
    Median_of_dive_medians_m = median(Median_ROV_altitude_m),
    Q1 = quantile(Median_ROV_altitude_m, 0.25),
    Q3 = quantile(Median_ROV_altitude_m, 0.75),
    IQR = IQR(Median_ROV_altitude_m),
    Minimum = min(Median_ROV_altitude_m),
    Maximum = max(Median_ROV_altitude_m),
    .groups = "drop"
  )

print(altitude_field_summary)

write.csv(
  altitude_dive,
  file.path(output_dir, "Data_dive_level_ROV_altitude.csv"),
  row.names = FALSE
)

write.csv(
  altitude_field_summary,
  file.path(output_dir, "Table_ROV_altitude_summary_by_vent_field.csv"),
  row.names = FALSE
)

p_altitude <- ggplot(
  altitude_dive,
  aes(x = Vent_field, y = Median_ROV_altitude_m)
) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.12, height = 0, size = 2) +
  labs(
    x = "Vent field",
    y = "Median observation-associated ROV altitude per dive (m)"
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 25, hjust = 1)
  )

ggsave(
  file.path(output_dir, "Figure_dive_median_ROV_altitude_by_vent_field.png"),
  p_altitude,
  width = 7.2,
  height = 5.0,
  dpi = 300
)


# ============================================================
# 14. EXPLORATORY BROAD ROV-ALTITUDE ZONES: 0–5 m vs >5 m
# ============================================================
# The 5 m division is operational, not a known biological boundary.
# Only pelagic observations with valid ROV altitude are used.
# Dives are retained only when both zones contain >=5 identified
# pelagic observations.

zone_dat <- dat %>%
  filter(
    !is.na(Altitude_m),
    Taxon != "unknown"
  ) %>%
  mutate(
    Altitude_zone = if_else(
      Altitude_m <= 5,
      "0-5 m",
      ">5 m"
    )
  )

zone_support <- zone_dat %>%
  count(Dive_ID, Altitude_zone, name = "N_identified") %>%
  complete(
    Dive_ID,
    Altitude_zone = c("0-5 m", ">5 m"),
    fill = list(N_identified = 0)
  )

eligible_zone_dives <- zone_support %>%
  group_by(Dive_ID) %>%
  summarise(
    Minimum_zone_N = min(N_identified),
    .groups = "drop"
  ) %>%
  filter(Minimum_zone_N >= 5) %>%
  pull(Dive_ID)

write.csv(
  zone_support,
  file.path(output_dir, "QC_altitude_zone_support_by_dive.csv"),
  row.names = FALSE
)

cat(
  "\nDives eligible for paired 0-5 m vs >5 m analysis:",
  length(eligible_zone_dives),
  "\n"
)

if (length(eligible_zone_dives) >= 3) {

  zone_counts <- zone_dat %>%
    filter(Dive_ID %in% eligible_zone_dives) %>%
    count(Dive_ID, Altitude_zone, Taxon, name = "N") %>%
    mutate(
      Sample_ID = paste(Dive_ID, Altitude_zone, sep = "__")
    )

  zone_wide <- zone_counts %>%
    select(Sample_ID, Dive_ID, Altitude_zone, Taxon, N) %>%
    pivot_wider(
      names_from = Taxon,
      values_from = N,
      values_fill = 0
    ) %>%
    arrange(Dive_ID, Altitude_zone)

  zone_meta <- zone_wide %>%
    select(Sample_ID, Dive_ID, Altitude_zone) %>%
    as.data.frame()

  zone_meta$Altitude_zone <- factor(
    zone_meta$Altitude_zone,
    levels = c("0-5 m", ">5 m")
  )

  zone_mat <- zone_wide %>%
    select(-Sample_ID, -Dive_ID, -Altitude_zone) %>%
    as.data.frame()

  rownames(zone_mat) <- zone_wide$Sample_ID
  rownames(zone_meta) <- zone_wide$Sample_ID

  zone_rel <- vegan::decostand(zone_mat, method = "total")
  zone_pa <- (zone_mat > 0) * 1

  zone_bray <- vegan::vegdist(zone_rel, method = "bray")
  zone_jaccard <- vegan::vegdist(
    zone_pa,
    method = "jaccard",
    binary = TRUE
  )

  perm_design <- permute::how(
    nperm = N_PERM,
    blocks = factor(zone_meta$Dive_ID)
  )

  set.seed(SEED)
  zone_bray_permanova <- vegan::adonis2(
    zone_bray ~ Altitude_zone,
    data = zone_meta,
    permutations = perm_design
  )

  set.seed(SEED)
  zone_jaccard_permanova <- vegan::adonis2(
    zone_jaccard ~ Altitude_zone,
    data = zone_meta,
    permutations = perm_design
  )

  zone_bray_df <- data.frame(
    Term = rownames(as.data.frame(zone_bray_permanova)),
    as.data.frame(zone_bray_permanova),
    row.names = NULL
  )

  zone_jaccard_df <- data.frame(
    Term = rownames(as.data.frame(zone_jaccard_permanova)),
    as.data.frame(zone_jaccard_permanova),
    row.names = NULL
  )

  cat("\nPaired Bray-Curtis altitude-zone PERMANOVA:\n")
  print(zone_bray_df)

  cat("\nPaired Jaccard altitude-zone PERMANOVA:\n")
  print(zone_jaccard_df)

  write.csv(
    zone_bray_df,
    file.path(output_dir, "Result_altitude_zone_Bray_PERMANOVA.csv"),
    row.names = FALSE
  )

  write.csv(
    zone_jaccard_df,
    file.path(output_dir, "Result_altitude_zone_Jaccard_PERMANOVA.csv"),
    row.names = FALSE
  )

} else {

  warning(
    "Fewer than three dives satisfy the >=5 observations in both altitude zones criterion. ",
    "The paired altitude-zone community analysis was skipped."
  )
}


# ============================================================
# 15. TAXON-SPECIFIC PELAGIC ROV-ALTITUDE PATTERNS
# ============================================================
# Main supported pelagic groups are evaluated after excluding M210
# (which lacks validated ROV altitude).
#
# This model evaluates observation-associated ROV altitude, not exact
# animal height above the seabed.

major_altitude_taxa <- c(
  "Actinopterygii",
  "Caridea",
  "Chondrichthyes"
)

taxon_alt_support <- dat %>%
  filter(
    !is.na(Altitude_m),
    Taxon %in% major_altitude_taxa
  ) %>%
  group_by(Taxon, Vent_field) %>%
  summarise(
    Observations = n(),
    Dives = n_distinct(Dive_ID),
    .groups = "drop"
  )

print(taxon_alt_support)

write.csv(
  taxon_alt_support,
  file.path(output_dir, "QC_taxon_altitude_support.csv"),
  row.names = FALSE
)

taxon_dive_alt <- dat %>%
  filter(
    !is.na(Altitude_m),
    Taxon %in% major_altitude_taxa,
    as.character(Vent_field) %in% replicated_fields
  ) %>%
  mutate(
    Vent_field = factor(as.character(Vent_field), levels = replicated_fields),
    Taxon = factor(Taxon, levels = major_altitude_taxa)
  ) %>%
  group_by(Dive_ID, Vent_field, Taxon) %>%
  summarise(
    Median_altitude_m = median(Altitude_m, na.rm = TRUE),
    N_observations = n(),
    .groups = "drop"
  ) %>%
  mutate(
    log_altitude = log(Median_altitude_m)
  )

taxon_dive_summary <- taxon_dive_alt %>%
  group_by(Taxon) %>%
  summarise(
    Dive_taxon_samples = n(),
    Dives = n_distinct(Dive_ID),
    Median_m = median(Median_altitude_m),
    Q1_m = quantile(Median_altitude_m, 0.25),
    Q3_m = quantile(Median_altitude_m, 0.75),
    IQR_m = IQR(Median_altitude_m),
    Minimum_m = min(Median_altitude_m),
    Maximum_m = max(Median_altitude_m),
    .groups = "drop"
  )

print(taxon_dive_summary)

write.csv(
  taxon_dive_alt,
  file.path(output_dir, "Data_taxon_dive_ROV_altitude.csv"),
  row.names = FALSE
)

write.csv(
  taxon_dive_summary,
  file.path(output_dir, "Table_taxon_dive_ROV_altitude_summary.csv"),
  row.names = FALSE
)

# Maximum-likelihood model comparison:
# Does Taxon improve the model after accounting for vent-field context
# and repeated taxon observations within dives?

model_alt_reduced_ml <- lmer(
  log_altitude ~ Vent_field + (1 | Dive_ID),
  data = taxon_dive_alt,
  REML = FALSE
)

model_alt_taxon_ml <- lmer(
  log_altitude ~ Taxon + Vent_field + (1 | Dive_ID),
  data = taxon_dive_alt,
  REML = FALSE
)

taxon_lrt <- anova(
  model_alt_reduced_ml,
  model_alt_taxon_ml
)

cat("\nTaxon likelihood-ratio test:\n")
print(taxon_lrt)

capture.output(
  taxon_lrt,
  file = file.path(output_dir, "Result_taxon_altitude_LRT.txt")
)

# Final model refitted with REML for estimation.
model_alt_final <- lmer(
  log_altitude ~ Taxon + Vent_field + (1 | Dive_ID),
  data = taxon_dive_alt,
  REML = TRUE
)

cat("\nFinal taxon-altitude mixed model:\n")
print(summary(model_alt_final))

capture.output(
  summary(model_alt_final),
  file = file.path(output_dir, "Result_taxon_altitude_final_model.txt")
)

singular_result <- lme4::isSingular(
  model_alt_final,
  tol = 1e-4
)

write.csv(
  data.frame(Singular_fit = singular_result),
  file.path(output_dir, "Result_taxon_altitude_singularity.csv"),
  row.names = FALSE
)

# Estimated marginal means for Taxon on the log scale.
emm_taxon <- emmeans::emmeans(
  model_alt_final,
  ~ Taxon
)

emm_taxon_df <- as.data.frame(emm_taxon) %>%
  mutate(
    Adjusted_geometric_mean_m = exp(emmean),
    Lower_95_CI_m = exp(lower.CL),
    Upper_95_CI_m = exp(upper.CL)
  )

print(emm_taxon_df)

write.csv(
  emm_taxon_df,
  file.path(output_dir, "Result_taxon_altitude_emmeans.csv"),
  row.names = FALSE
)

taxon_pairs <- emmeans::contrast(
  emm_taxon,
  method = "pairwise",
  adjust = "tukey"
)

taxon_pairs_df <- as.data.frame(taxon_pairs)

print(taxon_pairs_df)

write.csv(
  taxon_pairs_df,
  file.path(output_dir, "Result_taxon_altitude_Tukey.csv"),
  row.names = FALSE
)

# Model diagnostics.
png(
  file.path(output_dir, "Diagnostic_taxon_altitude_residuals_fitted.png"),
  width = 1800,
  height = 1400,
  res = 220
)

plot(
  fitted(model_alt_final),
  residuals(model_alt_final),
  xlab = "Fitted values",
  ylab = "Residuals",
  main = "Residuals versus fitted values"
)
abline(h = 0, lty = 2)
dev.off()

png(
  file.path(output_dir, "Diagnostic_taxon_altitude_QQ.png"),
  width = 1800,
  height = 1400,
  res = 220
)

qqnorm(
  residuals(model_alt_final),
  main = "Normal Q-Q plot of residuals"
)
qqline(residuals(model_alt_final))
dev.off()

p_taxon_alt <- ggplot(
  emm_taxon_df,
  aes(x = Taxon, y = Adjusted_geometric_mean_m)
) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(
      ymin = Lower_95_CI_m,
      ymax = Upper_95_CI_m
    ),
    width = 0.15
  ) +
  labs(
    x = "Taxonomic group",
    y = "Model-adjusted observation-associated ROV altitude (m)"
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 20, hjust = 1)
  )

ggsave(
  file.path(output_dir, "Figure_adjusted_taxon_ROV_altitude.png"),
  p_taxon_alt,
  width = 7.0,
  height = 5.0,
  dpi = 300
)


# ============================================================
# 16. KEY RESULTS TEXT FILE
# ============================================================
# Use printed result tables rather than sprintf() extraction here.
# This is deliberately robust to classed objects returned by vegan
# and avoids coercion errors across package versions.

key_results <- c(
  "FINAL THESIS ANALYSIS — KEY OUTPUTS",
  "====================================",
  "",
  paste("Pelagic observations:", nrow(dat)),
  paste("Unique dives:", n_distinct(dat$Dive_ID)),
  "",
  "FORMAL REPLICATED VENT FIELDS:",
  capture.output(print(replication_check, row.names = FALSE)),
  "",
  "RICHNESS:",
  capture.output(print(richness_test, row.names = FALSE)),
  "",
  "BRAY-CURTIS RELATIVE COMPOSITION — PERMANOVA:",
  capture.output(print(bray_permanova_df, row.names = FALSE)),
  "",
  "BRAY-CURTIS RELATIVE COMPOSITION — PERMDISP:",
  capture.output(print(bray_permdisp_df, row.names = FALSE)),
  "",
  "JACCARD PRESENCE-ABSENCE — PERMANOVA:",
  capture.output(print(jaccard_permanova_df, row.names = FALSE)),
  "",
  "JACCARD PRESENCE-ABSENCE — PERMDISP:",
  capture.output(print(jaccard_permdisp_df, row.names = FALSE)),
  "",
  if (exists("jaccard_pairwise")) "JACCARD PAIRWISE PERMANOVA — HOLM CORRECTION:" else NULL,
  if (exists("jaccard_pairwise")) capture.output(print(jaccard_pairwise, row.names = FALSE)) else NULL,
  if (exists("jaccard_pairwise")) "" else NULL,
  "NMDS:",
  paste("Stress:", format(nmds$stress, digits = 8)),
  "",
  "OBSERVATION DEPTH:",
  capture.output(print(depth_test, row.names = FALSE)),
  "",
  paste("Random seed:", SEED),
  paste("Requested permutations:", N_PERM)
)

writeLines(
  as.character(key_results),
  con = file.path(output_dir, "FINAL_KEY_RESULTS.txt")
)


# ============================================================
# 17. SOFTWARE / SESSION INFORMATION
# ============================================================

capture.output(
  sessionInfo(),
  file = file.path(output_dir, "sessionInfo.txt")
)

capture.output(
  citation(),
  file = file.path(output_dir, "citation_R.txt")
)

capture.output(
  citation("vegan"),
  file = file.path(output_dir, "citation_vegan.txt")
)

capture.output(
  citation("lme4"),
  file = file.path(output_dir, "citation_lme4.txt")
)

capture.output(
  citation("emmeans"),
  file = file.path(output_dir, "citation_emmeans.txt")
)


# ============================================================
# 18. END
# ============================================================

cat("\n====================================================\n")
cat("FINAL ANALYSIS SCRIPT COMPLETED.\n")
cat("Check the folder:", normalizePath(output_dir), "\n")
cat("Start by opening FINAL_KEY_RESULTS.txt and QC_summary.csv.\n")
cat("====================================================\n")
