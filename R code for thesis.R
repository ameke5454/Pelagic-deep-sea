# ============================================================
# MASTER'S THESIS - COMPLETE R ANALYSIS WORKFLOW
# Deep-sea fauna observed in ROV footage from Mid-Atlantic Ridge expeditions
#
# Final workflow consolidated from the analyses used in the thesis.
#
# IMPORTANT:
# 1. This script is written for the current master workbook:
#    final_master_individual_dataset.xlsm
#    sheet: Master_Data
# 2. It does NOT hard-code statistical conclusions.
#    If the underlying dataset changes, the results can change.
# 3. "Faunal observations" are NOT guaranteed unique biological individuals.
# 4. ROV altitude is vehicle altitude above bottom, NOT animal height above bottom.
# 5. Raw observation counts are NOT abundance/density because video effort is not
#    standardized by altitude, dive, field of view, speed, etc.
# 6. M210 has depth but no validated ROV altitude in the final master dataset.
# ============================================================


# ============================================================
# 0. PACKAGES
# ============================================================

needed_packages <- c(
  "readxl",
  "readr",
  "dplyr",
  "tidyr",
  "stringr",
  "tibble",
  "ggplot2",
  "vegan",
  "permute",
  "rstatix",
  "lme4",
  "lmerTest",
  "emmeans",
  "pbkrtest"
)

packages_to_install <- needed_packages[
  !vapply(needed_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(packages_to_install) > 0) {
  install.packages(packages_to_install)
}

invisible(
  lapply(
    needed_packages,
    library,
    character.only = TRUE
  )
)

# Reproducibility for permutation tests and NMDS starts.
set.seed(123)

# Use Kenward-Roger degrees of freedom for emmeans from lmer models.
emmeans::emm_options(lmer.df = "kenward-roger")


# ============================================================
# 1. IMPORT THE MASTER DATASET
# ============================================================

# EASIEST OPTION:
# Run the line below and choose final_master_individual_dataset.xlsm
master_path <- file.choose()

# ALTERNATIVE:
# Replace the path below with your own path and comment out file.choose().
# master_path <- "C:/Users/YourName/Desktop/final_master_individual_dataset.xlsm"

raw_data <- readxl::read_excel(
  master_path,
  sheet = "Master_Data"
)

# Create a folder beside the workbook for all outputs.
output_dir <- file.path(
  dirname(master_path),
  "thesis_R_outputs"
)

dir.create(
  output_dir,
  showWarnings = FALSE,
  recursive = TRUE
)


# ============================================================
# 2. CLEANING HELPERS
# ============================================================

# Altitude values in the workbook may use decimal commas (e.g. "4,28").
# This helper safely converts both comma and point decimals to numeric.
to_numeric_safe <- function(x) {
  x <- as.character(x)
  x <- stringr::str_replace_all(x, ",", ".")
  suppressWarnings(as.numeric(x))
}


# ============================================================
# 3. CLEAN THE MASTER DATASET
# ============================================================

data_clean <- raw_data %>%
  mutate(
    Image_ID = as.character(Image_ID),
    Expedition = stringr::str_squish(as.character(Expedition)),
    Dive = stringr::str_squish(as.character(Dive)),
    Source_Image = as.character(Source_Image),
    Time = as.character(Time),
    
    Depth_m = to_numeric_safe(Depth_m),
    Altitude_m = to_numeric_safe(Altitude_m),
    
    Habitat = stringr::str_squish(as.character(Habitat)),
    Taxon = stringr::str_squish(as.character(Taxon)),
    Confidence = stringr::str_squish(as.character(Confidence)),
    Water_column_band = stringr::str_squish(as.character(Water_column_band))
  ) %>%
  mutate(
    # Standardize known formatting inconsistencies.
    Taxon = case_when(
      stringr::str_to_lower(Taxon) == "cnidaria" ~ "Cnidaria",
      stringr::str_to_upper(Taxon) == "ASTEROIDEA" ~ "Asteroidea",
      TRUE ~ Taxon
    ),
    
    # Unique dive identifier because dive labels can overlap among expeditions.
    Dive_ID = paste(Expedition, Dive, sep = " | ")
  )

# IMPORTANT:
# In older telemetry files, 99.9/99.90 was sometimes an invalid altitude placeholder.
# The current master dataset was cleaned before analysis.
# Do NOT automatically delete legitimate values.
# This check only warns you if an exact 99.9 is present.
if (any(abs(data_clean$Altitude_m - 99.9) < 1e-8, na.rm = TRUE)) {
  warning(
    "Exact altitude value 99.9 is present. Verify whether it is a real value or an old placeholder before analysis."
  )
}


# ============================================================
# 4. BASIC QUALITY CONTROL
# ============================================================

cat("\n================ DATASET QC ================\n")
cat("Rows:", nrow(data_clean), "\n")
cat("Unique Image_ID:", dplyr::n_distinct(data_clean$Image_ID), "\n")
cat("Duplicate Image_ID:", sum(duplicated(data_clean$Image_ID)), "\n")
cat("Depth available:", sum(!is.na(data_clean$Depth_m)), "\n")
cat("Altitude available:", sum(!is.na(data_clean$Altitude_m)), "\n\n")

cat("Observations by expedition:\n")
print(table(data_clean$Expedition, useNA = "ifany"))

cat("\nDives by expedition:\n")
print(
  data_clean %>%
    distinct(Expedition, Dive_ID) %>%
    count(Expedition, name = "N_dives")
)

cat("\nConfidence:\n")
print(table(data_clean$Confidence, useNA = "ifany"))

cat("\nTaxonomic categories:\n")
print(sort(table(data_clean$Taxon), decreasing = TRUE))


# Save cleaned working data.
readr::write_csv(
  data_clean,
  file.path(output_dir, "cleaned_master_data.csv")
)


# ============================================================
# 5. VIDEO-SCREENING EFFORT TABLES
#    These values come from the confirmed archive summaries.
# ============================================================

video_effort <- tibble::tribble(
  ~Expedition,       ~Video_files, ~Data_GB, ~Video_hours, ~Dives_in_faunal_dataset,
  "MoMARSAT 2018",   703,          2404.10,  417.42,       13,
  "TRANSECT 2018",   717,          2993.22,  349.64,        9,
  "M210 2025",       391,          1015.32,  182.74,        6
) %>%
  mutate(
    Effort_percent = 100 * Video_hours / sum(Video_hours)
  )

video_effort_total <- video_effort %>%
  summarise(
    Expedition = "Total",
    Video_files = sum(Video_files),
    Data_GB = sum(Data_GB),
    Video_hours = sum(Video_hours),
    Dives_in_faunal_dataset = sum(Dives_in_faunal_dataset),
    Effort_percent = sum(Effort_percent)
  )

video_effort_table <- bind_rows(
  video_effort,
  video_effort_total
)

print(video_effort_table)

readr::write_csv(
  video_effort_table,
  file.path(output_dir, "table_video_effort.csv")
)


video_duration_bins <- tibble::tribble(
  ~Duration_class, ~MoMARSAT, ~TRANSECT, ~M210,
  "<5 min",        50,        43,        17,
  "5-15 min",       5,        15,        10,
  "15-25 min",     10,        12,         6,
  "25-35 min",    449,       605,       358,
  "35-45 min",      1,         3,         0,
  "45-65 min",    188,        39,         0
) %>%
  mutate(
    Total = MoMARSAT + TRANSECT + M210,
    Percent_of_all_files = 100 * Total / sum(Total)
  )

video_duration_total <- video_duration_bins %>%
  summarise(
    Duration_class = "Total",
    MoMARSAT = sum(MoMARSAT),
    TRANSECT = sum(TRANSECT),
    M210 = sum(M210),
    Total = sum(Total),
    Percent_of_all_files = sum(Percent_of_all_files)
  )

video_duration_table <- bind_rows(
  video_duration_bins,
  video_duration_total
)

print(video_duration_table)

readr::write_csv(
  video_duration_table,
  file.path(output_dir, "table_video_duration_bins.csv")
)


# ============================================================
# 6. ANALYTICAL DATASETS
# ============================================================

# Complete dataset including "unknown".
data_all <- data_clean

# Identified observations only.
# "unknown" is retained in the full catalogue but excluded from
# richness and community-composition analyses.
data_identified <- data_clean %>%
  filter(
    !is.na(Taxon),
    Taxon != "",
    stringr::str_to_lower(Taxon) != "unknown"
  )


# ============================================================
# 7. DATASET SUMMARY FOR RESULTS
# ============================================================

dataset_summary <- data_clean %>%
  group_by(Expedition) %>%
  summarise(
    Observations = n(),
    Dives = n_distinct(Dive_ID),
    Depth_available = sum(!is.na(Depth_m)),
    Altitude_available = sum(!is.na(Altitude_m)),
    .groups = "drop"
  )

dataset_summary_total <- dataset_summary %>%
  summarise(
    Expedition = "Total",
    Observations = sum(Observations),
    Dives = sum(Dives),
    Depth_available = sum(Depth_available),
    Altitude_available = sum(Altitude_available)
  )

dataset_summary_table <- bind_rows(
  dataset_summary,
  dataset_summary_total
)

print(dataset_summary_table)

readr::write_csv(
  dataset_summary_table,
  file.path(output_dir, "table_dataset_summary.csv")
)


confidence_summary <- data_clean %>%
  count(Confidence, name = "Observations") %>%
  arrange(desc(Observations))

readr::write_csv(
  confidence_summary,
  file.path(output_dir, "confidence_summary.csv")
)


taxon_observation_counts <- data_clean %>%
  count(Taxon, name = "Observations") %>%
  arrange(desc(Observations))

print(taxon_observation_counts)

readr::write_csv(
  taxon_observation_counts,
  file.path(output_dir, "taxon_observation_counts.csv")
)


# ============================================================
# 8. COMMUNITY MATRIX: ONE ROW PER DIVE
# ============================================================

community_long <- data_identified %>%
  count(
    Expedition,
    Dive_ID,
    Taxon,
    name = "N"
  )

community_wide <- community_long %>%
  tidyr::pivot_wider(
    names_from = Taxon,
    values_from = N,
    values_fill = 0
  ) %>%
  arrange(
    Expedition,
    Dive_ID
  )

community_metadata <- community_wide %>%
  select(
    Expedition,
    Dive_ID
  ) %>%
  mutate(
    Expedition = factor(
      Expedition,
      levels = c(
        "M210 2025",
        "MoMARSAT 2018",
        "TRANSECT 2018"
      )
    )
  )

community_counts <- community_wide %>%
  select(
    -Expedition,
    -Dive_ID
  ) %>%
  as.data.frame()

community_counts <- as.matrix(community_counts)

rownames(community_counts) <- community_metadata$Dive_ID

# Convert counts to within-dive relative composition.
community_rel <- vegan::decostand(
  community_counts,
  method = "total"
)

# Presence/absence version.
community_pa <- ifelse(
  community_counts > 0,
  1,
  0
)


# ============================================================
# 9. BRAY-CURTIS: OVERALL EXPEDITION COMPOSITION
# ============================================================

bray_dist <- vegan::vegdist(
  community_rel,
  method = "bray"
)

cat("\n================ BRAY-CURTIS DISTANCE SUMMARY ================\n")
print(summary(bray_dist))


set.seed(123)

bray_permanova <- vegan::adonis2(
  community_rel ~ Expedition,
  data = community_metadata,
  method = "bray",
  permutations = 9999
)

cat("\n================ BRAY PERMANOVA ================\n")
print(bray_permanova)

capture.output(
  bray_permanova,
  file = file.path(output_dir, "bray_permanova.txt")
)


# ============================================================
# 10. BRAY-CURTIS PERMDISP
# ============================================================

bray_disp <- vegan::betadisper(
  bray_dist,
  group = community_metadata$Expedition,
  type = "median"
)

set.seed(123)

bray_permdisp <- vegan::permutest(
  bray_disp,
  permutations = 9999
)

cat("\n================ BRAY PERMDISP ================\n")
print(bray_permdisp)

capture.output(
  bray_permdisp,
  file = file.path(output_dir, "bray_permdisp.txt")
)


# ============================================================
# 11. PAIRWISE PERMANOVA FUNCTION
# ============================================================

pairwise_permanova <- function(
    community_matrix,
    group,
    method = "bray",
    binary = FALSE,
    permutations = 9999,
    seed = 123) {
  
  group <- factor(group)
  pairs <- combn(
    levels(group),
    2,
    simplify = FALSE
  )
  
  results <- vector(
    "list",
    length(pairs)
  )
  
  for (i in seq_along(pairs)) {
    
    pair <- pairs[[i]]
    
    keep <- group %in% pair
    
    sub_matrix <- community_matrix[
      keep,
      ,
      drop = FALSE
    ]
    
    sub_group <- droplevels(
      group[keep]
    )
    
    sub_metadata <- data.frame(
      Group = sub_group
    )
    
    set.seed(seed + i)
    
    fit <- vegan::adonis2(
      sub_matrix ~ Group,
      data = sub_metadata,
      method = method,
      binary = binary,
      permutations = permutations
    )
    
    results[[i]] <- tibble::tibble(
      Group1 = pair[1],
      Group2 = pair[2],
      F = fit$F[1],
      R2 = fit$R2[1],
      p_raw = fit$`Pr(>F)`[1]
    )
  }
  
  bind_rows(results) %>%
    mutate(
      p_Holm = p.adjust(
        p_raw,
        method = "holm"
      )
    )
}


# ============================================================
# 12. PAIRWISE BRAY-CURTIS PERMANOVA
# ============================================================

pairwise_bray <- pairwise_permanova(
  community_matrix = community_rel,
  group = community_metadata$Expedition,
  method = "bray",
  binary = FALSE,
  permutations = 9999,
  seed = 123
)

cat("\n================ PAIRWISE BRAY PERMANOVA ================\n")
print(pairwise_bray)

readr::write_csv(
  pairwise_bray,
  file.path(output_dir, "pairwise_bray_permanova.csv")
)


# ============================================================
# 13. NMDS
# ============================================================

set.seed(123)

nmds <- vegan::metaMDS(
  community_rel,
  distance = "bray",
  k = 2,
  trymax = 200,
  autotransform = FALSE,
  trace = FALSE
)

cat("\n================ NMDS ================\n")
cat("Stress =", nmds$stress, "\n")

nmds_scores <- as.data.frame(
  vegan::scores(
    nmds,
    display = "sites"
  )
)

nmds_scores$Expedition <- community_metadata$Expedition
nmds_scores$Dive_ID <- community_metadata$Dive_ID

readr::write_csv(
  nmds_scores,
  file.path(output_dir, "nmds_scores.csv")
)

p_nmds <- ggplot(
  nmds_scores,
  aes(
    x = NMDS1,
    y = NMDS2,
    shape = Expedition
  )
) +
  geom_point(
    size = 3
  ) +
  theme_classic() +
  labs(
    x = "NMDS1",
    y = "NMDS2",
    shape = "Expedition",
    title = paste0(
      "NMDS of dive-level relative taxonomic composition\nStress = ",
      round(nmds$stress, 3)
    )
  )

print(p_nmds)

ggsave(
  filename = file.path(output_dir, "NMDS.png"),
  plot = p_nmds,
  width = 7,
  height = 5,
  dpi = 300
)


# ============================================================
# 14. JACCARD PRESENCE/ABSENCE: OVERALL EXPEDITION COMPOSITION
# ============================================================

jaccard_dist <- vegan::vegdist(
  community_pa,
  method = "jaccard",
  binary = TRUE
)

set.seed(123)

jaccard_permanova <- vegan::adonis2(
  community_pa ~ Expedition,
  data = community_metadata,
  method = "jaccard",
  binary = TRUE,
  permutations = 9999
)

cat("\n================ JACCARD PERMANOVA ================\n")
print(jaccard_permanova)

capture.output(
  jaccard_permanova,
  file = file.path(output_dir, "jaccard_permanova.txt")
)


# ============================================================
# 15. JACCARD PERMDISP
# ============================================================

jaccard_disp <- vegan::betadisper(
  jaccard_dist,
  group = community_metadata$Expedition,
  type = "median"
)

set.seed(123)

jaccard_permdisp <- vegan::permutest(
  jaccard_disp,
  permutations = 9999
)

cat("\n================ JACCARD PERMDISP ================\n")
print(jaccard_permdisp)

capture.output(
  jaccard_permdisp,
  file = file.path(output_dir, "jaccard_permdisp.txt")
)


# ============================================================
# 16. PAIRWISE JACCARD PERMANOVA
# ============================================================

pairwise_jaccard <- pairwise_permanova(
  community_matrix = community_pa,
  group = community_metadata$Expedition,
  method = "jaccard",
  binary = TRUE,
  permutations = 9999,
  seed = 456
)

cat("\n================ PAIRWISE JACCARD PERMANOVA ================\n")
print(pairwise_jaccard)

readr::write_csv(
  pairwise_jaccard,
  file.path(output_dir, "pairwise_jaccard_permanova.csv")
)


# ============================================================
# 17. OBSERVED TAXONOMIC-GROUP RICHNESS PER DIVE
# ============================================================

richness_by_dive <- data_identified %>%
  group_by(
    Expedition,
    Dive_ID
  ) %>%
  summarise(
    Observed_taxonomic_group_richness = n_distinct(Taxon),
    .groups = "drop"
  ) %>%
  mutate(
    Expedition = factor(
      Expedition,
      levels = c(
        "M210 2025",
        "MoMARSAT 2018",
        "TRANSECT 2018"
      )
    )
  )

richness_kw <- kruskal.test(
  Observed_taxonomic_group_richness ~ Expedition,
  data = richness_by_dive
)

# Epsilon-squared for Kruskal-Wallis:
# epsilon^2 = (H - k + 1) / (n - k)
richness_n <- nrow(richness_by_dive)
richness_k <- nlevels(richness_by_dive$Expedition)

richness_epsilon2 <- (
  as.numeric(richness_kw$statistic) -
    richness_k +
    1
) / (
  richness_n -
    richness_k
)

cat("\n================ RICHNESS KRUSKAL-WALLIS ================\n")
print(richness_kw)
cat("Epsilon-squared =", richness_epsilon2, "\n")

readr::write_csv(
  richness_by_dive,
  file.path(output_dir, "richness_by_dive.csv")
)


p_richness <- ggplot(
  richness_by_dive,
  aes(
    x = Expedition,
    y = Observed_taxonomic_group_richness
  )
) +
  geom_boxplot(
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    size = 2
  ) +
  theme_classic() +
  labs(
    x = NULL,
    y = "Observed taxonomic-group richness per dive"
  )

print(p_richness)

ggsave(
  filename = file.path(output_dir, "richness_by_expedition.png"),
  plot = p_richness,
  width = 7,
  height = 5,
  dpi = 300
)


# ============================================================
# 18. DIVE-LEVEL MEDIAN OBSERVATION DEPTH
# ============================================================

depth_by_dive <- data_clean %>%
  filter(
    !is.na(Depth_m)
  ) %>%
  group_by(
    Expedition,
    Dive_ID
  ) %>%
  summarise(
    Median_depth_m = median(
      Depth_m,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    Expedition = factor(
      Expedition,
      levels = c(
        "M210 2025",
        "MoMARSAT 2018",
        "TRANSECT 2018"
      )
    )
  )

depth_summary <- depth_by_dive %>%
  group_by(Expedition) %>%
  summarise(
    N_dives = n(),
    Median = median(Median_depth_m),
    IQR = IQR(Median_depth_m),
    Q1 = quantile(Median_depth_m, 0.25),
    Q3 = quantile(Median_depth_m, 0.75),
    Minimum = min(Median_depth_m),
    Maximum = max(Median_depth_m),
    .groups = "drop"
  )

print(depth_summary)

readr::write_csv(
  depth_summary,
  file.path(output_dir, "depth_summary_by_expedition.csv")
)


depth_kw <- kruskal.test(
  Median_depth_m ~ Expedition,
  data = depth_by_dive
)

depth_n <- nrow(depth_by_dive)
depth_k <- nlevels(depth_by_dive$Expedition)

depth_epsilon2 <- (
  as.numeric(depth_kw$statistic) -
    depth_k +
    1
) / (
  depth_n -
    depth_k
)

cat("\n================ DEPTH KRUSKAL-WALLIS ================\n")
print(depth_kw)
cat("Epsilon-squared =", depth_epsilon2, "\n")


depth_pairwise <- pairwise.wilcox.test(
  x = depth_by_dive$Median_depth_m,
  g = depth_by_dive$Expedition,
  p.adjust.method = "holm",
  exact = FALSE
)

cat("\n================ DEPTH PAIRWISE WILCOXON ================\n")
print(depth_pairwise)

capture.output(
  depth_pairwise,
  file = file.path(output_dir, "depth_pairwise_wilcoxon.txt")
)


p_depth <- ggplot(
  depth_by_dive,
  aes(
    x = Expedition,
    y = Median_depth_m
  )
) +
  geom_boxplot(
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    size = 2
  ) +
  scale_y_reverse() +
  theme_classic() +
  labs(
    x = NULL,
    y = "Median observation depth per dive (m)"
  )

print(p_depth)

ggsave(
  filename = file.path(output_dir, "median_observation_depth_by_expedition.png"),
  plot = p_depth,
  width = 7,
  height = 5,
  dpi = 300
)


# ============================================================
# 19. M210 + MoMARSAT/TRANSECT ALTITUDE DATASET
# ============================================================

# Altitude analyses are restricted to MoMARSAT and TRANSECT.
# M210 depth is NOT altitude.
data_alt <- data_clean %>%
  filter(
    Expedition %in% c(
      "MoMARSAT 2018",
      "TRANSECT 2018"
    ),
    !is.na(Altitude_m)
  ) %>%
  mutate(
    Expedition = factor(
      Expedition,
      levels = c(
        "MoMARSAT 2018",
        "TRANSECT 2018"
      )
    )
  )

cat("\n================ ALTITUDE DATASET QC ================\n")
cat("Altitude observations =", nrow(data_alt), "\n")
print(table(data_alt$Expedition))


# ============================================================
# 20. DIVE-LEVEL MEDIAN OBSERVATION-ASSOCIATED ROV ALTITUDE
# ============================================================

altitude_by_dive <- data_alt %>%
  group_by(
    Expedition,
    Dive_ID
  ) %>%
  summarise(
    Median_altitude_m = median(
      Altitude_m,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

altitude_summary <- altitude_by_dive %>%
  group_by(Expedition) %>%
  summarise(
    N_dives = n(),
    Median = median(Median_altitude_m),
    IQR = IQR(Median_altitude_m),
    Q1 = quantile(Median_altitude_m, 0.25),
    Q3 = quantile(Median_altitude_m, 0.75),
    Minimum = min(Median_altitude_m),
    Maximum = max(Median_altitude_m),
    .groups = "drop"
  )

cat("\n================ DIVE ALTITUDE SUMMARY ================\n")
print(altitude_summary)

readr::write_csv(
  altitude_summary,
  file.path(output_dir, "dive_altitude_summary.csv")
)


altitude_wilcox <- wilcox.test(
  Median_altitude_m ~ Expedition,
  data = altitude_by_dive,
  exact = FALSE
)

cat("\n================ ALTITUDE WILCOXON ================\n")
print(altitude_wilcox)


altitude_effect <- rstatix::wilcox_effsize(
  altitude_by_dive,
  Median_altitude_m ~ Expedition,
  ci = FALSE
)

cat("\n================ ALTITUDE EFFECT SIZE ================\n")
print(altitude_effect)

readr::write_csv(
  altitude_effect,
  file.path(output_dir, "altitude_wilcoxon_effect_size.csv")
)


p_altitude_expedition <- ggplot(
  altitude_by_dive,
  aes(
    x = Expedition,
    y = Median_altitude_m
  )
) +
  geom_boxplot(
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    size = 2
  ) +
  theme_classic() +
  labs(
    x = NULL,
    y = "Median observation-associated ROV altitude per dive (m)"
  )

print(p_altitude_expedition)

ggsave(
  filename = file.path(output_dir, "median_ROV_altitude_by_expedition.png"),
  plot = p_altitude_expedition,
  width = 7,
  height = 5,
  dpi = 300
)


# ============================================================
# 21. DESCRIPTIVE THREE-BAND ALTITUDE COUNTS
# ============================================================

data_alt <- data_alt %>%
  mutate(
    Altitude_band_3 = case_when(
      Altitude_m <= 5 ~ "0-5 m",
      Altitude_m > 5 & Altitude_m <= 10 ~ ">5-10 m",
      Altitude_m > 10 ~ ">10 m",
      TRUE ~ NA_character_
    ),
    Altitude_band_3 = factor(
      Altitude_band_3,
      levels = c(
        "0-5 m",
        ">5-10 m",
        ">10 m"
      )
    )
  )

altitude_band_counts <- data_alt %>%
  count(
    Expedition,
    Altitude_band_3,
    name = "Observations"
  ) %>%
  tidyr::complete(
    Expedition,
    Altitude_band_3,
    fill = list(
      Observations = 0
    )
  )

cat("\n================ RAW ALTITUDE-BAND COUNTS ================\n")
print(altitude_band_counts)

readr::write_csv(
  altitude_band_counts,
  file.path(output_dir, "altitude_band_raw_observation_counts.csv")
)

# IMPORTANT:
# These are raw observation counts, NOT abundance and NOT effort-standardized rates.


# ============================================================
# 22. THREE-BAND SAMPLE-SUPPORT CHECK
# ============================================================

altitude_band_support <- data_alt %>%
  filter(
    !is.na(Taxon),
    stringr::str_to_lower(Taxon) != "unknown"
  ) %>%
  count(
    Expedition,
    Dive_ID,
    Altitude_band_3,
    name = "N_identified_observations"
  ) %>%
  filter(
    !is.na(Altitude_band_3)
  )

altitude_band_support_summary <- altitude_band_support %>%
  group_by(
    Altitude_band_3
  ) %>%
  summarise(
    N_samples = n(),
    N_lt5 = sum(N_identified_observations < 5),
    N_ge5 = sum(N_identified_observations >= 5),
    Median_N = median(N_identified_observations),
    Minimum_N = min(N_identified_observations),
    Maximum_N = max(N_identified_observations),
    .groups = "drop"
  )

cat("\n================ THREE-BAND SAMPLE SUPPORT ================\n")
print(altitude_band_support_summary)

readr::write_csv(
  altitude_band_support_summary,
  file.path(output_dir, "three_band_sample_support.csv")
)


# ============================================================
# 23. BROAD ALTITUDE ZONES: 0-5 m VS >5 m
# ============================================================

data_alt_identified <- data_alt %>%
  filter(
    !is.na(Taxon),
    Taxon != "",
    stringr::str_to_lower(Taxon) != "unknown"
  ) %>%
  mutate(
    Altitude_zone = if_else(
      Altitude_m <= 5,
      "0-5 m",
      ">5 m"
    ),
    Altitude_zone = factor(
      Altitude_zone,
      levels = c(
        "0-5 m",
        ">5 m"
      )
    )
  )


# Count identified observations per dive x altitude zone.
zone_support_wide <- data_alt_identified %>%
  count(
    Expedition,
    Dive,
    Dive_ID,
    Altitude_zone,
    name = "N_identified"
  ) %>%
  tidyr::pivot_wider(
    names_from = Altitude_zone,
    values_from = N_identified,
    values_fill = 0
  )

cat("\n================ TWO-ZONE SAMPLE SUPPORT ================\n")
print(zone_support_wide)

readr::write_csv(
  zone_support_wide,
  file.path(output_dir, "two_zone_sample_support.csv")
)


# Retain only dives with >=5 identified observations in BOTH zones.
eligible_dive_ids <- zone_support_wide %>%
  filter(
    `0-5 m` >= 5,
    `>5 m` >= 5
  ) %>%
  pull(Dive_ID)

cat(
  "\nNumber of paired eligible dives =",
  length(eligible_dive_ids),
  "\n"
)

print(
  zone_support_wide %>%
    filter(Dive_ID %in% eligible_dive_ids) %>%
    count(Expedition, name = "Eligible_dives")
)


# ============================================================
# 24. PAIRED ALTITUDE-ZONE COMMUNITY MATRIX
# ============================================================

zone_community_long <- data_alt_identified %>%
  filter(
    Dive_ID %in% eligible_dive_ids
  ) %>%
  count(
    Expedition,
    Dive,
    Dive_ID,
    Altitude_zone,
    Taxon,
    name = "N"
  )

zone_community_wide <- zone_community_long %>%
  tidyr::pivot_wider(
    names_from = Taxon,
    values_from = N,
    values_fill = 0
  ) %>%
  arrange(
    Dive_ID,
    Altitude_zone
  )

zone_metadata <- zone_community_wide %>%
  select(
    Expedition,
    Dive,
    Dive_ID,
    Altitude_zone
  ) %>%
  mutate(
    Altitude_zone = factor(
      Altitude_zone,
      levels = c(
        "0-5 m",
        ">5 m"
      )
    )
  )

zone_counts <- zone_community_wide %>%
  select(
    -Expedition,
    -Dive,
    -Dive_ID,
    -Altitude_zone
  ) %>%
  as.data.frame() %>%
  as.matrix()

rownames(zone_counts) <- paste(
  zone_metadata$Dive_ID,
  zone_metadata$Altitude_zone,
  sep = " | "
)

zone_rel <- vegan::decostand(
  zone_counts,
  method = "total"
)

zone_pa <- ifelse(
  zone_counts > 0,
  1,
  0
)


# ============================================================
# 25. RESTRICTED PERMUTATION DESIGN FOR PAIRED DIVES
# ============================================================

# With 13 paired dives and two zones per dive, only within-dive swaps are allowed.
# There are 2^13 possible arrangements including the observed arrangement.
# permute/vegan can enumerate the allowed set when appropriate.

zone_perm_control <- permute::how(
  within = permute::Within(
    type = "free"
  ),
  blocks = factor(
    zone_metadata$Dive_ID
  ),
  nperm = 9999,
  complete = TRUE
)

cat("\n================ PERMUTATION DESIGN ================\n")
print(zone_perm_control)


# ============================================================
# 26. PAIRED BRAY-CURTIS PERMANOVA: ALTITUDE ZONE
# ============================================================

set.seed(123)

zone_bray_permanova <- vegan::adonis2(
  zone_rel ~ Altitude_zone,
  data = zone_metadata,
  method = "bray",
  permutations = zone_perm_control
)

cat("\n================ PAIRED BRAY PERMANOVA ================\n")
print(zone_bray_permanova)

capture.output(
  zone_bray_permanova,
  file = file.path(output_dir, "paired_altitude_bray_permanova.txt")
)


# ============================================================
# 27. BRAY PERMDISP WITH LINGOES CORRECTION
# ============================================================

zone_bray_dist <- vegan::vegdist(
  zone_rel,
  method = "bray"
)

# Lingoes correction is used because negative squared distances/eigenvalues
# can occur for non-Euclidean dissimilarities in dispersion analysis.
zone_bray_disp <- vegan::betadisper(
  zone_bray_dist,
  group = zone_metadata$Altitude_zone,
  type = "median",
  add = "lingoes"
)

set.seed(123)

zone_bray_permdisp <- vegan::permutest(
  zone_bray_disp,
  permutations = 9999
)

cat("\n================ PAIRED-ZONE BRAY PERMDISP (LINGOES) ================\n")
print(zone_bray_permdisp)

capture.output(
  zone_bray_permdisp,
  file = file.path(output_dir, "paired_altitude_bray_permdisp_lingoes.txt")
)


# ============================================================
# 28. PAIRED JACCARD PERMANOVA: ALTITUDE ZONE
# ============================================================

set.seed(123)

zone_jaccard_permanova <- vegan::adonis2(
  zone_pa ~ Altitude_zone,
  data = zone_metadata,
  method = "jaccard",
  binary = TRUE,
  permutations = zone_perm_control
)

cat("\n================ PAIRED JACCARD PERMANOVA ================\n")
print(zone_jaccard_permanova)

capture.output(
  zone_jaccard_permanova,
  file = file.path(output_dir, "paired_altitude_jaccard_permanova.txt")
)


# ============================================================
# 29. JACCARD PERMDISP: ALTITUDE ZONE
# ============================================================

zone_jaccard_dist <- vegan::vegdist(
  zone_pa,
  method = "jaccard",
  binary = TRUE
)

zone_jaccard_disp <- vegan::betadisper(
  zone_jaccard_dist,
  group = zone_metadata$Altitude_zone,
  type = "median"
)

set.seed(123)

zone_jaccard_permdisp <- vegan::permutest(
  zone_jaccard_disp,
  permutations = 9999
)

cat("\n================ PAIRED-ZONE JACCARD PERMDISP ================\n")
print(zone_jaccard_permdisp)

capture.output(
  zone_jaccard_permdisp,
  file = file.path(output_dir, "paired_altitude_jaccard_permdisp.txt")
)


# ============================================================
# 30. MAJOR TAXA FOR TAXON-SPECIFIC ALTITUDE ANALYSIS
# ============================================================

major_taxa <- c(
  "Actinopterygii",
  "Caridea",
  "Brachyura",
  "Chondrichthyes"
)

major_taxon_altitude <- data_alt %>%
  filter(
    Taxon %in% major_taxa,
    !is.na(Altitude_m),
    Altitude_m > 0
  ) %>%
  mutate(
    Taxon = factor(
      Taxon,
      levels = major_taxa
    ),
    Expedition = factor(
      Expedition,
      levels = c(
        "MoMARSAT 2018",
        "TRANSECT 2018"
      )
    )
  )


# ============================================================
# 31. TAXON SUPPORT TABLE
# ============================================================

taxon_support <- major_taxon_altitude %>%
  group_by(Taxon) %>%
  summarise(
    Observations = n(),
    Dives = n_distinct(Dive_ID),
    Expeditions = n_distinct(Expedition),
    Median_altitude_m = median(Altitude_m),
    IQR_altitude_m = IQR(Altitude_m),
    Minimum_altitude_m = min(Altitude_m),
    Maximum_altitude_m = max(Altitude_m),
    .groups = "drop"
  )

cat("\n================ TAXON SUPPORT ================\n")
print(taxon_support)

readr::write_csv(
  taxon_support,
  file.path(output_dir, "major_taxon_altitude_support.csv")
)


taxon_support_by_expedition <- major_taxon_altitude %>%
  group_by(
    Expedition,
    Taxon
  ) %>%
  summarise(
    Observations = n(),
    Dives = n_distinct(Dive_ID),
    .groups = "drop"
  )

cat("\n================ TAXON SUPPORT BY EXPEDITION ================\n")
print(taxon_support_by_expedition)

readr::write_csv(
  taxon_support_by_expedition,
  file.path(output_dir, "major_taxon_support_by_expedition.csv")
)


# ============================================================
# 32. CHECK EXTREME OBSERVATION-ASSOCIATED ALTITUDES
# ============================================================

taxon_altitude_extremes <- major_taxon_altitude %>%
  group_by(Taxon) %>%
  summarise(
    Q90 = quantile(Altitude_m, 0.90),
    Q95 = quantile(Altitude_m, 0.95),
    Q99 = quantile(Altitude_m, 0.99),
    Maximum = max(Altitude_m),
    N_above_20m = sum(Altitude_m > 20),
    N_above_50m = sum(Altitude_m > 50),
    .groups = "drop"
  )

cat("\n================ ALTITUDE EXTREME-VALUE CHECK ================\n")
print(taxon_altitude_extremes)

readr::write_csv(
  taxon_altitude_extremes,
  file.path(output_dir, "major_taxon_altitude_extreme_check.csv")
)

# IMPORTANT:
# Extreme values were not automatically deleted.
# The mixed model uses one median altitude per Taxon x Dive combination,
# reducing leverage from individual extreme observations.


# ============================================================
# 33. ONE MEDIAN ALTITUDE PER TAXON x DIVE
# ============================================================

taxon_dive_alt <- major_taxon_altitude %>%
  group_by(
    Expedition,
    Dive_ID,
    Taxon
  ) %>%
  summarise(
    N_observations = n(),
    Median_altitude_m = median(
      Altitude_m,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) %>%
  mutate(
    log_altitude = log(
      Median_altitude_m
    ),
    Taxon = factor(
      Taxon,
      levels = major_taxa
    ),
    Expedition = factor(
      Expedition,
      levels = c(
        "MoMARSAT 2018",
        "TRANSECT 2018"
      )
    )
  )

cat("\nTaxon x Dive rows =", nrow(taxon_dive_alt), "\n")

readr::write_csv(
  taxon_dive_alt,
  file.path(output_dir, "taxon_dive_altitude_data.csv")
)


taxon_dive_summary <- taxon_dive_alt %>%
  group_by(Taxon) %>%
  summarise(
    N_dives = n(),
    Median_altitude_m = median(Median_altitude_m),
    IQR_altitude_m = IQR(Median_altitude_m),
    Q1 = quantile(Median_altitude_m, 0.25),
    Q3 = quantile(Median_altitude_m, 0.75),
    Minimum = min(Median_altitude_m),
    Maximum = max(Median_altitude_m),
    .groups = "drop"
  )

cat("\n================ DIVE-LEVEL TAXON ALTITUDE SUMMARY ================\n")
print(taxon_dive_summary)

readr::write_csv(
  taxon_dive_summary,
  file.path(output_dir, "table_dive_level_taxon_altitude_summary.csv")
)


# ============================================================
# 34. OPTIONAL RAW DIVE-LEVEL TAXON ALTITUDE PLOTS
# ============================================================

p_taxon_dive <- ggplot(
  taxon_dive_alt,
  aes(
    x = Taxon,
    y = Median_altitude_m
  )
) +
  geom_boxplot(
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    size = 2
  ) +
  theme_classic() +
  labs(
    x = NULL,
    y = "Median observation-associated ROV altitude per Taxon x Dive (m)"
  )

print(p_taxon_dive)

ggsave(
  filename = file.path(output_dir, "taxon_dive_altitude.png"),
  plot = p_taxon_dive,
  width = 7,
  height = 5,
  dpi = 300
)


p_taxon_dive_log <- ggplot(
  taxon_dive_alt,
  aes(
    x = Taxon,
    y = Median_altitude_m
  )
) +
  geom_boxplot(
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    size = 2
  ) +
  scale_y_log10() +
  theme_classic() +
  labs(
    x = NULL,
    y = "Median observation-associated ROV altitude per Taxon x Dive (m, log10 scale)"
  )

print(p_taxon_dive_log)

ggsave(
  filename = file.path(output_dir, "taxon_dive_altitude_log_scale.png"),
  plot = p_taxon_dive_log,
  width = 7,
  height = 5,
  dpi = 300
)


# ============================================================
# 35. MIXED MODEL SELECTION USING MAXIMUM LIKELIHOOD
# ============================================================

# Reduced model: expedition + dive random intercept.
model_reduced_ML <- lme4::lmer(
  log_altitude ~ Expedition + (1 | Dive_ID),
  data = taxon_dive_alt,
  REML = FALSE
)

# Additive model: Taxon + Expedition + dive random intercept.
model_additive_ML <- lme4::lmer(
  log_altitude ~ Taxon + Expedition + (1 | Dive_ID),
  data = taxon_dive_alt,
  REML = FALSE
)

# Interaction model.
model_interaction_ML <- lme4::lmer(
  log_altitude ~ Taxon * Expedition + (1 | Dive_ID),
  data = taxon_dive_alt,
  REML = FALSE
)


# Taxon contribution:
taxon_LRT <- anova(
  model_reduced_ML,
  model_additive_ML
)

cat("\n================ ML MODEL COMPARISON: TAXON EFFECT ================\n")
print(taxon_LRT)

capture.output(
  taxon_LRT,
  file = file.path(output_dir, "mixed_model_taxon_LRT.txt")
)


# Taxon x Expedition interaction:
interaction_LRT <- anova(
  model_additive_ML,
  model_interaction_ML
)

cat("\n================ ML MODEL COMPARISON: TAXON x EXPEDITION ================\n")
print(interaction_LRT)

capture.output(
  interaction_LRT,
  file = file.path(output_dir, "mixed_model_interaction_LRT.txt")
)


# ============================================================
# 36. FINAL ADDITIVE MODEL REFITTED USING REML
# ============================================================

model_taxon_final <- lme4::lmer(
  log_altitude ~ Taxon + Expedition + (1 | Dive_ID),
  data = taxon_dive_alt,
  REML = TRUE
)

cat("\n================ FINAL REML MODEL ================\n")
print(summary(model_taxon_final))

capture.output(
  summary(model_taxon_final),
  file = file.path(output_dir, "final_REML_model_summary.txt")
)


# ============================================================
# 37. FINAL MODEL SINGULARITY AND VARIANCE COMPONENTS
# ============================================================

final_singular <- lme4::isSingular(
  model_taxon_final,
  tol = 1e-4
)

cat("\nSingular fit =", final_singular, "\n")

final_varcorr <- lme4::VarCorr(
  model_taxon_final
)

cat("\n================ FINAL MODEL VARIANCE COMPONENTS ================\n")
print(final_varcorr)

capture.output(
  final_varcorr,
  file = file.path(output_dir, "final_REML_variance_components.txt")
)


# ============================================================
# 38. FINAL MODEL DIAGNOSTICS
# ============================================================

diagnostic_data <- tibble::tibble(
  Fitted = fitted(model_taxon_final),
  Residual = resid(model_taxon_final)
)

p_resid <- ggplot(
  diagnostic_data,
  aes(
    x = Fitted,
    y = Residual
  )
) +
  geom_point() +
  geom_hline(
    yintercept = 0,
    linetype = 2
  ) +
  theme_classic() +
  labs(
    x = "Fitted values",
    y = "Residuals"
  )

print(p_resid)

ggsave(
  filename = file.path(output_dir, "Residuals_versus_fitted_values.png"),
  plot = p_resid,
  width = 6,
  height = 5,
  dpi = 300
)


png(
  filename = file.path(output_dir, "Q-Q_plot.png"),
  width = 1800,
  height = 1500,
  res = 300
)

qqnorm(
  resid(model_taxon_final),
  main = "Normal Q-Q plot"
)

qqline(
  resid(model_taxon_final)
)

dev.off()


# ============================================================
# 39. ESTIMATED MARGINAL MEANS
# ============================================================

taxon_emm_final <- emmeans::emmeans(
  model_taxon_final,
  ~ Taxon
)

cat("\n================ FINAL EMMEANS ON LOG SCALE ================\n")
print(taxon_emm_final)


taxon_emm_ci <- as.data.frame(
  confint(
    taxon_emm_final,
    level = 0.95
  )
)

# Because log_altitude was created manually, back-transform explicitly.
taxon_emm_backtransformed <- taxon_emm_ci %>%
  mutate(
    Adjusted_geometric_mean_m = exp(emmean),
    Lower_95_CI_m = exp(lower.CL),
    Upper_95_CI_m = exp(upper.CL)
  )

cat("\n================ BACK-TRANSFORMED EMMEANS ================\n")
print(taxon_emm_backtransformed)

readr::write_csv(
  taxon_emm_backtransformed,
  file.path(output_dir, "final_taxon_adjusted_altitudes.csv")
)


# ============================================================
# 40. TUKEY-ADJUSTED PAIRWISE COMPARISONS
# ============================================================

taxon_pairs_final <- pairs(
  taxon_emm_final,
  adjust = "tukey"
)

cat("\n================ FINAL TUKEY COMPARISONS ================\n")
print(taxon_pairs_final)

taxon_pairs_df <- as.data.frame(
  taxon_pairs_final
)

readr::write_csv(
  taxon_pairs_df,
  file.path(output_dir, "final_taxon_Tukey_pairwise.csv")
)


# ============================================================
# 41. FINAL MODEL-ADJUSTED TAXON ALTITUDE FIGURE
# ============================================================

plot_emm <- taxon_emm_backtransformed %>%
  mutate(
    Taxon = factor(
      Taxon,
      levels = rev(major_taxa)
    )
  )

p_taxon_adjusted <- ggplot(
  plot_emm,
  aes(
    x = Adjusted_geometric_mean_m,
    y = Taxon
  )
) +
  geom_errorbarh(
    aes(
      xmin = Lower_95_CI_m,
      xmax = Upper_95_CI_m
    ),
    height = 0.15
  ) +
  geom_point(
    size = 3
  ) +
  theme_classic() +
  labs(
    x = "Model-adjusted observation-associated ROV altitude (m)",
    y = NULL
  )

print(p_taxon_adjusted)

ggsave(
  filename = file.path(output_dir, "taxon_adjusted_altitude_figure.png"),
  plot = p_taxon_adjusted,
  width = 7,
  height = 5,
  dpi = 300
)


# ============================================================
# 42. OPTIONAL FIGURE: DOMINANT TAXONOMIC GROUPS
# ============================================================

dominant_taxa <- data_clean %>%
  filter(
    !is.na(Taxon),
    Taxon != "",
    stringr::str_to_lower(Taxon) != "unknown"
  ) %>%
  count(
    Taxon,
    name = "Observations"
  ) %>%
  arrange(
    desc(Observations)
  ) %>%
  slice_head(
    n = 10
  )

p_dominant_taxa <- ggplot(
  dominant_taxa,
  aes(
    x = reorder(Taxon, Observations),
    y = Observations
  )
) +
  geom_col() +
  coord_flip() +
  theme_classic() +
  labs(
    x = NULL,
    y = "Number of faunal observations",
    title = "Most frequently recorded taxonomic categories"
  )

print(p_dominant_taxa)

ggsave(
  filename = file.path(output_dir, "dominant_taxonomic_groups.png"),
  plot = p_dominant_taxa,
  width = 7,
  height = 5,
  dpi = 300
)

# IMPORTANT:
# This plot shows RAW OBSERVATION COUNTS, not abundance.


# ============================================================
# 43. OPTIONAL FIGURE: TAXONOMIC COMPOSITION BY EXPEDITION
# ============================================================

taxonomic_composition_expedition <- data_identified %>%
  count(
    Expedition,
    Taxon,
    name = "N"
  ) %>%
  group_by(Expedition) %>%
  mutate(
    Relative_proportion = N / sum(N)
  ) %>%
  ungroup()

# Keep most common taxa and combine the remainder as "Other"
top_taxa_for_plot <- data_identified %>%
  count(Taxon, sort = TRUE) %>%
  slice_head(n = 8) %>%
  pull(Taxon)

taxonomic_composition_plot_data <- data_identified %>%
  mutate(
    Plot_taxon = if_else(
      Taxon %in% top_taxa_for_plot,
      Taxon,
      "Other"
    )
  ) %>%
  count(
    Expedition,
    Plot_taxon,
    name = "N"
  ) %>%
  group_by(Expedition) %>%
  mutate(
    Relative_proportion = N / sum(N)
  ) %>%
  ungroup()

p_taxonomic_composition <- ggplot(
  taxonomic_composition_plot_data,
  aes(
    x = Expedition,
    y = Relative_proportion,
    fill = Plot_taxon
  )
) +
  geom_col() +
  theme_classic() +
  labs(
    x = NULL,
    y = "Relative proportion of identified observations",
    fill = "Taxonomic category"
  )

print(p_taxonomic_composition)

ggsave(
  filename = file.path(output_dir, "Taxonomic_composition_by_expedition.png"),
  plot = p_taxonomic_composition,
  width = 8,
  height = 5,
  dpi = 300
)

# This is descriptive only.
# The inferential community analysis uses DIVE-LEVEL composition, not pooled
# expedition totals.


# ============================================================
# 44. OPTIONAL FIGURE: NUMBER OF OBSERVATIONS PER DIVE
#     DO NOT CALL THIS AN OBSERVATION RATE.
# ============================================================

observations_per_dive <- data_clean %>%
  count(
    Expedition,
    Dive_ID,
    name = "Faunal_observations"
  )

p_observations_per_dive <- ggplot(
  observations_per_dive,
  aes(
    x = Expedition,
    y = Faunal_observations
  )
) +
  geom_boxplot(
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    size = 2
  ) +
  theme_classic() +
  labs(
    x = NULL,
    y = "Number of faunal observations per dive"
  )

print(p_observations_per_dive)

ggsave(
  filename = file.path(output_dir, "faunal_observations_per_dive.png"),
  plot = p_observations_per_dive,
  width = 7,
  height = 5,
  dpi = 300
)

# A real observation RATE would require:
# observation rate = number of observations / standardized video effort (hours)


# ============================================================
# 45. OPTIONAL RAW OBSERVATION-LEVEL TAXON ALTITUDE PLOTS
#     Annex only; these rows are not statistically independent.
# ============================================================

p_taxon_observation_altitude <- ggplot(
  major_taxon_altitude,
  aes(
    x = Taxon,
    y = Altitude_m
  )
) +
  geom_boxplot(
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    alpha = 0.30
  ) +
  theme_classic() +
  labs(
    x = NULL,
    y = "Observation-associated ROV altitude (m)"
  )

print(p_taxon_observation_altitude)

ggsave(
  filename = file.path(output_dir, "observation_level_taxon_altitude.png"),
  plot = p_taxon_observation_altitude,
  width = 7,
  height = 5,
  dpi = 300
)


p_taxon_observation_altitude_log <- ggplot(
  major_taxon_altitude,
  aes(
    x = Taxon,
    y = Altitude_m
  )
) +
  geom_boxplot(
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.10,
    height = 0,
    alpha = 0.30
  ) +
  scale_y_log10() +
  theme_classic() +
  labs(
    x = NULL,
    y = "Observation-associated ROV altitude (m, log10 scale)"
  )

print(p_taxon_observation_altitude_log)

ggsave(
  filename = file.path(output_dir, "observation_level_taxon_altitude_log_scale.png"),
  plot = p_taxon_observation_altitude_log,
  width = 7,
  height = 5,
  dpi = 300
)


# ============================================================
# 46. SAVE A SIMPLE FINAL RESULTS CHECKLIST
# ============================================================

final_qc <- tibble::tibble(
  Item = c(
    "Total observations",
    "Total dives",
    "M210 observations",
    "MoMARSAT observations",
    "TRANSECT observations",
    "Depth available",
    "Altitude available",
    "Eligible paired altitude dives",
    "Taxon x Dive rows in mixed-model dataset",
    "Final model singular"
  ),
  Value = c(
    nrow(data_clean),
    n_distinct(data_clean$Dive_ID),
    sum(data_clean$Expedition == "M210 2025"),
    sum(data_clean$Expedition == "MoMARSAT 2018"),
    sum(data_clean$Expedition == "TRANSECT 2018"),
    sum(!is.na(data_clean$Depth_m)),
    sum(!is.na(data_clean$Altitude_m)),
    length(eligible_dive_ids),
    nrow(taxon_dive_alt),
    as.character(final_singular)
  )
)

print(final_qc)

readr::write_csv(
  final_qc,
  file.path(output_dir, "final_QC_checklist.csv")
)


# ============================================================
# 47. SOFTWARE CITATIONS AND SESSION INFORMATION
# ============================================================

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

capture.output(
  sessionInfo(),
  file = file.path(output_dir, "sessionInfo.txt")
)


# ============================================================
# 48. SAVE WORKSPACE OBJECTS NEEDED FOR LATER CHECKS
# ============================================================

save(
  data_clean,
  data_identified,
  community_counts,
  community_rel,
  community_pa,
  community_metadata,
  nmds,
  richness_by_dive,
  depth_by_dive,
  data_alt,
  altitude_by_dive,
  zone_support_wide,
  eligible_dive_ids,
  zone_metadata,
  taxon_dive_alt,
  model_reduced_ML,
  model_additive_ML,
  model_interaction_ML,
  model_taxon_final,
  taxon_emm_final,
  taxon_pairs_final,
  file = file.path(
    output_dir,
    "thesis_analysis_workspace.RData"
  )
)


# ============================================================
# 49. FINISHED
# ============================================================

cat("\n============================================================\n")
cat("ANALYSIS COMPLETE\n")
cat("Outputs saved to:\n")
cat(output_dir, "\n")
cat("============================================================\n")

# ============================================================
# EXPECTED RESULTS FROM THE CURRENT FINAL DATASET
# ============================================================
#
# These comments are for QC only. Do not hard-code them into the analysis.
#
# Dataset:
# - 1,148 faunal observations
# - 28 dives
# - M210 2025: 163 observations, 6 dives
# - MoMARSAT 2018: 500 observations, 13 dives
# - TRANSECT 2018: 485 observations, 9 dives
# - Depth: 1,148 / 1,148
# - ROV altitude: 985 / 1,148
#
# Confidence:
# - High: 106
# - Moderate: 1,003
# - Low: 39
#
# Bray-Curtis expedition comparison:
# - PERMANOVA pseudo-F about 2.942
# - R2 about 0.191
# - p about 0.0096
# - PERMDISP p about 0.268
#
# Jaccard expedition comparison:
# - PERMANOVA pseudo-F about 4.421
# - R2 about 0.261
# - p < 0.001
# - PERMDISP p about 0.445
#
# Richness:
# - Kruskal-Wallis H about 4.43
# - p about 0.109
# - epsilon-squared about 0.097
#
# Dive-level median observation depth:
# - Kruskal-Wallis H about 11.14
# - p about 0.0038
# - epsilon-squared about 0.365
#
# MoMARSAT vs TRANSECT dive-level median ROV altitude:
# - W about 26.5
# - p about 0.035
# - effect size r about 0.456
#
# Paired broad altitude zones:
# - Bray PERMANOVA pseudo-F about 0.981, R2 about 0.039, p about 0.218
# - Jaccard PERMANOVA pseudo-F about 0.982, R2 about 0.039, p about 0.316
# - Jaccard PERMDISP F about 0.395, p about 0.529
#
# Taxon-specific model selection (ML):
# - Taxon improves model:
#   chi-square about 19.97, df = 3, p < 0.001
# - Taxon x Expedition interaction:
#   chi-square about 5.40, df = 3, p about 0.145
#
# Final REML variance components:
# - Dive random-intercept SD about 0.382
# - Residual SD about 0.599
#
# Final adjusted geometric mean observation-associated ROV altitude:
# - Actinopterygii about 4.18 m (95% CI about 3.08-5.70)
# - Caridea about 3.74 m (95% CI about 2.75-5.05)
# - Brachyura about 2.02 m (95% CI about 1.44-2.83)
# - Chondrichthyes about 4.82 m (95% CI about 3.50-6.62)
#
# Final Tukey p-values:
# - Actinopterygii - Caridea: about 0.9249
# - Actinopterygii - Brachyura: about 0.0020
# - Actinopterygii - Chondrichthyes: about 0.8731
# - Caridea - Brachyura: about 0.0116
# - Caridea - Chondrichthyes: about 0.5292
# - Brachyura - Chondrichthyes: about 0.0003
#
# Permutation-derived p-values can differ slightly in their final decimal place
# if a different random seed, R version, vegan version, or permutation setup is used.
# ============================================================