#!/usr/bin/env Rscript
# Reference and temporal-dynamics questions: inventory, discovery curves,
# author/journal contributions, sampling completeness (Chao2).
# No spatial dependencies.

library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(forcats)
library(scales)
library(stringr)
library(vegan)

source("scripts/cfg_load_data.R")
source("scripts/cfg_plot_style.R")

# ── helpers ──────────────────────────────────────────────────────────────────
save_tsv <- function(df, name) {
    write_delim(df, file.path("results", paste0(name, ".tsv")), delim = "\t")
    invisible(df)
}
save_plot <- function(p, name, w = 18, h = 12) {
    ggsave(file.path("plots", paste0(name, ".png")),
           plot = p, width = w, height = h, units = "cm", dpi = 300)
    invisible(p)
}

# ── join references to census long ───────────────────────────────────────────
census_long_ref <- census_long_man |>
    left_join(Census_references, by = c("Reference_ID" = "ID"))

################################################################
cat("\n================================================================\n")
cat("REFERENCES — INVENTORY\n")
cat("================================================================\n")

# Q: Total references; single-cave vs multi-cave
cat("\n--- Q: Reference inventory ---\n")
ref_cave_counts <- census_long_ref |>
    filter(!is.na(Reference_ID)) |>
    distinct(Reference_ID, Cave_ID) |>
    count(Reference_ID, name = "n_caves")

ref_inv <- tibble(
    metric = c("Total references",
               "Single-cave references (1 cave)",
               "Multi-cave references (≥2 caves)"),
    count  = c(nrow(Census_references),
               sum(ref_cave_counts$n_caves == 1),
               sum(ref_cave_counts$n_caves >= 2))
)
print(ref_inv)
save_tsv(ref_inv, "q_refs_inventory")

p <- ggplot(ref_inv |> tail(2),
            aes(x = metric, y = count, fill = metric)) +
    geom_col(width = 0.5, show.legend = FALSE) +
    geom_text(aes(label = count), vjust = -0.4, size = 5) +
    scale_fill_manual(values = c("Single-cave references (1 cave)"     = "#0072B2",
                                  "Multi-cave references (≥2 caves)"    = "#D55E00")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
    labs(title    = "Reference inventory: single-cave vs multi-cave",
         subtitle = paste0(ref_inv$count[1], " total references"),
         x = NULL, y = "Number of references") +
    theme_cfg()
save_plot(p, "q_refs_inventory", w = 14, h = 9)

# Q: References covering the most caves
cat("\n--- Q: References covering most caves ---\n")
refs_most_caves <- ref_cave_counts |>
    left_join(Census_references |> select(ID, Short, Title, Year),
              by = c("Reference_ID" = "ID")) |>
    arrange(desc(n_caves)) |>
    head(20) |>
    mutate(label = paste0(Short, " (", Year, ")"))
print(refs_most_caves |> select(Short, Year, n_caves))
save_tsv(refs_most_caves, "q_refs_most_caves")

p <- ggplot(refs_most_caves |>
                mutate(label = fct_reorder(label, n_caves)),
            aes(x = label, y = n_caves, fill = Year)) +
    geom_col(width = 0.75) +
    geom_text(aes(label = n_caves), hjust = -0.2, size = 3.5) +
    scale_fill_gradient(low = seq_lo, high = seq_hi, name = "Year") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
    coord_flip() +
    labs(title    = "Top 20 references by number of caves covered",
         x = NULL, y = "Number of caves") +
    theme_cfg_bar()
save_plot(p, "q_refs_most_caves", w = 24, h = 14)

################################################################
cat("\n================================================================\n")
cat("TEMPORAL — SPECIES DISCOVERY\n")
cat("================================================================\n")

# First record per species (earliest year it appears in any reference)
first_per_species <- census_long_ref |>
    filter(!is.na(Year), !grepl("\\bsp\\.$", Species)) |>
    distinct(Species, Year) |>
    group_by(Species) |>
    summarise(first_year = min(Year), .groups = "drop")

# First record per cave
first_per_cave <- census_long_ref |>
    filter(!is.na(Year)) |>
    distinct(Cave_ID, Year) |>
    group_by(Cave_ID) |>
    summarise(first_year = min(Year), .groups = "drop")

# Q: New species records per decade
cat("\n--- Q: Species first records per decade ---\n")
species_per_decade <- first_per_species |>
    mutate(decade = floor(first_year / 10) * 10) |>
    count(decade, name = "n_new_species") |>
    arrange(decade) |>
    mutate(cumulative = cumsum(n_new_species))
print(species_per_decade)
save_tsv(species_per_decade, "q_species_per_decade")

# Dual-axis: bars = new per decade, line = cumulative
max_new  <- max(species_per_decade$n_new_species)
max_cum  <- max(species_per_decade$cumulative)
scale_f  <- max_cum / max_new

p <- ggplot(species_per_decade, aes(x = decade)) +
    geom_col(aes(y = n_new_species), fill = "#0072B2", width = 8, alpha = 0.8) +
    geom_line(aes(y = cumulative / scale_f), colour = "#D55E00", linewidth = 1.2) +
    geom_point(aes(y = cumulative / scale_f), colour = "#D55E00", size = 2.5) +
    scale_x_continuous(breaks = seq(1860, 2030, 10)) +
    scale_y_continuous(
        name     = "New species per decade",
        sec.axis = sec_axis(~ . * scale_f, name = "Cumulative species",
                            breaks = seq(0, max_cum, 100))
    ) +
    labs(title    = "Cave species discovery by decade",
         subtitle = "Blue bars: new first records; orange line: cumulative total",
         x        = "Decade") +
    theme_cfg() +
    theme(axis.text.x      = element_text(angle = 45, hjust = 1),
          axis.title.y      = element_text(colour = "#0072B2"),
          axis.title.y.right = element_text(colour = "#D55E00"))
save_plot(p, "q_species_per_decade", w = 26, h = 14)

# Q: Cumulative species discovery curve
cat("\n--- Q: Cumulative species discovery curve ---\n")
accum_all <- first_per_species |>
    arrange(first_year) |>
    mutate(cumulative = row_number()) |>
    group_by(first_year) |>
    slice_max(cumulative, n = 1) |>
    ungroup()

accum_endemic <- first_per_species |>
    left_join(species |> select(Species_Full_Name, Distribution),
              by = c("Species" = "Species_Full_Name")) |>
    filter(Distribution == "Endemic to Greece") |>
    arrange(first_year) |>
    mutate(cumulative = row_number()) |>
    group_by(first_year) |>
    slice_max(cumulative, n = 1) |>
    ungroup()

accum_data <- bind_rows(
    accum_all    |> mutate(type = "All species"),
    accum_endemic |> mutate(type = "Endemic to Greece")
)
save_tsv(accum_data |> select(first_year, cumulative, type),
         "q_species_accumulation")

p <- ggplot(accum_data, aes(x = first_year, y = cumulative, colour = type)) +
    geom_line(linewidth = 1.2) +
    geom_point(data = accum_data |> filter(first_year %% 10 == 0), size = 2) +
    scale_colour_manual(values = c("All species" = "#0072B2",
                                   "Endemic to Greece" = "#D55E00"),
                        name = NULL) +
    scale_x_continuous(breaks = seq(1860, 2030, 10)) +
    labs(title    = "Cumulative cave species discovery over time",
         x = "Year of first record", y = "Cumulative number of species") +
    theme_cfg() +
    theme(legend.position   = c(0.18, 0.85),
          axis.text.x        = element_text(angle = 45, hjust = 1))
save_plot(p, "q_species_accumulation", w = 26, h = 14)

# Q: Caves first described per decade
cat("\n--- Q: Caves first described per decade ---\n")
caves_per_decade <- first_per_cave |>
    mutate(decade = floor(first_year / 10) * 10) |>
    count(decade, name = "n_new_caves") |>
    arrange(decade) |>
    mutate(cumulative = cumsum(n_new_caves))
print(caves_per_decade)
save_tsv(caves_per_decade, "q_caves_per_decade")

p <- ggplot(caves_per_decade, aes(x = decade, y = n_new_caves)) +
    geom_col(fill = "#009E73", width = 8, alpha = 0.85) +
    geom_text(aes(label = n_new_caves), vjust = -0.3, size = 3.2) +
    scale_x_continuous(breaks = seq(1860, 2030, 10)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title    = "Caves with first fauna records per decade",
         x = "Decade", y = "Number of caves") +
    theme_cfg() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_plot(p, "q_caves_per_decade", w = 22, h = 12)

# Q: Records per decade (all census records, not just firsts)
cat("\n--- Q: Records per decade ---\n")
records_per_decade <- census_long_ref |>
    filter(!is.na(Year)) |>
    distinct(Cave_ID, Species, Reference_ID, Year) |>
    mutate(decade = floor(Year / 10) * 10) |>
    count(decade, name = "n_records") |>
    arrange(decade)
print(records_per_decade)
save_tsv(records_per_decade, "q_records_per_decade")

p <- ggplot(records_per_decade, aes(x = decade, y = n_records)) +
    geom_col(fill = "#0072B2", width = 8, alpha = 0.85) +
    geom_text(aes(label = n_records), vjust = -0.3, size = 3.2) +
    scale_x_continuous(breaks = seq(1860, 2030, 10)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title    = "Cave fauna records (distinct cave × species × reference) per decade",
         x = "Decade", y = "Number of records") +
    theme_cfg() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_plot(p, "q_records_per_decade", w = 22, h = 12)

# Q: Post-2000 species
cat("\n--- Q: Species first recorded after 2000 ---\n")
post2000 <- first_per_species |>
    filter(first_year >= 2000) |>
    left_join(species |> select(Species_Full_Name, Classification, Order, Distribution),
              by = c("Species" = "Species_Full_Name")) |>
    arrange(first_year)
cat("Species first recorded ≥ 2000:", nrow(post2000), "\n")
cat("By classification:\n")
print(post2000 |> count(Classification, sort = TRUE))
save_tsv(post2000, "q_species_post2000")

################################################################
cat("\n================================================================\n")
cat("REFERENCES — AUTHOR AND JOURNAL CONTRIBUTIONS\n")
cat("================================================================\n")

# Q: Author contributions (top surnames from Short)
cat("\n--- Q: Author contributions (top 20) ---\n")
author_counts <- Census_references |>
    filter(!is.na(Short)) |>
    mutate(surname = str_extract(Short, "^[A-Za-zÀ-ÖØ-öø-ÿ''-]+")) |>
    count(surname, name = "n_refs") |>
    arrange(desc(n_refs)) |>
    filter(!is.na(surname))
print(head(author_counts, 20))
save_tsv(author_counts, "q_author_contributions")

p <- ggplot(author_counts |> head(20) |>
                mutate(surname = fct_reorder(surname, n_refs)),
            aes(x = surname, y = n_refs, fill = n_refs)) +
    geom_col(width = 0.75, show.legend = FALSE) +
    geom_text(aes(label = n_refs), hjust = -0.2, size = 3.5) +
    scale_fill_gradient(low = seq_lo, high = seq_hi) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
    coord_flip() +
    labs(title    = "Top 20 authors by number of references",
         subtitle = "Author surname extracted from Reference_Short",
         x = NULL, y = "Number of references") +
    theme_cfg_bar()
save_plot(p, "q_author_contributions", w = 18, h = 14)

# Q: Journal contributions — extract journal from Section
cat("\n--- Q: Journal contributions (top 20) ---\n")
journal_counts <- Census_references |>
    filter(!is.na(Section), nchar(Section) > 2) |>
    mutate(journal = str_extract(Section, "^[A-Za-zÀ-ÿ .,'()-]+") |>
               str_trim() |>
               str_replace(",$", "") |>
               str_replace("\\.$", "")) |>
    filter(!is.na(journal), nchar(journal) > 2) |>
    count(journal, name = "n_refs") |>
    arrange(desc(n_refs))
print(head(journal_counts, 20))
save_tsv(journal_counts, "q_journal_contributions")

p <- ggplot(journal_counts |> head(20) |>
                mutate(journal = fct_reorder(journal, n_refs)),
            aes(x = journal, y = n_refs, fill = n_refs)) +
    geom_col(width = 0.75, show.legend = FALSE) +
    geom_text(aes(label = n_refs), hjust = -0.2, size = 3) +
    scale_fill_gradient(low = seq_lo, high = seq_hi) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
    coord_flip() +
    labs(title    = "Top 20 publication venues by number of references",
         subtitle = "Extracted from Section field (journal/book citation line)",
         x = NULL, y = "Number of references") +
    theme_cfg_bar()
save_plot(p, "q_journal_contributions", w = 22, h = 14)

# Q: Species per reference (effort ratio histogram)
cat("\n--- Q: Species per reference ---\n")
refs_species_count <- census_long_ref |>
    filter(!is.na(Reference_ID), !grepl("\\bsp\\.$", Species)) |>
    distinct(Reference_ID, Species) |>
    count(Reference_ID, name = "n_species_per_ref")

cat("Mean species per reference:", round(mean(refs_species_count$n_species_per_ref), 1), "\n")
cat("Median species per reference:", median(refs_species_count$n_species_per_ref), "\n")
save_tsv(refs_species_count, "q_refs_species_per_ref")

p <- ggplot(refs_species_count, aes(x = n_species_per_ref)) +
    geom_histogram(bins = 40, fill = "#0072B2", colour = "white", linewidth = 0.2) +
    scale_x_continuous(breaks = seq(0, 300, 25)) +
    labs(title    = "Distribution of species per reference",
         subtitle = paste0("Mean = ", round(mean(refs_species_count$n_species_per_ref), 1),
                           "; Median = ", median(refs_species_count$n_species_per_ref)),
         x = "Species per reference", y = "Number of references") +
    theme_cfg()
save_plot(p, "q_refs_species_per_ref", w = 18, h = 10)

################################################################
cat("\n================================================================\n")
cat("SAMPLING COMPLETENESS (Chao2 per region)\n")
cat("================================================================\n")

# Q: Chao2 estimators per region
cat("\n--- Q: Chao2 completeness estimates per region ---\n")

# Build species × cave incidence matrix per region
# Region comes from caves data, joined via census
cave_region_map <- caves |>
    select(Cave_ID, Region) |>
    filter(!is.na(Region))

census_region <- census_all_species |>
    filter(!grepl("\\bsp\\.$", Species)) |>
    distinct(Cave_ID, Species) |>
    inner_join(cave_region_map, by = "Cave_ID")

regions <- sort(unique(census_region$Region))

chao2_results <- lapply(regions, function(reg) {
    spp_per_cave <- census_region |>
        filter(Region == reg) |>
        select(Cave_ID, Species) |>
        distinct()

    if (n_distinct(spp_per_cave$Cave_ID) < 3) return(NULL)

    # Incidence matrix: rows = caves, columns = species (presence = 1)
    inc_wide <- spp_per_cave |>
        mutate(present = 1L) |>
        pivot_wider(names_from = Species, values_from = present, values_fill = 0L)

    mat <- as.matrix(inc_wide |> select(-Cave_ID))

    # Cave records are incidences, not individual abundances. specpool uses
    # species present in one/two caves and retains the number of sampling units.
    # See https://vegandevs.github.io/vegan/reference/specpool.html
    est <- vegan::specpool(mat, smallsample = TRUE)

    tibble(
        Region         = reg,
        n_caves        = n_distinct(spp_per_cave$Cave_ID),
        observed_sp    = as.integer(est$Species),
        chao2          = round(est$chao, 1),
        chao2_se       = round(est$chao.se, 1),
        prop_observed  = round(est$Species / est$chao, 3)
    )
})

chao2_df <- bind_rows(Filter(Negate(is.null), chao2_results)) |>
    arrange(prop_observed)
print(chao2_df)
save_tsv(chao2_df, "q_sampling_completeness")

p <- ggplot(chao2_df |>
                mutate(Region = fct_reorder(Region, prop_observed)),
            aes(x = Region)) +
    geom_col(aes(y = chao2), fill = seq_lo, width = 0.6) +
    geom_col(aes(y = observed_sp), fill = "#0072B2", width = 0.6) +
    geom_text(aes(y = chao2, label = round(prop_observed, 2)),
              hjust = -0.2, size = 3.2, colour = "#333333") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.35))) +
    coord_flip() +
    labs(title    = "Sampling completeness by region (Chao2 estimator)",
         subtitle = "Dark blue = observed species; light blue = incidence-based Chao2 estimate; label = proportion observed",
         x = NULL, y = "Number of species") +
    theme_cfg_bar()
save_plot(p, "q_sampling_completeness", w = 20, h = 13)

# Q: Are discovery rates levelling off (open frontier vs near-complete)?
cat("\n--- Q: Is species discovery levelling off? ---\n")
# Look at rate of increase in recent decades
recent_rate <- species_per_decade |>
    filter(decade >= 1970) |>
    mutate(delta = c(NA, diff(cumulative)),
           pct_increase = round(delta / lag(cumulative) * 100, 1))
print(recent_rate)
save_tsv(recent_rate, "q_sampling_discovery_rate")

################################################################
cat("\n================================================================\n")
cat("DISCOVERY CURVES BY CLASSIFICATION AND TAXONOMIC CLASS\n")
cat("================================================================\n")

# Q: Cumulative species discovery by ecological classification
cat("\n--- Q: Cumulative discovery by ecological classification ---\n")
accum_all_clf <- census_long_ref |>
    filter(!is.na(Year), !grepl("\\bsp\\.$", Species)) |>
    distinct(Species, Year) |>
    group_by(Species) |>
    slice_min(Year, n = 1, with_ties = FALSE) |>
    ungroup() |>
    count(Year, name = "n_new") |>
    arrange(Year) |>
    mutate(cumulative = cumsum(n_new), Classification = "All species")

accum_endemic_clf <- census_long_ref |>
    filter(!is.na(Year), !grepl("\\bsp\\.$", Species)) |>
    left_join(species |> select(Species_Full_Name, Distribution),
              by = c("Species" = "Species_Full_Name")) |>
    filter(Distribution == "Endemic to Greece") |>
    distinct(Species, Year) |>
    group_by(Species) |>
    slice_min(Year, n = 1, with_ties = FALSE) |>
    ungroup() |>
    count(Year, name = "n_new") |>
    arrange(Year) |>
    mutate(cumulative = cumsum(n_new), Classification = "Endemic to Greece")

accum_troglo_clf <- census_long_ref |>
    filter(!is.na(Year), !grepl("\\bsp\\.$", Species)) |>
    left_join(species |> select(Species_Full_Name, Classification),
              by = c("Species" = "Species_Full_Name")) |>
    filter(Classification %in% c("Troglobiont", "Stygobiont")) |>
    distinct(Species, Year) |>
    group_by(Species) |>
    slice_min(Year, n = 1, with_ties = FALSE) |>
    ungroup() |>
    count(Year, name = "n_new") |>
    arrange(Year) |>
    mutate(cumulative = cumsum(n_new), Classification = "Troglobiont + Stygobiont")

accum_trophile_clf <- census_long_ref |>
    filter(!is.na(Year), !grepl("\\bsp\\.$", Species)) |>
    left_join(species |> select(Species_Full_Name, Classification),
              by = c("Species" = "Species_Full_Name")) |>
    filter(Classification %in% c("Troglophile", "Stygophile")) |>
    distinct(Species, Year) |>
    group_by(Species) |>
    slice_min(Year, n = 1, with_ties = FALSE) |>
    ungroup() |>
    count(Year, name = "n_new") |>
    arrange(Year) |>
    mutate(cumulative = cumsum(n_new), Classification = "Troglophile + Stygophile")

accum_clf <- bind_rows(accum_all_clf, accum_endemic_clf,
                        accum_troglo_clf, accum_trophile_clf)
save_tsv(accum_clf |> select(Year, cumulative, Classification),
         "q_species_accumulation_by_classification")

# top 10 references by number of new species introduced (for markers below)
first_occurrence_per_species_clf <- census_long_ref |>
    filter(!is.na(Year), !grepl("\\bsp\\.$", Species)) |>
    distinct(Species, Reference_ID, Year, Short, Title) |>
    arrange(Year) |>
    mutate(is_first = !duplicated(Species)) |>
    filter(is_first)

top10_refs_clf <- first_occurrence_per_species_clf |>
    group_by(Reference_ID, Short, Title, Year) |>
    summarise(n_new_species = n(), .groups = "drop") |>
    arrange(desc(n_new_species)) |>
    head(10)

# final cumulative count per classification (end-of-line labels)
line_ends_clf <- accum_clf |>
    group_by(Classification) |>
    slice_max(Year, n = 1, with_ties = FALSE) |>
    ungroup()

p <- ggplot(accum_clf, aes(x = Year, y = cumulative, colour = Classification)) +
    geom_line(linewidth = 1) +
    geom_point(data = top10_refs_clf,
               aes(x = Year, y = 0, size = n_new_species), inherit.aes = FALSE,
               shape = 21, fill = "#e74c3c", colour = "white") +
    scale_size_area(max_size = 8, name = "New species\nintroduced",
                    breaks = c(10, 25, 40)) +
    ggrepel::geom_text_repel(
        data = top10_refs_clf,
        aes(x = Year, y = 0, label = Short), inherit.aes = FALSE,
        size = 2.6, colour = "#c0392b", fontface = "italic",
        nudge_y = 70, direction = "both", hjust = 0,
        segment.colour = "#c0392b", segment.size = 0.3,
        min.segment.length = 0, box.padding = 0.6, point.padding = 0.3,
        max.overlaps = Inf, seed = 42) +
    ggrepel::geom_text_repel(
        data = line_ends_clf,
        aes(x = Year, y = cumulative, label = cumulative, colour = Classification),
        hjust = 0, direction = "y", nudge_x = 6, xlim = c(2027, NA),
        segment.size = 0.3, size = 3.5, fontface = "bold",
        show.legend = FALSE, max.overlaps = Inf, seed = 1) +
    scale_colour_manual(name = NULL, values = c(
        "All species"              = "#0072B2",
        "Endemic to Greece"        = "#D55E00",
        "Troglobiont + Stygobiont" = "#009E73",
        "Troglophile + Stygophile" = "#E69F00"
    )) +
    scale_x_continuous(breaks = seq(1860, 2030, 20), limits = c(1860, 2050),
                       expand = expansion(mult = c(0.01, 0.01))) +
    scale_y_continuous(expand = expansion(mult = c(0.01, 0.05))) +
    labs(title    = "Cumulative species discovery by ecological classification",
         subtitle = "Red markers: top 10 references by new species introduced",
         x = "Year", y = "Cumulative number of species") +
    theme_cfg() +
    theme(legend.position = c(0.14, 0.58),
          legend.box = "vertical",
          legend.spacing.y = unit(2, "pt"),
          legend.key.size = unit(10, "pt"),
          legend.background = element_rect(fill = alpha("white", 0.7), colour = NA))
save_plot(p, "q_species_accumulation_by_classification", w = 22, h = 13)

# Q: Cumulative discovery for key taxonomic classes
cat("\n--- Q: Cumulative species discovery by taxonomic class ---\n")
accum_taxclass <- census_long_ref |>
    filter(!is.na(Year), !grepl("\\bsp\\.$", Species)) |>
    left_join(species |> select(Species_Full_Name, Class),
              by = c("Species" = "Species_Full_Name")) |>
    filter(Class %in% c("Insecta", "Arachnida", "Malacostraca", "Mammalia")) |>
    distinct(Species, Class, Year) |>
    group_by(Species) |>
    slice_min(Year, n = 1, with_ties = FALSE) |>
    ungroup() |>
    count(Class, Year, name = "n_new") |>
    arrange(Class, Year) |>
    group_by(Class) |>
    mutate(cumulative = cumsum(n_new)) |>
    ungroup()
save_tsv(accum_taxclass, "q_species_accumulation_by_taxclass")

p <- ggplot(accum_taxclass,
            aes(x = Year, y = cumulative, colour = Class)) +
    geom_line(linewidth = 1) +
    scale_x_continuous(breaks = seq(1860, 2030, 20), limits = c(1860, 2030)) +
    scale_y_continuous(expand = expansion(mult = c(0.01, 0.05))) +
    scale_colour_viridis_d(option = "D") +
    labs(title  = "Cumulative species discovery by taxonomic class",
         x = "Year", y = "Cumulative number of species", colour = NULL) +
    theme_cfg() +
    theme(legend.position = "bottom")
save_plot(p, "q_species_accumulation_by_taxclass", w = 20, h = 12)

################################################################
cat("\n================================================================\n")
cat("SPECIES 'LOST?' — OLD RECORDS, NOT RE-FOUND IN WELL-SAMPLED CAVES\n")
cat("================================================================\n")

# Criteria:
#   - species last recorded ≥ 60 years ago (≤ cutoff_year)
#   - in a cave that was subsequently referenced ≥ 2 more times
#   - species not present in any of those later references

cutoff_year <- as.integer(format(Sys.Date(), "%Y")) - 60L
cat("Cutoff year:", cutoff_year,
    "(species must have been last seen at or before this year)\n\n")

# Last year each species was seen in each specific cave
last_sp_cave <- census_long_ref |>
    filter(!is.na(Year), !grepl("\\bsp\\.$", Species)) |>
    distinct(Cave_ID, Species, Reference_ID, Year) |>
    group_by(Cave_ID, Species) |>
    summarise(last_year_in_cave = max(Year), .groups = "drop")

# All distinct reference years per cave (any species, any reference)
cave_ref_years <- census_long_ref |>
    filter(!is.na(Year)) |>
    distinct(Cave_ID, Reference_ID, Year) |>
    rename(ref_year = Year)

# For each old species–cave pair, count references to that cave AFTER last_year_in_cave
# (these are opportunities the species could have been re-detected but wasn't)
lost_check <- last_sp_cave |>
    filter(last_year_in_cave <= cutoff_year) |>
    inner_join(cave_ref_years, by = "Cave_ID",
               relationship = "many-to-many") |>
    filter(ref_year > last_year_in_cave) |>
    group_by(Cave_ID, Species, last_year_in_cave) |>
    summarise(n_later_refs = n_distinct(Reference_ID), .groups = "drop") |>
    filter(n_later_refs >= 2)

# Keep local gaps even when a species has newer records elsewhere. References
# to other fauna do not establish repeat surveys or local absence.
species_last_record <- last_sp_cave |>
    group_by(Species) |>
    summarise(last_year = max(last_year_in_cave), .groups = "drop")

local_record_gaps <- lost_check |>
    left_join(species_last_record, by = "Species") |>
    mutate(recorded_since_cutoff = last_year > cutoff_year,
           cutoff_year = cutoff_year)
save_tsv(local_record_gaps, "q_species_local_record_gaps")

# Species-level candidates must have no newer record anywhere in CFG.
lost_species <- local_record_gaps |>
    filter(!recorded_since_cutoff) |>
    group_by(Species) |>
    summarise(
        n_qualifying_caves = n_distinct(Cave_ID),
        last_year          = first(last_year),
        max_later_refs     = max(n_later_refs),
        qualifying_caves   = paste(sort(unique(Cave_ID)), collapse = "|"),
        .groups            = "drop"
    ) |>
    left_join(species |> select(Species_Full_Name, Classification, Order, Family,
                                 Distribution, IUCN_Red_List),
              by = c("Species" = "Species_Full_Name")) |>
    mutate(status = "No recent CFG record", cutoff_year = cutoff_year) |>
    arrange(last_year, Species)

cat("Species with no recent CFG record:", nrow(lost_species), "\n")
cat("\nBy classification:\n")
print(lost_species |> count(Classification, sort = TRUE))
cat("\nBy Order (top 10):\n")
print(lost_species |> count(Order, sort = TRUE) |> head(10))
cat("\nFull table:\n")
print(lost_species |> select(Species, Classification, Order, last_year,
                               n_qualifying_caves, max_later_refs, status),
      n = Inf)
save_tsv(lost_species, "q_species_lost")

# ── Plot: last record year per species, coloured by classification ─────────────
n_lost <- nrow(lost_species)
txt_sz <- if (n_lost > 60) 1.8 else if (n_lost > 30) 2.2 else 2.8
p_h    <- max(10, n_lost * 0.32 + 3)

p_lost <- ggplot(
        lost_species |>
            mutate(Species = fct_reorder(Species, last_year),
                   Classification = factor(Classification,
                                           levels = names(clf_colours))),
        aes(x = last_year, y = Species, colour = Classification)) +
    geom_vline(xintercept = cutoff_year, linetype = "dashed",
               colour = "#aaaaaa", linewidth = 0.4) +
    geom_segment(aes(x = min(last_year) - 2, xend = last_year,
                     yend = Species),
                 colour = "#e0e0e0", linewidth = 0.3) +
    geom_point(aes(size = n_qualifying_caves), alpha = 0.85) +
    scale_colour_manual(values = clf_colours, name = "Classification",
                        drop = FALSE, na.value = "#bbbbbb") +
    scale_size_continuous(name = "Qualifying\ncaves", range = c(1.5, 5)) +
    scale_x_continuous(breaks = seq(1850, cutoff_year, 10)) +
    annotate("text", x = cutoff_year + 0.5, y = 1,
             label = paste0("cutoff\n", cutoff_year), hjust = 0,
             size = 2.8, colour = "#888888") +
    labs(title    = "Species with no CFG record for at least 60 years",
         subtitle = paste0("No newer record anywhere in CFG; ≥ 2 later references to a previously occupied cave\n",
                           "n = ", n_lost, " species; point size = number of qualifying caves"),
         caption = "A bibliographic record gap does not establish extinction or repeat survey effort.",
         x = "Year of last record anywhere in CFG", y = NULL) +
    theme_cfg() +
    theme(axis.text.y     = element_text(size = txt_sz, face = "italic"),
          axis.ticks.y    = element_blank(),
          legend.position = "right")
save_plot(p_lost, "q_species_lost", w = 26, h = p_h)

cat("\n================================================================\n")
cat("DONE — results/ and plots/ updated\n")
cat("================================================================\n")
