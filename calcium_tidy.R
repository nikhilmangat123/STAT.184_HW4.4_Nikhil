# Ulnar calcium, 31 women, four annual measurements: tidy the data and plot change by treatment group.
# Usage: Rscript calcium_tidy.R [path/to/calcium.csv]   (the CSV is read, never written)

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)

args <- commandArgs(trailingOnly = TRUE)
path <- if (length(args) >= 1) args[1] else "calcium.csv"

# 1. Read. The header repeats y0..y3, so repair names to make them unique
#    (y0...1, ..., y3...4, y0...5, ..., y3...8).
raw <- read_csv(path, name_repair = "unique", show_col_types = FALSE)
stopifnot(ncol(raw) == 8)

# 2-4. Split by column position, record group and subject explicitly,
#      rename to a common set of names, then bind.
occasions <- c("initial", "year1", "year2", "year3")

label_half <- function(half, group_name, id_prefix) {
  half |>
    setNames(occasions) |>
    mutate(
      group   = group_name,
      subject = sprintf("%s%02d", id_prefix, row_number()),
      .before = 1
    )
}

wide <- bind_rows(
  label_half(raw[, 1:4], "Null",          "N"),
  label_half(raw[, 5:8], "Diet/exercise", "D")
)

# 5. Drop the structural placeholder: a row with no measurements at all.
#    (Not drop_na(): that would also delete a real woman with one missed visit.)
wide <- wide |> filter(!if_all(all_of(occasions), is.na))

# 6. Check: 31 women, 15 null, 16 diet/exercise, IDs unique, nothing else missing.
n_by_group <- table(wide$group)
stopifnot(
  nrow(wide) == 31,
  n_distinct(wide$subject) == 31,
  n_by_group[["Null"]] == 15,
  n_by_group[["Diet/exercise"]] == 16,
  !anyNA(wide)
)

# 7-8. Pivot longer; turn the occasion labels into a numeric year and an ordered factor.
tidy <- wide |>
  pivot_longer(all_of(occasions), names_to = "occasion", values_to = "calcium") |>
  mutate(
    year     = match(occasion, occasions) - 1L,
    occasion = factor(occasion, levels = occasions,
                      labels = c("Initial", "Year 1", "Year 2", "Year 3"),
                      ordered = TRUE),
    group    = factor(group, levels = c("Null", "Diet/exercise"))
  ) |>
  select(subject, group, occasion, year, calcium)

# 9. Check: 31 women x 4 occasions = 124 rows, exactly 4 per woman.
stopifnot(
  nrow(tidy) == 124,
  all(count(tidy, subject)$n == 4),
  !anyNA(tidy)
)

write_csv(tidy, "calcium_tidy.csv")

# 10-11. Plot: one thin line per woman, group means on top.
group_cols <- c("Null" = "#0072B2", "Diet/exercise" = "#D55E00")

p <- ggplot(tidy, aes(x = year, y = calcium, color = group)) +
  geom_line(aes(group = subject), linewidth = 0.4, alpha = 0.35) +
  geom_point(aes(group = subject), size = 0.9, alpha = 0.35) +
  stat_summary(aes(group = group), fun = mean, geom = "line", linewidth = 1.3) +
  stat_summary(aes(group = group), fun = mean, geom = "point", size = 2.8) +
  scale_x_continuous(breaks = 0:3,
                     labels = c("Initial", "Year 1", "Year 2", "Year 3"),
                     expand = expansion(mult = 0.04)) +
  scale_color_manual(values = group_cols, name = "Treatment group") +
  labs(
    title    = "Ulnar calcium in 31 women at four annual measurements, by treatment group",
    subtitle = "Thin lines: individual women. Thick lines: group means (null n = 15, diet/exercise n = 16).",
    x        = "Measurement occasion",
    y        = "Ulnar calcium level, dominant arm (photon absorptiometry)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position    = "top",
    legend.justification = "left",
    panel.grid.minor   = element_blank(),
    plot.title         = element_text(face = "bold"),
    plot.title.position = "plot"
  )

ggsave("calcium_plot.png", p, width = 8, height = 5.5, dpi = 200, bg = "white")

# Numbers behind the thick lines, for reference.
tidy |>
  group_by(group, occasion) |>
  summarise(mean = mean(calcium), sd = sd(calcium), .groups = "drop") |>
  print()
tidy |>
  group_by(subject) |>
  mutate(change = calcium - calcium[year == 0]) |>
  group_by(group, occasion) |>
  summarise(mean_change = mean(change), sd_change = sd(change), .groups = "drop") |>
  print()
