# title: We Are Not Ready for the “Flood”. Will We Ever Be Ready?

# author: Federico D'Atri, University of Trieste

# source: https://blacklight.science/posts/papers-report-rng-data/


###
# load packages
###

library(data.table)
library(ggplot2)

########
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
########


#Load data####

dat <- fread("seeded_in_paper.csv")

setnames(dat, "citation_count", "citations")

dat[, citations := as.numeric(citations)]


# Check for duplicated papers and missing values

stopifnot(
  !anyDuplicated(dat$paper_link),
  all(dat$citations >= 0),
  all(dat$year > 0 & dat$year <= 2026)
)


#Descriptive statistics####

# Compute the average number of citations per year for each paper,
# including both the year of publication and the year of the Blacklight report

dat[, citations_per_year := citations / (2026 - year + 1)]


# Overall descriptive statistics

descriptive_stats <- dat[, .(
  n_papers                = .N,
  n_journals              = uniqueN(journal),
  mean_citations          = mean(citations),
  median_citations        = median(citations),
  total_citations         = sum(citations),
  n_above_100             = sum(citations > 100),
  mean_citations_per_year = mean(citations_per_year)
)]

print(descriptive_stats)


# Descriptive statistics by year of publication

descriptive_stats_year <- dat[, .(
  n_papers                = .N,
  mean_citations          = mean(citations),
  median_citations        = median(citations),
  total_citations         = sum(citations),
  n_above_100             = sum(citations > 100),
  mean_citations_per_year = mean(citations_per_year)
), by = year][order(year)]

print(descriptive_stats_year)


#Number of papers flagged by Blacklight as a function of the year of publication####

# Include years in which no papers were flagged

dat_year <- data.table(year = seq(min(dat$year), max(dat$year)))

dat_year <- merge(
  dat_year,
  descriptive_stats_year[, .(year, n_papers)],
  by    = "year",
  all.x = TRUE
)

dat_year[is.na(n_papers), n_papers := 0L]


# Plot

plot_year <- ggplot(dat_year, aes(x = year, y = n_papers)) +
  geom_line(
    color     = "#0072B2",
    linewidth = 1
  ) +
  geom_point(
    shape  = 21,
    size   = 3.5,
    stroke = 0.8,
    color  = "black",
    fill   = "#0072B2"
  ) +
  scale_x_continuous(
    breaks = seq(min(dat_year$year), max(dat_year$year), 1),
    expand = expansion(mult = c(0.03, 0.03))
  ) +
  scale_y_continuous(
    breaks       = seq(0, 250, 25),
    minor_breaks = seq(0, 250, 12.5),
    expand       = expansion(mult = c(0.03, 0.05))
  ) +
  labs(
    x = "Year of Publication",
    y = "Number of Flagged Papers"
  ) +
  theme_minimal() +
  theme(
    axis.title        = element_text(size = 14, face = "bold"),
    axis.text         = element_text(size = 12, face = "bold"),
    panel.border      = element_rect(color = "black", fill = NA, linewidth = 1),
    panel.grid.major  = element_line(linetype = "dotted", color = "gray80", linewidth = 0.4),
    panel.grid.minor  = element_line(linetype = "dotted", color = "gray90", linewidth = 0.3),
    axis.ticks        = element_line(linewidth = 0.7, color = "black"),
    axis.ticks.length = unit(0.2, "cm"),
    axis.line         = element_blank(),
    aspect.ratio      = 0.5
  )

plot_year


#Save plot####

ggsave(
  "flagged_by_year.png",
  plot_year,
  width  = 10,
  height = 5.5,
  units  = "in",
  dpi    = 300,
  bg     = "white"
)