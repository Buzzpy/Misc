# NOTE: the package used, scf, may not support older versions of R/RStudio. If any errors occur in loading the data, please update your R/Rstudio versions.

# Rich in Confidence? Testing the Dunning-Kruger Effect in U.S. Household Finance
# Data: 2025 Survey of Consumer Finances 

# Do note that the SCF oversamples wealthier households and uses five multiple
# imputations to fill in missing answers. All main estimates below are weighted
# and pooled across all five versions so they accurately represent U.S. households.


library(tidyverse)
library(scf)

# Load the data

scf_data <- scf_load(2025)

# variables:
# - fin_know: self-rated personal finance knowledge (0-10 scale; raw -1 means 0)
# - nw_tier:  household net worth (assets - debts) grouped into 5 percentile tiers
# - ed:       highest education level of the household head
# - age:      age of the household head in years (top-coded at 95 in public data)
# - hccbal:   1 = carries a revolving credit card balance, 0 = does not

scf_data <- scf_update(
  scf_data,
  fin_know = ifelse(x7556 == -1, 0, x7556),
  nw_tier = factor(
    nwcat,
    levels = 1:5,
    labels = c("<25th", "25th-49th", "50th-74th", "75th-89th", "90th-100th")
  ),
  ed = factor(
    edcl,
    levels = 1:4,
    labels = c("No HS", "HS", "Some college", "College")
  )
)

scf_data


# Descriptive Stats 

# Weighted national mean and group means by net worth tier.
# Using scf_mean() instead of a plain average so millionaires aren't over-represented.
overall_know <- scf_mean(scf_data, ~fin_know)
know_by_nw   <- scf_mean(scf_data, ~fin_know, by = ~nw_tier)

overall_know
know_by_nw

# Visualize mean self-rated financial knowledge across net worth tiers
p <- scf_plot_cbar(
  scf_data, ~fin_know, ~nw_tier,
  title = "Self-Rated Financial Knowledge by Net Worth Tier",
  xlab  = "Household Net Worth Percentile",
  ylab  = "Mean Score (0–10 Scale)"
)
p$layers[[1]]$aes_params$fill <- "#096386"

p_final <- p +
  coord_cartesian(ylim = c(0, 10)) +
  theme_minimal(base_size = 13) +
  theme(
    plot.background    = element_rect(fill = "#F7F6E8", color = NA),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(color = "#DCDAC0"),
    plot.title         = element_text(face = "bold", color = "#0C084C"),
    axis.title         = element_text(color = "#525B6C", size = 11),
    axis.text          = element_text(color = "#1B1F2A")
  )

print(p_final)


# Weighted OLS Regression 

# Wealthier households rate themselves higher (which doesn't support the meme
# version of Dunning-Kruger, but let's see if the gap holds once we control for
# education, age, and carrying a credit card balance).
m1 <- scf_ols(scf_data, fin_know ~ nw_tier + ed + age + hccbal)

scf_regtable(m1, output = "markdown", model.names = "Financial Knowledge (0–10)")

# Sample scenario: predicted scores across all 5 net worth tiers for a
# 50-year-old, college-educated household with no revolving credit card balance
new_hh <- data.frame(
  nw_tier = factor(
    c("<25th", "25th-49th", "50th-74th", "75th-89th", "90th-100th"),
    levels = c("<25th", "25th-49th", "50th-74th", "75th-89th", "90th-100th")
  ),
  ed = factor("College", levels = c("No HS", "HS", "Some college", "College")),
  age = 50,
  hccbal = 0
)

predict(m1, newdata = new_hh)


# Model Checks 

# Extract Imputation 1 as a regular data frame and refit with plain lm()
# to run standard regression diagnostics
imp1 <- scf_data$mi_design[[1]]$variables
c1   <- lm(fin_know ~ nw_tier + ed + age + hccbal, data = imp1)

# Check 1: Linearity and equal spread (Residuals vs. Fitted)
# Mostly flat red trend line along zero -> linear model fits well
plot(c1, which = 1)

# Check 2: Influential cases (Cook's distance, cutoff = 4/n)
# Flags 261 households (mostly wealthy households rating themselves near 0),
# but max Cook's distance is tiny (~0.006), so we keep the main model as is
imp1$cook <- cooks.distance(c1)
sum(imp1$cook > 4 / nrow(imp1))
max(imp1$cook)
