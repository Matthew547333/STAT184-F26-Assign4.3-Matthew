# Armed Forces Frequency Tables ----
# Goal: Two frequency tables (males, females) of US Armed Forces active duty
# personnel. Rows = ranks, columns = branches. Each cell = count (percent of
# that table's grand total). Each table has a total row and a total column.

# Load packages ----
library(tidyverse)
library(janitor)
library(knitr)
library(kableExtra)

# Load Armed Forces data ----
armedForces <- read_csv("ArmedForcesRanks_1.csv")

# Load data frame from Assignment 2.3 (each case = one soldier) ----
soldiers <- SoldierData

# Split into two data frames by sex ----
# (check that your labels are exactly "Male" and "Female")
maleSoldiers <- soldiers %>%
  filter(Gender == "Male")

femaleSoldiers <- soldiers %>%
  filter(Gender == "Female")

# Function to build one frequency table (used for both sexes) ----
makeFreqTable <- function(data) {
  data %>%
    tabyl(Rank, Branch) %>%
    adorn_totals(where = c("row", "col")) %>%
    adorn_percentages(denominator = "all") %>%
    adorn_pct_formatting(digits = 2) %>%
    adorn_ns(position = "front") %>%
    adorn_title(
      placement = "combined",
      row_name = "Rank",
      col_name = "Branch"
    )
}

maleTable <- makeFreqTable(maleSoldiers)
femaleTable <- makeFreqTable(femaleSoldiers)

# Function to display a table with kable ----
showTable <- function(freqTable, captionText) {
  freqTable %>%
    kable(
      caption = captionText,
      align = c("l", rep("r", ncol(freqTable) - 1))
    ) %>%
    kable_styling(
      bootstrap_options = c("striped", "condensed"),
      font_size = 12,
      full_width = FALSE
    ) %>%
    row_spec(nrow(freqTable), bold = TRUE) %>%  # Total row
    column_spec(ncol(freqTable), bold = TRUE)   # Total column
}
showTable(maleTable, "Male US Armed Forces Active Duty Personnel by Rank and Branch, n (%)")
showTable(femaleTable, "Female US Armed Forces Active Duty Personnel by Rank and Branch, n (%)")

#DIAMONDS

#make the data frame for the diamonds summary statistics
library(ggplot2)
View(diamonds)

DiamondStats <- diamonds %>%
  group_by(color) %>%
  summarize(
    count = n(),
    across(c(price), list( 
      mean = ~paste0("$",round(mean(.x),digits=2)), 
      min = ~paste0("$",round(min(.x),digits=2)), 
      median = ~paste0("$",round(median(.x),digits=2)), 
      max = ~paste0("$",round(max(.x),digits=2)), 
      sd = ~paste0("$",round(sd(.x),digits=2))
    )),
    "20th percentile" = paste0("$",quantile(price, probs = 0.2)), #quintile for 20% 40% etc. not quartile
    "40th percentile" = paste0("$",quantile(price, probs = 0.4)),
    "60th percentile" = paste0("$",quantile(price, probs = 0.6)),
    "80th percentile" = paste0("$",quantile(price, probs = 0.8)),
  )

#function to display Diamonds stats table
DiamondStats %>%
  kable(
    caption = "Diamond Price Statistics by Color",
    digits = 2,
    align = c("l", rep("r", ncol(DiamondStats) - 1))
  ) %>%
  kable_styling(
    bootstrap_options = c("striped", "condensed"),
    font_size = 12,
    full_width = FALSE
  )
##PENGUINS

#Load packages
library(tidyverse)
library(janitor)
library(knitr)
library(kableExtra)


# --- Collect ---
data("penguins")

# --- Prepare ---
adelieData <- penguins %>%
  clean_names() %>%                              # standardize column names (already snake_case)
  filter(species == "Adelie") %>%                 # subset to Adelie penguins
  drop_na(bill_len, bill_dep,          # remove incomplete cases
          flipper_len, body_mass,
          sex, island)


# --- Interpret ---
penguinModel <- lm(
  formula = body_mass ~ bill_len + bill_dep + flipper_len + sex + island,
  data = adelieData
)

summary(penguinModel)

coef_table <- as.data.frame(summary(penguinModel)$coefficients)

# Format and display as a table
coef_table %>%
  rownames_to_column(var = "Term") %>%
  mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
  kable(
    col.names = c("Term", "Estimate", "Std. Error", "t value", "p value"),
    caption = "Linear Regression Coefficients: Predicting Body Mass in Adelie Penguins"
  ) %>%
  kable_styling(full_width = FALSE, bootstrap_options = c("striped", "hover"))
