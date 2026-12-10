library(gt)
library(tibble)

effect_sizes_df <- tibble(
  outcome = c(
    "**Continuous, Normal**",
    "**Continuous, Non-Normal**",
    "**Categorical (Binary)**",
    "**Association (Bivariate)**"
  ),
  overall = c(
    "Population Mean<br>$\\mu$",
    "Population Median<br>$\\eta$",
    "Population Proportion<br>$\\pi$",
    "Population Correlation<br>$\\rho$"
  ),
  simple = c(
    "Difference of Means<br>$\\Delta\\mu = \\mu_{\\text{exp}} - \\mu_{\\text{ctrl}}$",
    "Difference of Medians<br>$\\Delta\\eta = \\eta_{\\text{exp}} - \\eta_{\\text{ctrl}}$",
    "Difference of Proportions<br>$\\Delta\\pi = \\pi_{\\text{exp}} - \\pi_{\\text{ctrl}}$",
    "Difference of Correlations<br>$\\Delta\\rho = \\rho_{\\text{exp}} - \\rho_{\\text{ctrl}}$"
  ),
  interaction = c(
    "Difference of Mean Differences<br>$(\\mu_{\\text{exp,A}} - \\mu_{\\text{ctrl,A}}) - (\\mu_{\\text{exp,B}} - \\mu_{\\text{ctrl,B}})$",
    "Difference of Median Differences<br>$(\\eta_{\\text{exp,A}} - \\eta_{\\text{ctrl,A}}) - (\\eta_{\\text{exp,B}} - \\eta_{\\text{ctrl,B}})$",
    "Difference of Proportion Differences<br>$(\\pi_{\\text{exp,A}} - \\pi_{\\text{ctrl,A}}) - (\\pi_{\\text{exp,B}} - \\pi_{\\text{ctrl,B}})$",
    "Difference of Correlation Differences<br>$(\\rho_{\\text{exp,A}} - \\rho_{\\text{ctrl,A}}) - (\\rho_{\\text{exp,B}} - \\rho_{\\text{ctrl,B}})$"
  )
)

es_table <- effect_sizes_df |>
  gt() |>
  tab_header(
    title = md("**Population Effect Sizes Across Common Research Designs**"),
  ) |>
  cols_label(
    outcome     = md("**Outcome / Question**"),
    overall     = md("**Overall**<br>*(Single Parameter)*"),
    simple      = md("**Compare Two Groups**<br>*(Simple Effect)*"),
    interaction = md("**Compare Two Effects**<br>*(Interaction / Moderation)*")
  ) |>
  fmt_markdown(columns = everything()) |>
  cols_align(align = "left", columns = outcome) |>
  cols_align(align = "center", columns = c(overall, simple, interaction)) |>
  cols_width(
    outcome     ~ px(210),
    overall     ~ px(190),
    simple      ~ px(250),
    interaction ~ px(340)
  ) |>
  # Color-code columns by design complexity
  tab_style(
    style = list(
      cell_fill(color = "#F8FAFC"),
      cell_text(color = "#1E293B")
    ),
    locations = cells_body(columns = outcome)
  ) |>
  tab_style(
    style = cell_fill(color = "#EFF6FF"), # Soft slate-blue: Single parameter
    locations = cells_body(columns = overall)
  ) |>
  tab_style(
    style = cell_fill(color = "#ECFDF5"), # Soft teal: 1st-order difference
    locations = cells_body(columns = simple)
  ) |>
  tab_style(
    style = cell_fill(color = "#FFFBEB"), # Soft amber: 2nd-order difference
    locations = cells_body(columns = interaction)
  ) |>
  # Matching header accents
  tab_style(
    style = list(cell_fill(color = "#DBEAFE"), cell_text(color = "#1E3A8A")),
    locations = cells_column_labels(columns = overall)
  ) |>
  tab_style(
    style = list(cell_fill(color = "#D1FAE5"), cell_text(color = "#065F46")),
    locations = cells_column_labels(columns = simple)
  ) |>
  tab_style(
    style = list(cell_fill(color = "#FEF3C7"), cell_text(color = "#92400E")),
    locations = cells_column_labels(columns = interaction)
  ) |>
  tab_source_note(
    source_note = md(
      "*Notation:* $\\mu$ = population mean; $\\eta$ = population median; $\\pi$ = population proportion; $\\rho$ = population Pearson correlation. Subscripts $\\text{A}$ and $\\text{B}$ denote levels of a second factor or moderator."
    )
  ) |>
  tab_options(
    table.font.size = px(17), # Bump to px(22) for Revealjs widescreen slides
    heading.title.font.size = px(21),
    heading.subtitle.font.size = px(15),
    data_row.padding = px(12),
    column_labels.padding = px(10),
    table.border.top.color = "#CBD5E1",
    table.border.bottom.color = "#CBD5E1",
    table_body.hlines.color = "#E2E8F0"
  )

es_table

# Optional: Export high-res PNG for PowerPoint / Keynote / Google Slides
gtsave(es_table, "estimation_effect_sizes_table.png", vwidth = 1050, expand = 15)
