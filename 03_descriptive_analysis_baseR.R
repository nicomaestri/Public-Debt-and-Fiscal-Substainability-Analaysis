# ============================================================
# US VS EURO AREA - DESCRIPTIVE ANALYSIS
# Source: European Commission, AMECO, Autumn 2026
# Run after the existing AMECO data-preparation script.
# No additional packages beyond tidyverse are required.
# ============================================================

library(tidyverse)
variables <- c(
  debt            = "1.0.319.0.UDGG",
  primary_balance = "1.0.319.0.UBLGIE",
  budget_balance  = "1.0.319.0.UBLGE",
  interest_exp    = "1.0.319.0.UYIGE",
  implicit_rate   = "1.0.0.0.AYIGD",
  nominal_gdp     = "1.0.0.0.UVGD",
  snowball        = "1.0.0.0.ADGGI",
  bond_yield      = "1.1.0.0.ILN"
)
stopifnot(exists("ameco"), exists("variables"))

# 1. Official aggregates, fixed geographical composition (EA20)
# Extract from ameco, not from panel (which excludes aggregates).
vars_desc <- variables[c("debt", "primary_balance", "budget_balance",
                         "interest_exp", "implicit_rate", "nominal_gdp",
                         "snowball", "bond_yield")]
stopifnot(!anyNA(vars_desc))

raw_desc <- ameco %>%
  filter(country_code %in% c("USA", "EA20"),
         series_code %in% vars_desc) %>%
  mutate(variable = names(vars_desc)[match(series_code, vars_desc)]) %>%
  select(country_code, variable, matches("^[0-9]{4}$"))

stopifnot(!anyDuplicated(raw_desc[c("country_code", "variable")]),
          nrow(raw_desc) == 2L * length(vars_desc))

desc <- raw_desc %>%
  pivot_longer(matches("^[0-9]{4}$"), names_to = "year",
               values_to = "value") %>%
  mutate(year = as.integer(year), value = as.numeric(value)) %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(
    nominal_growth = 100 * (nominal_gdp / lag(nominal_gdp) - 1),
    r_g = implicit_rate - nominal_growth,
    delta_debt = debt - lag(debt),
    stabilizing_pb = r_g / (100 + nominal_growth) * lag(debt),
    fiscal_gap = stabilizing_pb - primary_balance,
    stock_flow_adjustment = delta_debt - fiscal_gap
  ) %>%
  ungroup() %>%
  filter(between(year, 1999, 2025))

# 2. ECB-inspired Base R graphics
# No additional plotting packages; standard sans-serif lettering.
fig_dir <- "figures_ECB"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# ECB-inspired colour palette
ECB_BLUE   <- "#003299"
ECB_YELLOW <- "#FFB400"
ECB_RED    <- "#FF4B00"
ECB_GREY   <- "#999999"

pal <- c(USA = ECB_YELLOW, EA20 = ECB_BLUE)
line_type <- c(USA = 1, EA20 = 1)
region_names <- c(USA = "United States", EA20 = "Euro area (EA20)")
year_ticks <- seq(2000, 2025, by = 5)

# Reserve a little extra vertical space for the internal legend.
plot_limits <- function(values, headroom = 0.18) {
  limits <- range(values[is.finite(values)])
  stopifnot(all(is.finite(limits)))
  span <- diff(limits)
  if (span == 0) span <- max(abs(limits), 1)
  c(limits[1] - 0.03 * span, limits[2] + headroom * span)
}

# Standard Base R font and axes, with a complete plot box.
plot_style <- function(mar = c(4.2, 4.5, 1.1, 1.1)) {
  par(mar = mar, family = "sans", bty = "o", las = 1,
      mgp = c(2.7, 0.8, 0), tcl = -0.35,
      cex.axis = 0.9, cex.lab = 1, bg = "white")
}

# Vector PDF: use the same sans-serif font on export as in RStudio.
export_pdf <- function(filename, draw, width = 7, height = 4.6) {
  pdf(file.path(fig_dir, filename), width = width, height = height,
      family = "Helvetica", useDingbats = FALSE, paper = "special")
  on.exit(dev.off(), add = TRUE)
  draw()
  invisible(NULL)
}

# Single figure with two official aggregate series.
plot_pair <- function(var, ylab, zero = FALSE) {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  par(mfrow = c(1, 1))
  plot_style()
  
  usa <- desc[desc$country_code == "USA", ]
  ea <- desc[desc$country_code == "EA20", ]
  yrange <- plot_limits(c(desc[[var]], if (zero) 0), 0.20)
  
  plot(usa$year, usa[[var]], type = "n",
       xlim = range(desc$year), ylim = yrange,
       xlab = "Year", ylab = ylab, main = "", xaxt = "n")
  axis(1, at = year_ticks)
  if (zero) abline(h = 0, col = "grey65", lty = 2, lwd = 0.8)
  lines(usa$year, usa[[var]], col = pal["USA"],
        lty = line_type["USA"], lwd = 2.2)
  lines(ea$year, ea[[var]], col = pal["EA20"],
        lty = line_type["EA20"], lwd = 2.2)
  box(lwd = 0.8)
  
  # Internal, frameless legend (no box or background).
  legend("topleft", legend = unname(region_names),
         col = unname(pal), lty = unname(line_type),
         lwd = 2.2, bty = "n", cex = 0.9,
         horiz = TRUE, inset = 0.015, seg.len = 2)
}

# 3. Core comparative figures (no titles; captions belong in LaTeX)
export_pdf("01_debt_gdp.pdf", function() plot_pair("debt", "Gross public debt (% of GDP)"))
export_pdf("02_primary_balance.pdf", function() plot_pair("primary_balance", "Primary balance (% of GDP)", TRUE))
export_pdf("03_budget_balance.pdf", function() plot_pair("budget_balance", "Overall balance (% of GDP)", TRUE))
export_pdf("04_interest_expenditure.pdf", function() plot_pair("interest_exp", "Interest expenditure (% of GDP)"))
export_pdf("05_interest_growth_differential.pdf", function() plot_pair("r_g", "Interest-growth differential (pp)", TRUE))
export_pdf("06_fiscal_sustainability_gap.pdf", function() plot_pair("fiscal_gap", "Fiscal sustainability gap (% of GDP)", TRUE))
export_pdf("07_bond_yield.pdf", function() plot_pair("bond_yield", "Long-term government bond yield (%)", TRUE))

# 4. Debt dynamics: compare r and g directly, same axes in both panels.
plot_rg <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  par(mfrow = c(1, 2))
  plot_style(c(4.2, 4.2, 2.5, 1.1))
  yrange <- plot_limits(c(desc$implicit_rate, desc$nominal_growth, 0), 0.33)
  for (id in names(pal)) {
    a <- desc[desc$country_code == id, ]
    plot(a$year, a$implicit_rate, type = "n", ylim = yrange,
         xlim = range(desc$year), xlab = "Year", ylab = "Percent",
         main = region_names[id], xaxt = "n", cex.main = 1)
    axis(1, at = c(2000, 2010, 2020, 2025))
    abline(h = 0, col = "grey65", lty = 2, lwd = 0.8)
    lines(a$year, a$implicit_rate, col = ECB_BLUE, lwd = 2.2)
    lines(a$year, a$nominal_growth, col = ECB_YELLOW, lwd = 2.2)
    box(lwd = 0.8)
    legend("topleft", c("Implicit interest rate (r)", "Nominal GDP growth (g)"),
           col = c(ECB_BLUE, ECB_YELLOW), lty = 1, lwd = 2.2,
           bty = "n", cex = 0.83, inset = 0.015, seg.len = 2)
  }
}
export_pdf("08_interest_rate_and_growth.pdf", plot_rg, width = 9.5, height = 4.8)

# 5. Debt decomposition: stacked positive and negative contributions.
# Delta debt = snowball effect - primary balance + residual SFA.
# All components and the observed change are in percentage points of GDP.
plot_decomposition <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  par(mfrow = c(1, 2))
  plot_style(c(4.2, 4.3, 2.5, 1.1))
  components <- cbind(desc$stabilizing_pb, -desc$primary_balance,
                      desc$stock_flow_adjustment)
  yrange <- plot_limits(c(rowSums(pmin(components, 0)),
                          rowSums(pmax(components, 0)), desc$delta_debt, 0), 0.48)
  fills <- c(ECB_BLUE, ECB_YELLOW, ECB_GREY)
  for (id in names(pal)) {
    a <- desc[desc$country_code == id, ]
    mat <- cbind(a$stabilizing_pb, -a$primary_balance,
                 a$stock_flow_adjustment)
    plot(NA_real_, NA_real_, xlim = c(1998.5, 2025.5), ylim = yrange,
         xlab = "Year", ylab = "Percentage points of GDP",
         main = region_names[id], xaxt = "n", cex.main = 1)
    axis(1, at = c(2000, 2010, 2020, 2025))
    for (i in seq_len(nrow(a))) {
      if (any(!is.finite(mat[i, ]))) next
      pos <- neg <- 0
      for (j in seq_len(ncol(mat))) {
        v <- mat[i, j]
        base <- if (v >= 0) pos else neg
        rect(a$year[i] - 0.34, min(base, base + v),
             a$year[i] + 0.34, max(base, base + v),
             col = fills[j], border = NA)
        if (v >= 0) pos <- pos + v else neg <- neg + v
      }
    }
    abline(h = 0, col = "grey40", lwd = 0.7)
    lines(a$year, a$delta_debt, col = "black", lwd = 1.5,
          type = "o", pch = 16, cex = 0.45)
    box(lwd = 0.8)
    legend("topleft", legend = c("Snowball effect", "Primary deficit",
                                 "Stock-flow adjustment (residual)", "Change in debt/GDP"),
           col = c(fills, "black"), pch = c(15, 15, 15, 16),
           lty = c(0, 0, 0, 1), lwd = 1.5,
           pt.cex = c(1.3, 1.3, 1.3, 0.65),
           bty = "n", cex = 0.78, inset = 0.015, seg.len = 2)
  }
}
export_pdf("09_debt_dynamics_decomposition.pdf", plot_decomposition,
           width = 10, height = 5.4)

# 6. Selected-year comparison for discussion / paper tables
comparison <- desc %>%
  filter(year %in% c(1999, 2007, 2019, 2020, 2025)) %>%
  select(country_code, year, debt, primary_balance, budget_balance,
         interest_exp, implicit_rate, nominal_growth, r_g, fiscal_gap)
print(as.data.frame(comparison), digits = 4, row.names = FALSE)

# Accounting check against AMECO's published snowball effect
print(desc %>% group_by(country_code) %>%
        summarise(max_snowball_error = max(abs(stabilizing_pb - snowball),
                                           na.rm = TRUE), .groups = "drop"))

export_pdf("11_implicit_interest_rate.pdf", function() plot_pair("implicit_rate", "Implicit interest rate (%)"))
export_pdf("12_nominal_gdp_growth.pdf", function() plot_pair("nominal_growth", "Nominal GDP growth (%)", TRUE))

# 7. Comparative macroeconomic dashboard (3 x 3)
# No panel titles: each vertical axis identifies its indicator.
# Identical colour mapping in every panel; frameless internal legends.
plot_overview <- function() {
  old <- par(no.readonly = TRUE)
  on.exit(par(old), add = TRUE)
  par(mfrow = c(3, 3), mar = c(2.7, 3.9, 0.7, 0.7),
      oma = c(1.2, 0, 0, 0), family = "sans", bty = "o",
      las = 1, mgp = c(2.35, 0.65, 0), tcl = -0.3,
      cex = 0.9, cex.axis = 0.85, cex.lab = 0.88, bg = "white")
  
  indicators <- c(
    debt = "Public debt (% of GDP)",
    primary_balance = "Primary balance (% of GDP)",
    budget_balance = "Overall balance (% of GDP)",
    interest_exp = "Interest expenditure (% of GDP)",
    implicit_rate = "Implicit interest rate (%)",
    nominal_growth = "Nominal GDP growth (%)",
    r_g = "Interest-growth differential (pp)",
    bond_yield = "Long-term bond yield (%)",
    fiscal_gap = "Fiscal gap (% of GDP)"
  )
  zero_vars <- c("primary_balance", "budget_balance", "nominal_growth",
                 "r_g", "bond_yield", "fiscal_gap")
  
  usa <- desc[desc$country_code == "USA", ]
  ea  <- desc[desc$country_code == "EA20", ]
  
  for (v in names(indicators)) {
    zero <- v %in% zero_vars
    yrange <- plot_limits(c(desc[[v]], if (zero) 0), headroom = 0.27)
    plot(NA_real_, NA_real_, type = "n",
         xlim = range(desc$year), ylim = yrange,
         xlab = "", ylab = unname(indicators[v]),
         xaxt = "n", main = "")
    axis(1, at = c(2000, 2010, 2020, 2025))
    if (zero) abline(h = 0, col = "grey65", lty = 2, lwd = 0.8)
    lines(usa$year, usa[[v]], col = pal["USA"], lwd = 1.8)
    lines(ea$year, ea[[v]], col = pal["EA20"], lwd = 1.8)
    box(lwd = 0.8)
    legend("topleft", legend = c("US", "EA20"),
           col = unname(pal[c("USA", "EA20")]), lty = 1, lwd = 1.8,
           horiz = TRUE, bty = "n", cex = 0.8, inset = 0.015,
           seg.len = 1.6)
  }
  mtext("Year", side = 1, outer = TRUE, line = 0, cex = 0.85)
}

export_pdf("10_macroeconomic_overview.pdf", plot_overview,
           width = 10, height = 8.5)

# 8. Display only the three consolidated figures in RStudio.
# Individual PDFs are still saved for optional use in the paper.
show_plots <- TRUE
if (interactive() && show_plots) {
  plot_overview()
  plot_rg()
  plot_decomposition()
}
message("Figures saved to: ", fig_dir)
# ============================================================
# EA20 - NATIONAL CONTRIBUTIONS TO FISCAL AGGREGATES
# Source: European Commission, AMECO, Autumn 2026
# Run after 03_descriptive_analysis_ECB_grid.R
# ============================================================

library(tidyverse)
stopifnot(exists("ameco"), exists("desc"))

# Fixed EA20 composition (2025). Largest economies first.
ea20 <- c(DEU="Germany", FRA="France", ITA="Italy", ESP="Spain",
          NLD="Netherlands", BEL="Belgium", AUT="Austria", IRL="Ireland",
          FIN="Finland", PRT="Portugal", GRC="Greece", SVK="Slovakia",
          HRV="Croatia", LTU="Lithuania", SVN="Slovenia", LVA="Latvia",
          EST="Estonia", CYP="Cyprus", LUX="Luxembourg", MLT="Malta")

# All national amounts must be expressed in the same currency: EUR/ECU.
# Do NOT sum ratios to national GDP or amounts in national currencies.
vars_eur <- c(gdp_eur="1.0.99.0.UVGD", debt="1.0.99.0.UDGG",
              primary_balance="1.0.99.0.UBLGIE",
              budget_balance="1.0.99.0.UBLGE", interest_exp="1.0.99.0.UYIGE")

raw_eur <- ameco %>%
  filter(country_code %in% c(names(ea20), "EA20"), series_code %in% vars_eur) %>%
  mutate(variable = names(vars_eur)[match(series_code, vars_eur)]) %>%
  select(country_code, variable, matches("^[0-9]{4}$"))
stopifnot(!anyDuplicated(raw_eur[c("country_code", "variable")]),
          nrow(raw_eur) == 21L * length(vars_eur))

amounts <- raw_eur %>%
  pivot_longer(matches("^[0-9]{4}$"), names_to="year", values_to="value") %>%
  mutate(year=as.integer(year), value=as.numeric(value)) %>%
  filter(between(year, 1999, 2025)) %>%
  pivot_wider(names_from=variable, values_from=value)
stopifnot(all(is.finite(as.matrix(amounts[names(vars_eur)]))))

ea_gdp <- amounts %>% filter(country_code=="EA20") %>%
  select(year, ea_gdp=gdp_eur)
stopifnot(all(ea_gdp$ea_gdp > 0))

fiscal_vars <- setdiff(names(vars_eur), "gdp_eur")
contributions <- amounts %>% filter(country_code != "EA20") %>%
  left_join(ea_gdp, by="year") %>%
  mutate(across(all_of(fiscal_vars), ~100 * .x / ea_gdp)) %>%
  select(country_code, year, all_of(fiscal_vars))

# Check against published EA20 ratios, not a simple country average.
benchmark <- desc %>% filter(country_code=="EA20") %>% arrange(year)
checks <- sapply(fiscal_vars, function(v) {
  sums <- contributions %>% group_by(year) %>% summarise(total=sum(.data[[v]]), .groups="drop")
  max(abs(sums$total - benchmark[[v]][match(sums$year, benchmark$year)]))
})
print(checks)
stopifnot(all(is.finite(checks)), all(checks < 1e-3))

# ECB-inspired country colours, anchored in the palette used in Figure 1.
# Additional shades distinguish all 20 countries; fixed across all panels.
country_cols <- c(
  DEU = "#003299", FRA = "#FFB400", ITA = "#FF4B00", ESP = "#009CDA",
  NLD = "#007A78", BEL = "#8757A1", AUT = "#999999", IRL = "#7F9F35",
  FIN = "#80B9E3", PRT = "#B47B00", GRC = "#4B65A5", SVK = "#DF8C69",
  HRV = "#58AFA4", LTU = "#A6C947", SVN = "#B7A2CE", LVA = "#E5CF80",
  EST = "#A9C7DC", CYP = "#AD6559", LUX = "#6F818C", MLT = "#D5D5D5"
)
col_ea <- "#003299"
stopifnot(identical(names(country_cols), names(ea20)))

# Both positive and negative contributions are stacked from zero.
# The optional EA20 line is the NET sum, not the positive stack.
plot_stacked <- function(var, title, show_ea=TRUE) {
  years <- sort(unique(contributions$year))
  mat <- sapply(names(ea20), function(id) {
    a <- contributions[contributions$country_code==id, ]
    a[[var]][match(years, a$year)]
  })
  ea <- benchmark[[var]][match(years, benchmark$year)]
  lim <- range(c(rowSums(pmin(mat,0)), rowSums(pmax(mat,0)),
                 if(show_ea) ea, 0), finite=TRUE)
  plot(NA_real_, NA_real_, xlim=range(years)+c(-0.5,0.5), ylim=lim,
       xlab="", ylab="% of GDP", main=title, xaxt="n", bty="o")
  axis(1, at=c(2000,2005,2010,2015,2020,2025))
  for (i in seq_along(years)) {
    pos <- neg <- 0
    for (j in seq_along(ea20)) {
      v <- mat[i,j]
      base <- if(v>=0) pos else neg
      rect(years[i]-.41, min(base,base+v), years[i]+.41, max(base,base+v),
           col=country_cols[j], border=NA)
      if(v>=0) pos <- pos+v else neg <- neg+v
    }
  }
  abline(h=0, col="grey50", lwd=.7)
  if(show_ea) {
    lines(years, ea, col="white", lwd=3.5)
    lines(years, ea, col=col_ea, lwd=2.1)
  }
  box()
}

# Four panels and a single shared legend, without a frame.
plot_ea_contributions <- function(show_ea=TRUE) {
  old <- par(no.readonly=TRUE)
  on.exit({layout(1); par(old)}, add=TRUE)
  layout(matrix(c(1,2,3,4,5,5), ncol=2, byrow=TRUE), heights=c(1,1,.34))
  par(family="sans", bg="white", mar=c(2.7,4.0,2.3,1),
      mgp=c(2.4,.7,0), bty="o", cex.axis=.85, cex.main=1)
  plot_stacked("debt", "Gross public debt", show_ea)
  plot_stacked("primary_balance", "Primary balance", show_ea)
  plot_stacked("budget_balance", "Overall budget balance", show_ea)
  plot_stacked("interest_exp", "Interest expenditure", show_ea)
  par(mar=c(0,0,0,0))
  plot.new()
  legend("center", legend=unname(ea20),
         fill=unname(country_cols), border=NA, ncol=5,
         bty="n", cex=.83, inset=.01)
}

# Export and display with the official EA20 net total.
# Country legend and panel layout remain unchanged.
if (!exists("fig_dir")) fig_dir <- "figures_ECB"
dir.create(fig_dir, recursive=TRUE, showWarnings=FALSE)
output <- file.path(fig_dir, "11_EA20_country_contributions_ECB.pdf")
pdf(output, width=10, height=8.5, family="Helvetica", useDingbats=FALSE)
plot_ea_contributions(show_ea=TRUE)
dev.off()
if(interactive()) plot_ea_contributions(show_ea=TRUE)
message("Figure saved to: ", output)


# Final output folder
share_dir <- "Final_figures"

dir.create(share_dir, recursive = TRUE, showWarnings = FALSE)

# ECB colours
ecb_col <- c(USA = "#FFB400", EA20 = "#003299")

# ============================================================
# 1. COMMON GRAPHICS FUNCTION
# ============================================================

panel_pair <- function(var, ylab, zero = FALSE) {
  
  usa <- desc[desc$country_code == "USA", ]
  ea  <- desc[desc$country_code == "EA20", ]
  
  yrange <- range(
    c(usa[[var]], ea[[var]], if (zero) 0),
    finite = TRUE
  )
  
  plot(
    usa$year, usa[[var]],
    type = "n",
    ylim = yrange,
    xlim = c(1999, 2025),
    xlab = "",
    ylab = ylab,
    main = "",
    xaxt = "n"
  )
  
  axis(1, at = c(2000, 2005, 2010, 2015, 2020, 2025))
  
  if (zero) {
    abline(h = 0, col = "grey65", lty = 3)
  }
  
  lines(
    usa$year, usa[[var]],
    col = ecb_col["USA"],
    lwd = 2
  )
  
  lines(
    ea$year, ea[[var]],
    col = ecb_col["EA20"],
    lwd = 2
  )
  
  box()
}

# Common legend
common_legend <- function() {
  
  par(mar = c(0, 0, 0, 0))
  
  plot.new()
  
  legend(
    "center",
    legend = c("United States", "Euro Area (EA20)"),
    col = unname(ecb_col),
    lty = 1,
    lwd = 2.2,
    horiz = TRUE,
    bty = "n",
    cex = 1
  )
}

# Common graphical settings
panel_style <- function() {
  
  par(
    family = "sans",
    bg = "white",
    mar = c(2.8, 4.2, 1.2, 1),
    mgp = c(2.5, 0.7, 0),
    bty = "o",
    las = 1,
    tcl = -0.3,
    cex.axis = 0.9,
    cex.lab = 0.95
  )
}

# ============================================================
# 2. FIGURE 1 - MACROECONOMIC AND FISCAL OVERVIEW
# Six charts in a 3 x 2 grid
# ============================================================

plot_overview_panel <- function() {
  
  old <- par(no.readonly = TRUE)
  on.exit({layout(1); par(old)}, add = TRUE)
  
  layout(
    matrix(
      c(1, 2,
        3, 4,
        5, 6,
        7, 7),
      ncol = 2,
      byrow = TRUE
    ),
    heights = c(1, 1, 1, 0.18)
  )
  
  panel_style()
  
  panel_pair(
    "debt",
    "Public debt (% of GDP)"
  )
  
  panel_pair(
    "primary_balance",
    "Primary balance (% of GDP)",
    TRUE
  )
  
  panel_pair(
    "budget_balance",
    "Overall balance (% of GDP)",
    TRUE
  )
  
  panel_pair(
    "interest_exp",
    "Interest expenditure (% of GDP)"
  )
  
  panel_pair(
    "implicit_rate",
    "Implicit interest rate (%)"
  )
  
  panel_pair(
    "nominal_growth",
    "Nominal GDP growth (%)",
    TRUE
  )
  
  common_legend()
}

# ============================================================
# 3. FIGURE 2 - FINANCING CONDITIONS AND SUSTAINABILITY
# Three charts in a 1 x 3 grid
# ============================================================

plot_sustainability_panel <- function() {
  
  old <- par(no.readonly = TRUE)
  on.exit({layout(1); par(old)}, add = TRUE)
  
  layout(
    matrix(
      c(1, 2, 3,
        4, 4, 4),
      ncol = 3,
      byrow = TRUE
    ),
    heights = c(1, 0.18)
  )
  
  panel_style()
  
  panel_pair(
    "r_g",
    "Interest-growth differential (pp)",
    TRUE
  )
  
  panel_pair(
    "bond_yield",
    "Government bond yield (%)",
    TRUE
  )
  
  panel_pair(
    "fiscal_gap",
    "Fiscal sustainability gap (% of GDP)",
    TRUE
  )
  
  common_legend()
}

# ============================================================
# 4. EXPORT FUNCTION
# Vector PDFs with standard sans-serif lettering
# ============================================================

save_final_figure <- function(filename, draw, width, height) {
  
  pdf(
    file.path(share_dir, filename),
    width = width,
    height = height,
    family = "Helvetica",
    useDingbats = FALSE,
    paper = "special"
  )
  
  on.exit(dev.off(), add = TRUE)
  
  draw()
  
  invisible(NULL)
}

# ============================================================
# 5. EXPORT ALL FIVE FINAL FIGURES
# ============================================================

# Figure 1: Macroeconomic and fiscal overview
save_final_figure(
  "01_macroeconomic_fiscal_overview.pdf",
  plot_overview_panel,
  width = 10,
  height = 9
)

# Figure 2: Financing conditions and sustainability
save_final_figure(
  "02_financing_and_sustainability.pdf",
  plot_sustainability_panel,
  width = 12,
  height = 4.5
)

# Figure 3: Implicit interest rate vs nominal GDP growth
save_final_figure(
  "03_interest_rate_and_growth.pdf",
  plot_rg,
  width = 10,
  height = 5
)

# Figure 4: Debt dynamics decomposition
save_final_figure(
  "04_debt_dynamics_decomposition.pdf",
  plot_decomposition,
  width = 10,
  height = 5.5
)

# Figure 5: Euro Area country contributions
save_final_figure(
  "05_EA20_country_contributions.pdf",
  function() plot_ea_contributions(show_ea = TRUE),
  width = 12,
  height = 9
)

# ============================================================
# 6. DISPLAY FINAL FIGURES IN RSTUDIO
# ============================================================

# Change to TRUE to display the figures in the Plots window
show_final_plots <- FALSE

if (interactive() && show_final_plots) {
  
  plot_overview_panel()
  
  plot_sustainability_panel()
  
  plot_rg()
  
  plot_decomposition()
  
  plot_ea_contributions(show_ea = TRUE)
}

# ============================================================
# 7. OPEN FINAL OUTPUT FOLDER
# ============================================================

print(list.files(share_dir, pattern = "\\.pdf$"))

message("Final figures saved to: ", share_dir)

shell.exec(share_dir)