source("code/presentation/common.R")
annual <- read.csv(file.path(table_dir, "annual_solar_coverage.csv"))
balance <- read.csv(file.path(table_dir, "panel_balance.csv"))
pdf_open <- function(name, width = 10, height = 4.1) {
  pdf(file.path(figure_dir, name), width = width, height = height,
      family = "Helvetica", pointsize = 14, useDingbats = FALSE)
  par(mar = c(3.5, 4.4, 1.8, .8), mgp = c(2.7, .7, 0),
      col.axis = "#333333", col.lab = "#333333", las = 1, bty = "l", tcl = -.25)
}
line_panel <- function(full, balanced, ylab, title) {
  plot(annual$year, full, type = "n", xlab = "", ylab = ylab,
       ylim = range(c(0, full, balanced)), xaxt = "n", main = title, col.main = navy)
  axis(1, at = c(2010, 2013, 2016, 2019, 2023))
  abline(h = axTicks(2), col = "#E5E7EB", lwd = .6)
  lines(annual$year, full, col = navy, lwd = 2, type = "o", pch = 16, cex = .55)
  lines(annual$year, balanced, col = muted, lwd = 1.7, lty = 2)
}
pdf_open("solar_trends.pdf")
par(mfrow = c(1, 2))
line_panel(annual$installations / 1000, annual$balanced_installations / 1000,
           "Installations (thousands)", "Annual installation counts")
legend("topleft", c("All observed county-years", "Counties present in all 14 years"),
       col = c(navy, muted), lty = c(1, 2), lwd = c(2, 1.7), bty = "n", cex = .85)
line_panel(annual$capacity_mw, annual$balanced_capacity_mw,
           "Capacity added (MW DC)", "Annual capacity additions")
dev.off()

pdf_open("sample_coverage.pdf", height = 4)
par(mfrow = c(1, 2))
plot(annual$year, annual$counties, type = "o", col = navy, pch = 16, lwd = 2,
     xlab = "Year", ylab = "Observed counties", ylim = c(0, max(annual$counties) * 1.1),
     main = "Coverage changes over time", col.main = navy)
barplot(balance$counties, names.arg = balance$years_observed, col = navy, border = NA, las = 2, cex.names = .85,
        xlab = "Years observed (out of 14)", ylab = "Counties", main = "An unbalanced panel", col.main = navy)
dev.off()

states <- read.csv(file.path(table_dir, "state_coverage.csv"))
states <- states[order(states$installations, decreasing = TRUE), ]
pdf_open("state_installations.pdf", width = 9, height = 4)
barplot(states$installation_share_pct, names.arg = states$state, col = navy, border = NA,
        ylab = "Share of recorded installations (%)", xlab = "State / DC", cex.names = .8, las = 2)
dev.off()

# A common scale within each exposure panel; different units across panels.
r <- read.csv(file.path(table_dir, "solar_coefficients_display.csv"))
pdf_open("coefficient_comparison.pdf", width = 10, height = 4.4)
par(mfrow = c(1, 2), mar = c(3.6, 6, 2, .8))
for (x in c("installations", "total_capacity_mw")) {
  d <- r[r$solar == x & r$group != "placebo", ]
  d$position <- match(d$outcome, rev(names(outcome_labels)[1:3]))
  xr <- range(c(0, d$display_conf_low, d$display_conf_high))
  plot(NA, xlim = xr, ylim = c(.5, 3.7), yaxt = "n", ylab = "",
       xlab = if (x == "installations") "Jobs per 100 installations" else "Jobs per MW added",
       main = if (x == "installations") "Installation counts" else "Capacity additions", col.main = navy)
  axis(2, at = 1:3, labels = rev(c("Total", "Construction", "Electrical")), las = 1)
  abline(v = 0, col = "#9CA3AF", lty = 2)
  for (g in c("baseline", "population")) {
    s <- d[d$group == g, ]; y <- s$position + if (g == "baseline") .10 else -.10
    color <- if (g == "baseline") muted else navy
    segments(s$display_conf_low, y, s$display_conf_high, y, col = color, lwd = 1.6)
    points(s$display_estimate, y, pch = if (g == "baseline") 1 else 16, col = color)
  }
  legend("topright", c("Baseline", "Population control"), col = c(muted, navy),
         pch = c(1, 16), bty = "n", cex = .8)
}
dev.off()
