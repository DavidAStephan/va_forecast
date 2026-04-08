setwd("c:/Users/david/va_forecast")
shock <- read.csv("outputs/oil_shock_ghosh.csv", stringsAsFactors=FALSE)

# --- Petroleum exposure table ---
top <- shock[order(shock$petrol_import_exp, decreasing=TRUE), ]
top <- top[top$petrol_import_exp >= 200, ]
lines <- c("| Industry | Import exp ($m) | Share |",
           "|:---------|---------------:|------:|")
total <- 55739
for (i in seq_len(nrow(top))) {
  lines <- c(lines, sprintf("| %s | %s | %.1f%% |",
    substr(top$industry_name[i], 1, 50),
    formatC(top$petrol_import_exp[i], format="d", big.mark=","),
    top$petrol_import_exp[i] / total * 100))
}
writeLines(lines, "table_petrol.md")
cat("table_petrol.md written\n")

# --- GVA impact table ---
aff <- shock[shock$delta_gva < -50, ]
aff <- aff[order(aff$delta_gva), ]
lines2 <- c("| Industry | Base GVA ($m) | Δ GVA ($m) | % change |",
            "|:---------|-------------:|-----------:|---------:|")
for (i in seq_len(nrow(aff))) {
  lines2 <- c(lines2, sprintf("| %s | %s | %s | %.2f%% |",
    substr(aff$industry_name[i], 1, 48),
    formatC(aff$gva_base[i],  format="d", big.mark=","),
    formatC(aff$delta_gva[i], format="d", big.mark=","),
    aff$delta_gva_pct[i]))
}
writeLines(lines2, "table_gva.md")
cat("table_gva.md written\n")
cat("Done\n")
