# fix.pressure.units.R ---------------------------------------------------------------------------
# Some validation-site formatters (SE-Sto, FI-Hyy) store air pressure in hPa in the P_kPa column
# (~970-1000 instead of ~97-100). calc.MO.length() expects kPa, so the Obukhov length, zeta, phi_h,
# the aerodynamic canopy height and the AE/WP diffusivities would be wrong by about 10x in rho.
# This converts P_kPa to kPa in every gas table of an aligned min9Diff.list when its median is above
# 200 (i.e. clearly hPa). It is idempotent: data already in kPa are left unchanged.
# Apply it right after loading SITE_aligned_conc_flux_9min.RData and before the flux batches.
# (flow.validation.storage.R applies its own SE-Sto correction to the aligned files it reads.)
fix.pressure.units <- function(min9Diff.list, site = "") {
  for (g in names(min9Diff.list)) {
    d <- min9Diff.list[[g]]
    if (is.null(d) || !"P_kPa" %in% names(d)) next
    p <- suppressWarnings(as.numeric(d$P_kPa))
    if (sum(is.finite(p)) > 0 && stats::median(p, na.rm = TRUE) > 200) {
      d$P_kPa <- p / 10
      message(site, " ", g, ": P_kPa was in hPa (median ", round(stats::median(p, na.rm = TRUE)), "); divided by 10")
    }
    min9Diff.list[[g]] <- d
  }
  min9Diff.list
}
