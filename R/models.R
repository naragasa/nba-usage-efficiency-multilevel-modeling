# Every model in the report, named as in Appendix Table A1
formulas <- list(
  M0 = ts ~ 1 + (1 | team),
  M1 = ts ~ usage_c + pos_group + mpg_c + (1 | team),
  M2 = ts ~ usage_c + pos_group + mpg_c + pace_c + tpa_c + (1 | team),
  M3 = ts ~ usage_c * pos_group + mpg_c + pace_c + tpa_c + (1 | team),
  M4 = ts ~ usage_c * pos_group + mpg_c + pace_c + (1 | team),
  M5 = ts ~ usage_c * pos_group + mpg_c + (1 | team),                  # final model
  M6 = ts ~ usage_c * pos_group + mpg_c + (1 + usage_c | team),
  M7 = ts ~ usage_c * pos_group + mpg_c + usage_c * pace_c + (1 + usage_c | team),
  # "Full model" of Section 3.3, and the same model without the random slope
  full       = ts ~ usage_c * pace_c + pos_group + mpg_c + tpa_c + (1 + usage_c | team),
  full_noslope = ts ~ usage_c * pace_c + pos_group + mpg_c + tpa_c + (1 | team),
  full_noint   = ts ~ usage_c + pace_c + pos_group + mpg_c + tpa_c + (1 + usage_c | team)
)

fit_models <- function(data, REML) {
  lapply(formulas, function(f) lmer(f, data = data, REML = REML))
}
