# From the repository root: Rscript tests/presentation.R
source("R/data.R", encoding = "UTF-8")
source("R/model.R", encoding = "UTF-8")
stopifnot(nrow(run_validation(VALIDATION_CASE)) == 11L,
          all(run_validation(VALIDATION_CASE)$일치 == "✓"))
required <- c(paste0("1-", 1:6), paste0("2-", 1:7), paste0("3-", 1:5))
stopifnot(all(required %in% RESEARCH$id), nrow(RESEARCH) == sum(table(RESEARCH$status)),
          abs(market_observations()[1] - 5.8) < 0.1,
          isTRUE(all.equal(market_observations()[2], 139.9)),
          abs(market_observations()[3] - 100 * (2520 / 2300 - 1)) < 1e-9)   # 서울우유 1L 2,300 -> 2,520원
# 민감도 행: 단기 기본, 비교 추정치(송주호 외 2005), 장기 기본. 기간과 관계없이 같은 행
stopifnot(length(elasticity_grid("SR")) == 3L, identical(elasticity_grid("SR"), elasticity_grid("LR")),
          all(c(ELAST_PRESET$SR$eps_s, ELAST_PRESET$LR$eps_s) %in% elasticity_grid("SR")),
          ELAST_DEFAULT$Sa == 0.43, ELAST_PRESET$SR$eta_r == -0.49)

scenario <- function(price, run, payer) {
  e <- ELAST_PRESET[[run]]
  simulate(list(policy_price = price, P0 = BASE$P0, Q0 = BASE$Q0, eps_s = e$eps_s,
                eta_farm = derived_eta(e$eta_r, ELAST_DEFAULT$Sa, ELAST_DEFAULT$sigma),
                Sa = ELAST_DEFAULT$Sa, payer = payer, household = HOUSEHOLD))
}
for (p in c(980, BASE$policy_default, BASE$policy_default + 50)) {
  for (r in c("SR", "LR")) {
    gov <- scenario(p, r, "gov")
    proc <- scenario(p, r, "proc")
    stopifnot(identity_check(gov)$ok, identity_check(proc)$ok,
              isTRUE(all.equal(gov$dW, proc$dW)),
              isTRUE(all.equal(gov$gov_cost, gov$G)),
              proc$gov_cost == 0,
              isTRUE(all.equal(proc$proc_loss, gov$proc_loss - gov$G)),
              isTRUE(all.equal(gov$retail_pct, ELAST_DEFAULT$Sa * gov$farm_pct)),
              isTRUE(all.equal(gov$household$income_pct, HOUSEHOLD$budget_share * gov$retail_pct)))
    if (p == 980) stopifnot(!gov$binding, all(abs(c(gov$stock, gov$dW, gov$retail_pct)) < 1e-9))
  }
}
cat("Passed: 11 lecture examples, 12 policy/horizon/payer cases and registry checks\n")
