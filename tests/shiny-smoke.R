# From the repository root: Rscript tests/shiny-smoke.R
app <- shiny::shinyAppDir(".")
server <- app$serverFuncSource()
# Load the same app entry point as runApp(), not source("app.R") in the test's global environment.
cfg <- environment(server)
BASE <- cfg$BASE
ELAST_PRESET <- cfg$ELAST_PRESET
ELAST_DEFAULT <- cfg$ELAST_DEFAULT
req <- list(REQUEST_METHOD = "GET", PATH_INFO = "/", SCRIPT_NAME = "", HTTP_HOST = "localhost", QUERY_STRING = "")
page <- app$httpHandler(req)
# 서브 항목은 탭 안에 이어 붙인 구간(id="sec-탭-값")이다. '실제 시장 대조' 구간이 있는지 확인한다.
stopifnot(page$status == 200L, grepl('id="sec-welfare-reality"', page$content, fixed = TRUE))
outputs <- c(paste0("cond_", c("result", "sd", "whatif", "elast", "stake", "srlr", "sens", "hh")),
             "scenario_meta", "preset_state", "price_big", "eta_farm_txt", "hero_title", "hero_sub",
             paste0("vb_", c("ps", "cs", "g", "dw")), paste0("vb_", c("ps", "cs", "g", "dw"), "_title"),
             "story", "sd_title", "sd_plot", "whatif_plot", "market_tbl", "elast_now_tbl",
             "welfare_title", "stake_rows", "metric_rows", "srlr_plot", "reality_tbl", "hh_rows", "sens_tbl",
             "structure_tbl", "baseline_tbl", "m2013_plot", "trend_plot", "trend_tbl",
             "valid_tbl", "check_tbl", "source_tbl", "elast_tbl")
for (lg in c("ko", "en")) for (k in c("base", "pre", "processor")) {
  shiny::testServer(server, {
    horizon <- if (k == "processor") "LR" else "SR"
    session$setInputs(lang = lg, scenario = if (k == "pre") "pre" else "base",
        policy_price = if (k == "pre") 980 else BASE$policy_default,
        run = horizon, eta_r = ELAST_PRESET[[horizon]]$eta_r, eps_s = ELAST_PRESET[[horizon]]$eps_s,
        Sa = ELAST_DEFAULT$Sa, sigma = ELAST_DEFAULT$sigma, Pv = 0,
        payer = if (k == "processor") "proc" else "gov", metric = "dW")
    stopifnot(isTRUE(chk()$ok))
    failures <- character()
    for (id in outputs) {
      tryCatch(force(output[[id]]), shiny.silent.error = function(e) {
        if (!id %in% c("preset_state")) failures <<- c(failures, paste(id, conditionMessage(e)))
      }, error = function(e) failures <<- c(failures, paste(id, conditionMessage(e))))
    }
    if (length(failures)) stop(paste(lg, k, paste(failures, collapse = "\n"), sep = ": "))
  })
  cat(lg, k, length(outputs), "outputs checked\n")
}
