# Runs the demo pipeline under audit, in a scratch copy so nothing is written
# next to the installed package.
#
#   source(system.file("examples", "pipeline", "run_demo.R", package = "tidyaudit"))

demo_dir <- file.path(tempdir(), "tidyaudit-pipeline-demo")
unlink(demo_dir, recursive = TRUE)
dir.create(demo_dir)
src <- system.file("examples", "pipeline", package = "tidyaudit")
file.copy(list.files(src, pattern = "^0.*\\.R$", full.names = TRUE), demo_dir)

old_wd <- setwd(demo_dir)
source("00_make_data.R", local = new.env())

audit <- tidyaudit::audit_pipeline(
  c("01_import.R", "02_enrich.R", "03_report.R"),
  name = "orders pipeline (demo)",
  # What should identify the rows of each table, by its name in the scripts.
  keys = list(customers = "customer_id", orders = "order_id", regions = "state"),
  # Report while the scripts run: one line per join and filter, plus findings.
  messages = TRUE,
  report = file.path(demo_dir, "pipeline-audit.html")
)
setwd(old_wd)

# To see what a refresh changed, keep this run and pass it to the next one:
#   saveRDS(audit, "last-audit.rds")
#   tidyaudit::audit_pipeline(scripts, baseline = "last-audit.rds")
