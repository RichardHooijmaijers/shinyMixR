test_that("run_nmx works as expected", {
  # Don't run these tests on the CRAN build servers
  skip_on_cran()
  
  # create project
  unlink(paste0(tempdir(),"/files"), recursive = TRUE)
  create_proj(paste0(tempdir(),"/files"), overwrite = TRUE)
  
  # get project object
  proj <- get_proj(projloc = paste0(tempdir(), "/files"))
  
  # run model
  run_nmx("run1", proj, projloc = paste0(tempdir(), "/files"))
  
  # Wait 2 seconds to see if progress file is created
  Sys.sleep(2)
  expect_true(file.exists(paste0(tempdir(), "/files/shinyMixR/temp/run1.prog.txt")))
  
  # Now check if results are created
  chkt <- 1
  while (chkt<100) {
    if(file.exists(paste0(tempdir(), "/files/shinyMixR/run1.res.rds")) &&
       file.exists(paste0(tempdir(), "/files/shinyMixR/run1.ressum.rds"))) break
    Sys.sleep(1)
    chkt <- chkt + 1
  }
  
  # check if output files are generated in shinyMixR directory
  expect_true(file.exists(paste0(tempdir(), "/files/shinyMixR/run1.res.rds")))
  expect_true(file.exists(paste0(tempdir(), "/files/shinyMixR/run1.ressum.rds")))
  
  # remove results
  unlink(paste0(tempdir(), "/files/shinyMixR/run1.res.rds"))
  unlink(paste0(tempdir(), "/files/shinyMixR/run1.ressum.rds"))
  
  # run model internally
  run_nmx("run1", proj, projloc = paste0(tempdir(), "/files"), ext = FALSE)
  
  # check if output files are generated in shinyMixR directory
  expect_true(file.exists(paste0(tempdir(), "/files/shinyMixR/run1.res.rds")))
  expect_true(file.exists(paste0(tempdir(), "/files/shinyMixR/run1.ressum.rds")))
  
  # remove project
  #unlink(paste0(tempdir(), "/files"), recursive = TRUE)
  rml  <- list.files(tempdir(), recursive = TRUE, include.dirs = TRUE, full.names = TRUE)
  unlink(rml, recursive = TRUE)
})

test_that("run_nmx external script prefers project data files over attached package datasets", {
  skip_on_cran()
  skip_if_not_installed("nlmixr2")
  skip_if_not_installed("nlmixr2data")

  td <- file.path(tempdir(), "run_nmx_data_precedence")
  unlink(td, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  create_proj(td, overwrite = TRUE)

  run_generated_data_load <- function(mod_name, proj) {
    prog_file <- file.path(td, "shinyMixR", "temp", paste0(mod_name, ".prog.txt"))
    unlink(prog_file)
    unlink(list.files(file.path(td, "shinyMixR", "temp"), pattern = "^script[.].*[.]r$", full.names = TRUE))

    run_nmx(mod_name, proj, projloc = td, ext = TRUE)
    for (i in seq_len(240)) {
      if (file.exists(prog_file) && any(grepl("run finished!", readLines(prog_file, warn = FALSE)))) break
      Sys.sleep(0.5)
    }

    scr <- list.files(file.path(td, "shinyMixR", "temp"), pattern = "^script[.].*[.]r$", full.names = TRUE)
    expect_length(scr, 1)
    lines <- readLines(scr[1])
    idx <- grep("nlmixr2est::nlmixr", lines)[1]
    expect_false(is.na(idx))

    out_rds <- tempfile(fileext = ".rds")
    on.exit(unlink(out_rds), add = TRUE)
    check_scr <- tempfile(fileext = ".R")
    on.exit(unlink(check_scr), add = TRUE)
    writeLines(
      c(lines[seq_len(idx - 1)], sprintf('saveRDS(data_nlm, "%s")', normalizePath(out_rds, winslash = "/", mustWork = FALSE))),
      check_scr
    )
    rscript <- file.path(R.home("bin"), ifelse(Sys.info()[["sysname"]] == "Windows", "Rscript.exe", "Rscript"))
    status <- system2(rscript, shQuote(check_scr), stdout = FALSE, stderr = FALSE)
    expect_equal(status, 0)
    readRDS(out_rds)
  }

  proj <- get_proj(projloc = td)

  # 1. Project data/theo_sd.rds must be used instead of nlmixr2data::theo_sd
  loaded_rds <- run_generated_data_load("run1", proj)
  expect_equal(loaded_rds, readRDS(file.path(td, "data", "theo_sd.rds")))

  # 2. Project data/theo_sd.csv must also take precedence over nlmixr2data::theo_sd
  csv_data <- readRDS(file.path(td, "data", "theo_sd.rds"))
  unlink(file.path(td, "data", "theo_sd.rds"))
  write.csv(csv_data, file.path(td, "data", "theo_sd.csv"), row.names = FALSE)
  loaded_csv <- run_generated_data_load("run1", proj)
  expect_equal(loaded_csv$AMT[1], csv_data$AMT[1])

  # 3. Attached package dataset is still used when no project data file exists
  run2_lines <- sub('data = "theo_sd"', 'data = "warfarin"', readLines(file.path(td, "models", "run1.r")))
  run2_lines[1] <- sub("^run1", "run2", run2_lines[1])
  writeLines(run2_lines, file.path(td, "models", "run2.r"))
  proj2 <- get_proj(projloc = td)
  loaded_pkg <- run_generated_data_load("run2", proj2)
  expect_equal(loaded_pkg, nlmixr2data::warfarin)
})
