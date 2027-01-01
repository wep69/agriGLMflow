# Isolated R worker invoked by local_validate.R.
a <- commandArgs(trailingOnly=TRUE)
stopifnot(length(a)==5L)
src <- a[1L]; out <- a[2L]; mode <- a[3L]; task <- a[4L]; version <- a[5L]
# Treat a nested execution failure as a failed local task, not as a scientific decision.
verify_manifest <- function(tab, expected, allowed, key) {
  if (!is.data.frame(tab) || !all(c("status",key) %in% names(tab)) || nrow(tab)!=expected || anyNA(tab[[key]]) || anyDuplicated(tab[[key]]) || anyNA(tab$status) || !all(tab$status %in% allowed))
    stop("Nested manifest incomplete or contains failed/missing executions; inspect original evidence.")
  invisible(TRUE)
}
if(task=="parse") {
  paths <- unlist(lapply(c("R","data","tests","inst/simulation","inst/examples","tools"),function(d) list.files(file.path(src,d),pattern="\\.[Rr]$",recursive=TRUE,full.names=TRUE)))
  errors <- vapply(paths,function(f) tryCatch({parse(f,encoding="UTF-8");""},error=function(e)conditionMessage(e)),character(1))
  write.csv(data.frame(file=paths,error=errors),file.path(out,"parse.csv"),row.names=FALSE)
  if(any(nzchar(errors))) stop("R parsing failed; see parse.csv")
} else {
  .libPaths(c(file.path(out,"library"),.libPaths()))
  library(agriGLMflow)
  stopifnot(as.character(packageVersion("agriGLMflow"))==version,
    identical(normalizePath(find.package("agriGLMflow"),winslash="/"),normalizePath(file.path(out,"library","agriGLMflow"),winslash="/")))
  writeLines(capture.output(sessionInfo()),file.path(out,paste0(task,"_session.txt")))
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  options(contrasts = c("contr.treatment", "contr.poly"))
  set.seed(110001L)
  writeLines(capture.output(dput(list(RNGkind = RNGkind(), contrasts = getOption("contrasts"), libraries = .libPaths(), locale = Sys.getlocale()))), file.path(out, paste0(task, "_rng.txt")))
  nsim <- if(mode=="full") 2000L else 2L
  simenv <- function(name) {
    e <- new.env(parent=globalenv()); f <- system.file("simulation",name,package="agriGLMflow")
    stopifnot(nzchar(f)); sys.source(f,e); e
  }
  if(task=="tests") {
    stopifnot(requireNamespace("testthat",quietly=TRUE))
    testpath <- system.file("tests","testthat",package="agriGLMflow")
    if (!nzchar(testpath)) testpath <- system.file("testthat",package="agriGLMflow")
    stopifnot(nzchar(testpath),length(list.files(testpath,pattern="^test-.*\\.R$"))>0L)
    res <- testthat::test_package("agriGLMflow",reporter="summary",stop_on_failure=FALSE,stop_on_warning=FALSE)
    saveRDS(res,file.path(out,"test_results.rds")); tab <- as.data.frame(res)
    stopifnot(nrow(tab)>0L,all(c("failed","error","warning","skipped") %in% names(tab)))
    cols <- vapply(tab,is.atomic,logical(1)); write.csv(tab[,cols,drop=FALSE],file.path(out,"test_results.csv"),row.names=FALSE)
    if(any(tab$failed>0 | tab$error | tab$warning>0)) stop("Tests have failures/errors/warnings.")
    if(any(tab$skipped)) message("Skipped tests require review; see test_results.csv")
  } else if(task=="battery") {
    e <- simenv("13_run_battery.R"); res <- e$agri_run_battery(reps=nsim,output_dir=file.path(out,"battery"))
    saveRDS(res,file.path(out,"battery_result.rds"))
    verify_manifest(res,nrow(utils::read.csv(system.file("simulation","scenario_grid.csv",package="agriGLMflow"))),"completed_runner","scenario_id")
  } else if(task=="scientific") {
    e <- simenv("14_scientific_validation.R"); res <- e$agri_run_scientific_validation(reps=nsim,nsim=if(mode=="full") 500L else 50L,output_dir=file.path(out,"scientific"))
    verify_manifest(res,nrow(utils::read.csv(system.file("simulation","scientific_grid_02C.csv",package="agriGLMflow"))),"completed_runner","id")
  } else if(task=="variance") {
    e <- simenv("variance_boundary_04d.R"); e$run_variance_boundary_04d(nsim=nsim,B=if(mode=="full") 999L else 99L,out_dir=file.path(out,"variance"))
  } else if(task=="bootstrap") {
    e <- simenv("bootstrap_validation_09e.R"); res <- e$run_bootstrap_validation_09e(c("reference","distribution","emmeans","factorial"),file.path(out,"bootstrap"),mode)
    verify_manifest(res,4L,"executed_not_certified","task")
  } else if(task=="multiresponse") {
    e <- simenv("multiresponse_validation_10d.R"); res <- e$run_multiresponse_validation_10d(file.path(out,"multiresponse"),mode)
    verify_manifest(res,2L,"executed_review_required","task")
    serial <- readRDS(file.path(out,"multiresponse","serial_psock.rds"))
    if(!isTRUE(serial$result$all_pass)) stop("Serial/PSOCK comparison failed; inspect checks.")
  } else if(task %in% c("contrast_calibration","cluster_calibration")) {
    e <- simenv("release_calibration_11b.R")
    if(task=="contrast_calibration") res <- if(mode=="full") e$run_contrast_calibration_11b(nsim=nsim) else e$run_contrast_calibration_11b(nsim=nsim,blocks=6L,families="poisson",block_effects="fixed",partial=TRUE)
    else res <- if(mode=="full") e$run_cluster_calibration_11b(nsim=nsim) else e$run_cluster_calibration_11b(nsim=nsim,B=500L,blocks=10L,families="poisson")
    saveRDS(res,file.path(out,paste0(task,".rds")))
    write.csv(res$ledger,file.path(out,paste0(task,"_replicates.csv")),row.names=FALSE)
    write.csv(res$summary,file.path(out,paste0(task,"_summary.csv")),row.names=FALSE)
    if(!nrow(res$summary) || any(res$summary$valid==0L)) stop("At least one calibration configuration returned no valid outcomes; inspect ledger.")
  } else if(task=="examples") {
    paths <- list.files(file.path(src,"inst","examples"),pattern="\\.R$",full.names=TRUE)
    dir.create(file.path(out,"examples")); status <- lapply(paths,function(f) {
      d <- file.path(out,"examples",tools::file_path_sans_ext(basename(f))); dir.create(d)
      old <- setwd(d); on.exit(setwd(old)); warns <- character()
      z <- tryCatch(withCallingHandlers({sys.source(f,new.env(parent=globalenv()));NULL},warning=function(w){warns<<-c(warns,conditionMessage(w));invokeRestart("muffleWarning")}),error=identity)
      data.frame(file=basename(f),error=if(inherits(z,"error")) conditionMessage(z) else "",warnings=paste(unique(warns),collapse=" | "))
    }); tab <- do.call(rbind,status);write.csv(tab,file.path(out,"examples.csv"),row.names=FALSE)
    if(any(nzchar(tab$error))) stop("Example execution failed.")
  } else if(task=="documentation") {
    stopifnot(requireNamespace("knitr", quietly=TRUE))
    inventory <- utils::read.csv(file.path(src,"inst","metadata","documentation_api_11C.csv"), stringsAsFactors=FALSE)
    actual <- vapply(inventory$export, function(n) paste(names(formals(getExportedValue("agriGLMflow",n))),collapse=";"), character(1))
    api <- data.frame(export=inventory$export, expected=inventory$rd_formals, actual=actual,
      match=actual==inventory$rd_formals, stringsAsFactors=FALSE)
    write.csv(api,file.path(out,"documentation_api.csv"),row.names=FALSE)
    paths <- c(list.files(file.path(src,"vignettes"),pattern="\\.Rmd$",full.names=TRUE),
      list.files(file.path(src,"inst","cheatsheet"),pattern="^candidate-tutorial-.*\\.qmd$",full.names=TRUE))
    stopifnot(length(paths)==27L)
    tab <- do.call(rbind,lapply(paths,function(f) {
      script <- tempfile(fileext=".R"); on.exit(unlink(script))
      err <- tryCatch({knitr::purl(f,output=script,documentation=0,quiet=TRUE); parse(script,encoding="UTF-8"); ""},error=function(e) conditionMessage(e))
      data.frame(file=basename(f),error=err,stringsAsFactors=FALSE)
    }))
    write.csv(tab,file.path(out,"documentation_chunks.csv"),row.names=FALSE)
    stopifnot(nrow(api)==94L,all(api$match),all(!nzchar(tab$error)))
    if(mode=="full") {
      compiled <- list.files(system.file("doc",package="agriGLMflow"),pattern="\\.html$",full.names=FALSE)
      expected <- paste0(tools::file_path_sans_ext(basename(paths[grepl("\\.Rmd$",paths)])),".html")
      write.csv(data.frame(file=expected,present=expected %in% compiled),file.path(out,"documentation_compiled.csv"),row.names=FALSE)
      stopifnot(all(expected %in% compiled))
    }
  } else if(task=="pkgdown") {
    stopifnot(requireNamespace("pkgdown",quietly=TRUE))
    # Build on a copy, never modify the candidate source.
    d <- file.path(out,"pkgdown_source"); dir.create(d)
    stopifnot(all(file.copy(list.files(src,full.names=TRUE,all.files=TRUE,no..=TRUE),d,recursive=TRUE)))
    pkgdown::build_site(pkg=d,install=FALSE)
  } else stop("Unknown task.")
}
