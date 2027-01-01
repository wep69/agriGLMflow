# Local evidence collection, never automatic release or publication.
# Rscript --vanilla tools/local_validate.R . C:/agri/evidence smoke core
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 4L) stop("Arguments: source evidence_directory smoke|full core|science|all")
src <- normalizePath(args[1L], winslash = "/", mustWork = TRUE)
mode <- match.arg(args[3L], c("smoke", "full"))
scope <- match.arg(args[4L], c("core", "science", "all"))
if (file.exists(args[2L])) stop("Use a new evidence directory.")
out <- file.path(normalizePath(dirname(args[2L]), winslash = "/", mustWork = TRUE), basename(args[2L]))
if (basename(args[2L]) %in% c(".", "..", "")) stop("Invalid evidence directory.")
# The evidence must not enter the source package during build.
if (identical(tolower(out), tolower(src)) || startsWith(tolower(out), paste0(tolower(src), "/"))) stop("Evidence must be outside source.")
stopifnot(dir.create(out, recursive = TRUE))
desc <- read.dcf(file.path(src, "DESCRIPTION"))
stopifnot(desc[1L, "Package"] == "agriGLMflow")
version <- desc[1L, "Version"]
snapshot <- function() {
files <- list.files(src, recursive = TRUE, all.files = TRUE, full.names = TRUE, no.. = TRUE)
files <- files[!dir.exists(files) & !grepl("/\\.git/", gsub("\\\\", "/", files))]
data.frame(file = substring(files, nchar(src) + 2L), md5 = unname(tools::md5sum(files)), stringsAsFactors=FALSE)
}
before <- snapshot()
if (!nrow(before) || anyNA(before$md5)) stop("Cannot hash all source files.")
write.csv(before, file.path(out, "source_md5.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(out, "session.txt"))
fields <- intersect(c("Depends", "Imports", "Suggests"), colnames(desc))
pkgs <- unique(trimws(sub("\\s*\\(.*", "", unlist(strsplit(desc[1L, fields], ",")))))
pkgs <- setdiff(pkgs, c("R", ""))
# Record the dependency selected by library search order, not an arbitrary duplicate installation.
locations <- vapply(pkgs, function(p) {
  loc <- find.package(p, quiet = TRUE)
  if (length(loc)) normalizePath(loc[1L], winslash = "/") else ""
}, character(1))
versions <- vapply(seq_along(pkgs), function(i) {
  if (!nzchar(locations[i])) return(NA_character_)
  as.character(utils::packageVersion(pkgs[i], lib.loc = dirname(locations[i])))
}, character(1))
write.csv(data.frame(package = pkgs, installed = nzchar(locations), version = versions,
  location = locations), file.path(out,"dependencies.csv"), row.names = FALSE)
writeLines(capture.output(dput(list(R = R.version.string, platform = R.version$platform,
  libraries = .libPaths(), locale = Sys.getlocale(), repositories = getOption("repos"),
  rng = c("Mersenne-Twister", "Inversion", "Rejection"),
  contrasts = c("contr.treatment", "contr.poly"), external = Sys.which(c("make", "gcc", "pandoc", "pdflatex", "xelatex", "lualatex", "quarto"))))),
  file.path(out, "environment_contract.txt"))
records <- list()
record <- function(task, status, exit = NA_integer_, detail = "") {
  records[[length(records)+1L]] <<- data.frame(task=task, mode=mode, version=version, status=status, exit=exit, detail=detail)
  write.csv(do.call(rbind,records), file.path(out,"execution_manifest.csv"), row.names=FALSE)
  message(task, ": ", status)
}
exe <- function(x) file.path(R.home("bin"), paste0(x, if (.Platform$OS.type == "windows") ".exe" else ""))
run <- function(task, bin, argv) {
  log <- file.path(out,paste0(task,".log"))
  writeLines(paste(c(shQuote(bin),shQuote(argv)),collapse=" "),file.path(out,paste0(task,".command.txt")))
  result <- tryCatch(system2(bin, shQuote(argv), stdout=log, stderr=log),error=identity)
  if (inherits(result,"error")) {record(task,"failed",NA_integer_,conditionMessage(result)); return(FALSE)}
  ok <- identical(as.integer(result),0L)
  record(task,if(ok) "executed_review_required" else "failed",as.integer(result),basename(log))
  ok
}
lib <- file.path(out,"library"); stopifnot(dir.create(lib))
Sys.setenv(R_LIBS = paste(unique(c(lib,.libPaths())),collapse=.Platform$path.sep), AGRI_TEST_PSOCK="true", NOT_CRAN="true")
Sys.setenv(`_R_CHECK_FORCE_SUGGESTS_` = if(mode=="full") "true" else "false")
setwd(out)
child <- file.path(src,"tools","local_tasks.R")
childrun <- function(task) run(task,exe("Rscript"),c("--vanilla",child,src,out,mode,task,version))
if (!childrun("parse")) {record("build_and_followup","blocked",detail="R parse failed; see parse.csv."); quit(save="no",status=1L)}
build_ok <- run("build",exe("R"),c("CMD","build",if(mode=="smoke") "--no-build-vignettes",src))
tar <- file.path(out,paste0("agriGLMflow_",version,".tar.gz"))
if (!build_ok || !file.exists(tar)) {
  record("check_install_tests_science","blocked",detail="Build did not produce expected archive.")
  quit(save="no",status=1L)
}
write.csv(data.frame(file=basename(tar),md5=unname(tools::md5sum(tar))),file.path(out,"archive_md5.csv"),row.names=FALSE)
if (scope %in% c("core","all")) {
  run("check",exe("R"),c("CMD","check","--as-cran",if(mode=="smoke") c("--no-manual","--no-build-vignettes"),tar))
  checklog <- file.path(out,"agriGLMflow.Rcheck","00check.log")
  if (file.exists(checklog)) {
    status <- grep("^Status:",readLines(checklog,warn=FALSE),value=TRUE)
    writeLines(status,file.path(out,"check_status.txt"))
    if(length(status)!=1L || grepl("[1-9][0-9]* (ERROR|WARNING)",status)) record("check_summary","failed",detail=paste(status,collapse=" | "))
    else record("check_summary","executed_review_required",detail=status)
  } else record("check_summary","blocked",detail="Missing 00check.log.")
}
install_ok <- run("install",exe("R"),c("CMD","INSTALL","--install-tests","-l",lib,tar))
if (!install_ok) {record("installed_tasks","blocked",detail="Installation failed.");quit(save="no",status=1L)}
if(scope %in% c("core","all")) childrun("tests")
if(scope %in% c("science","all")) for(task in c("battery","scientific","variance","bootstrap","multiresponse","contrast_calibration","cluster_calibration")) childrun(task)
if(scope=="all") {childrun("examples");childrun("documentation");childrun("pkgdown")}
after <- snapshot(); write.csv(after,file.path(out,"source_md5_after.csv"),row.names=FALSE)
if(!identical(before,after) || anyNA(after$md5)) record("source_integrity","failed",detail="Source changed during validation; rerun on an unchanged snapshot.") else record("source_integrity","executed_review_required",detail="Source MD5 snapshot unchanged.")
record("release","pending_review",detail="No automatic promotion; inspect full check, skipped tests, simulations and every gate.")
if(any(vapply(records,function(x) x$status %in% c("failed","blocked"),logical(1)))) quit(save="no",status=1L)
