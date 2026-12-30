# SIconfronta and SIprecisa share some files, which must be the same in the two
# packages. The repositories are expected to be in the same folder.
# To be run from the folder of the package: source("dev/check_common.R")

common <- c("R/utils_common.R", "R/fct_loadfile02.R", "dev/check_common.R",
            "renv/activate.R", "renv/settings.json", ".Rbuildignore")

read <- function(app, path) {
  readLines(file.path("..", "..", app, app, path), warn = FALSE, encoding = "UTF-8")
}
same <- vapply(common, function(path) {
  identical(read("SIconfronta", path), read("SIprecisa", path))
}, logical(1))

# versions of R and of the packages used by both apps
versions <- function(app) {
  lock <- jsonlite::read_json(file.path("..", "..", app, app, "renv.lock"))
  c(R = lock$R$Version, vapply(lock$Packages, `[[`, character(1), "Version"))
}
confronta <- versions("SIconfronta")
precisa <- versions("SIprecisa")
shared <- intersect(names(confronta), names(precisa))
different <- shared[confronta[shared] != precisa[shared]]

if (all(same) && length(different) == 0) {
  message("The common files and the versions of the packages are the same.")
} else {
  stop("Different files or packages: ",
       paste(c(common[!same], different), collapse = ", "), call. = FALSE)
}
