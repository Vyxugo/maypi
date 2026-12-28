# Builds the application for the web page:
#   Rscript web/build.R docs/app
# It needs maypi and shinylive installed. The result is a folder of files that
# any page can serve, without a server of R.
out <- commandArgs(TRUE)[1]; if (is.na(out)) out <- "docs/app"
here <- "web"; stopifnot(file.exists(file.path(here, "app.R")))
unlink(out, recursive = TRUE); dir.create(out, recursive = TRUE)

# maypi goes inside the application, because it is only R code.
app <- file.path(tempfile(), "app"); dir.create(app, recursive = TRUE)
own <- dirname(app); file.copy(find.package("maypi"), own, recursive = TRUE); own <- file.path(own, "maypi")
unlink(file.path(own, c("help", "html", "doc", "tests")), recursive = TRUE)
old <- setwd(dirname(own)); utils::tar(file.path(app, "maypi.tgz"), "maypi", "gzip", tar = "internal"); setwd(old)
file.copy(file.path(here, c("web.R", "page.js", "fonts")), app, recursive = TRUE)

# The packages that maypi uses, so that shinylive brings them.
need <- trimws(sub("\\(.*", "", strsplit(utils::packageDescription("maypi")$Imports, ",")[[1]]))
need <- setdiff(need, c(rownames(utils::installed.packages(priority = "base")), "terra")) # web.R does the work of terra
code <- readLines(file.path(here, "app.R")); code[code == "#packages#"] <- paste0("if (FALSE) { ", paste0("library(", need, ")", collapse = "; "), " }")
writeLines(code, file.path(app, "app.R"))

wait <- paste(readLines(file.path(here, "wait.html"), encoding = "UTF-8"), collapse = "\n")
shinylive::export(app, out, quiet = TRUE, template_params = list(title = "maypi", include_in_head = "<link rel=\"icon\" href=\"logo.png\">", include_before_body = wait))
unlink(file.path(out, "edit"), recursive = TRUE)

# These packages come with others, but the application never opens them.
kept <- file.path(out, "shinylive", "webr", "packages"); f <- file.path(kept, "metadata.rds"); all <- readRDS(f)
extra <- intersect(names(all), c("maypi", "rmarkdown", "knitr", "tinytex", "highr", "evaluate", "xfun", "raster", "sp", "lattice", "lazyeval", "stringi", "terra"))
unlink(file.path(kept, extra), recursive = TRUE); saveRDS(all[setdiff(names(all), extra)], f)
miss <- setdiff(need, c(names(all), list.files(system.file(package = "shiny", ".."))))
if (length(miss)) stop("Without a version for the web: ", paste(miss, collapse = ", "))

# The helper of the downloads, the boundaries of Peru and the logo.
sw <- file.path(out, "shinylive-sw.js"); code <- c(readLines(file.path(here, "helper.js"), encoding = "UTF-8"), readLines(sw, encoding = "UTF-8", warn = FALSE))
writeLines(code, sw, useBytes = TRUE)
file.copy(file.path(here, "limits"), out, recursive = TRUE)
file.copy(file.path("inst", "app", "www", "logo.png"), out)
size <- file.size(list.files(out, recursive = TRUE, full.names = TRUE))
cat(sprintf("%d files, %.0f MB, the largest one %.0f MB\n", length(size), sum(size) / 1e6, max(size) / 1e6))
stopifnot(max(size) < 95e6)
