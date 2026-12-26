# The R packages the app needs, installed while the image is built.
options(repos = c(CRAN = "https://cloud.r-project.org"), timeout = 600)
packages <- c("shiny", "bslib", "leaflet", "plotly", "DT", "callr", "data.table", "httr", "jsonlite", "markdown", "png", "sf", "terra")
install.packages(packages, Ncpus = 2)
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("These packages were not installed: ", paste(missing, collapse = ", "))
print(vapply(packages, function(x) as.character(packageVersion(x)), character(1)))
