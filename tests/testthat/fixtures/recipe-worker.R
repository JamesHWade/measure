args <- commandArgs(trailingOnly = TRUE)
bootstrap <- readRDS(args[1])
.libPaths(bootstrap$libs)
stopifnot(!isNamespaceLoaded("measure"))
for (pkg in bootstrap$packages) {
  library(pkg, character.only = TRUE)
}
stopifnot(isNamespaceLoaded("measure"))
input <- readRDS(args[2])
trained <- recipes::prep(input$spec, training = input$data)
result <- recipes::bake(trained, new_data = input$data)
saveRDS(
  vapply(result$.peaks, function(x) x$retention_index, numeric(1)),
  args[3]
)
