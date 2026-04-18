if (!requireNamespace("shinylive", quietly = TRUE)) {
  install.packages("shinylive")
}

shinylive::export(
  appdir = ".",
  destdir = "docs"
)

file.create("docs/.nojekyll")

cat("Shinylive export complete.\n")