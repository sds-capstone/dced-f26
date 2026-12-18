library(reticulate)

# Create project-specific Python environment
if (!virtualenv_exists(".venv")) {
  
  virtualenv_create(
    ".venv"
  )
  
}

# Install dependencies from requirements.txt

packages <- readLines("requirements")

py_install(
  packages = packages,
  envname = ".venv",
  method = "virtualenv"
)

cat("\nPython environment successfully configured!\n")
cat("You can now run app.R.\n")
