# R/setup.R

options(
  osrm.server = paste0(Sys.getenv("OSRM_URL", "http://127.0.0.1:5000"), "/"),
  osrm.profile = "driving"
)

# Walking profile
options(
  osrm.server = "http://127.0.0.1:5001/",
  osrm.profile = "foot"
)

DATA_ROOT <- Sys.getenv("DATA_ROOT", "/data/projects")
SCRATCH_ROOT <- Sys.getenv("SCRATCH_ROOT", "/data/scratch")

dir.create(SCRATCH_ROOT, recursive = TRUE, showWarnings = FALSE)