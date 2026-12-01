# fusedRidgeTorch() and nsa_flow_torch() use Python torch via reticulate.
skip_if_no_torch <- function() {
  skip_if_not_installed("reticulate")
  skip_if_not(reticulate::py_module_available("torch"), "Python torch is not available")
}

# Python torch puts its inductor cache in <TMPDIR>/torchinductor_<user>, which
# R CMD check reports as detritus in the temp directory. Keep it in this R
# session's tempdir(), which R removes on exit. This must run before Python
# starts, because torch reads the variable from Python's os.environ.
if (!nzchar(Sys.getenv("TORCHINDUCTOR_CACHE_DIR"))) {
  Sys.setenv(TORCHINDUCTOR_CACHE_DIR = file.path(tempdir(), "torchinductor"))
}
