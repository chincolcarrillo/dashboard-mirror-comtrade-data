library(testthat)
# Los scripts del dashboard resuelven las rutas desde la raíz del proyecto.
for (path in list.files("tests/testthat", pattern = "^test-.*[.]R$", full.names = TRUE)) {
  source(path, local = new.env(parent = globalenv()), encoding = "UTF-8")
}
