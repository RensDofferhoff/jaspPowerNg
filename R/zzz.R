#' Module descriptor for `jaspPowerNg` (discovered by `jaspNg`).
#' @export
MODULE <- jaspNg::jasp_module(
  name     = "jaspPowerNg",
  version  = "0.1.0",
  analyses = list(
    Power                       = Power,
    GroupSequentialDesign       = GroupSequentialDesign,
    BayesFactorDesign           = BayesFactorDesign,
    BayesFactorSequentialDesign = BayesFactorSequentialDesign
  )
)

.onLoad <- function(libname, pkgname) {
  jaspNg::jasp_bind_package_metadata(asNamespace(pkgname), pkgname)
}
