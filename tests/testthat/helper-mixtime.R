# Skip unless mixtime vectors can be created: development versions of mixtime
# (after 0.5.1) need a development version of vecvec.
skip_if_no_mixtime <- function() {
  skip_if_not_installed("mixtime")
  skip_if(
    packageVersion("mixtime") > "0.5.1" && packageVersion("vecvec") < "2.0.0.9001",
    "mixtime needs vecvec >= 2.0.0.9001"
  )
}
