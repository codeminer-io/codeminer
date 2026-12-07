# A lookup with two versions whose column filters differ: "v2" (latest,
# three modules, defaults m1 and m3) is added before "v1" (two modules,
# default m2), so the last metadata row is not the latest version.
local_multi_version_lookup <- function(.envir = parent.frame()) {
  local_build_temp_database(.envir = .envir)
  v2 <- data.frame(
    code = c("A", "B", "C"),
    description = c("a", "b", "c"),
    module = c("m1", "m2", "m3")
  )
  v1 <- data.frame(
    code = c("A", "B"),
    description = c("a", "b"),
    module = c("m1", "m2")
  )
  suppressMessages(add_lookup_table(
    v2,
    lookup_metadata(
      "mv",
      lookup_version = "v2",
      col_filters = list(
        module = list(values = c("m1", "m2", "m3"), defaults = c("m1", "m3"))
      )
    )
  ))
  suppressMessages(add_lookup_table(
    v1,
    lookup_metadata(
      "mv",
      lookup_version = "v1",
      col_filters = list(
        module = list(values = c("m1", "m2"), defaults = "m2")
      )
    )
  ))
  withr::local_options(
    codeminer.lookup_version = NULL,
    codeminer.col_filters = NULL,
    .local_envir = .envir
  )
}
