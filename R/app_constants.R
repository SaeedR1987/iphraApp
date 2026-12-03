# App-level constants for iphraApp project files.

# Current on-disk version tag for the project file format. Bump on breaking changes.
.FILE_VERSION <- "2.0.0"

# Canonical file extension for iphraApp project files.
.FILE_EXT <- "iphra"

# Null-coalescing operator used across the app.
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}
