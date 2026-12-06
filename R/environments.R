source("R/types.R")

# looks up an identifier in the environment
lookup <- function(name, env) {
  value <- env[[name]]

  if (is.null(value)) {
    stop("DRMG: unbound identifier ", name)
  }

  value
}

# extends the environment with new bindings
extend_env <- function(params, args, env) {
  if (length(params) != length(args)) {
    stop("DRMG: wrong number of arguments")
  }

  new_bindings <- args
  names(new_bindings) <- params

  c(new_bindings, env)
}

# top level environment with booleans and primitive operators
top_env <- list(
  "true" = boolV(TRUE),
  "false" = boolV(FALSE),
  "+" = primV("+"),
  "-" = primV("-"),
  "*" = primV("*"),
  "/" = primV("/"),
  "<=" = primV("<="),
  "substring" = primV("substring"),
  "strlen" = primV("strlen"),
  "equal?" = primV("equal?"),
  "error" = primV("error")
)
