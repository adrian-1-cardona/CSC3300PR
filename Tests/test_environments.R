source("R/environments.R")
#these are the environment tests  which is in R/environments.R
env <- list(
  x = numV(1029),
  y = numV(67),
  name = strV("benjamin franklin")
)

# tests for lookup
stopifnot(identical(lookup("x", env), numV(1029)))
stopifnot(identical(lookup("y", env), numV(67)))
stopifnot(identical(lookup("name", env),
                    strV("benjamin franklin")))

# test for unbound identifier
result <- tryCatch(
  lookup("z", env),
  error = function(e) {
    conditionMessage(e)
  }
)

stopifnot(identical(result, "DRMG: unbound identifier z"))

# tests for extending the environment
new_env <- extend_env(
  c("a", "b"),
  list(numV(10), numV(20)),
  env
)

stopifnot(identical(lookup("a", new_env), numV(10)))
stopifnot(identical(lookup("b", new_env), numV(20)))
stopifnot(identical(lookup("x", new_env), numV(1029)))

# tests for variable shadowing
shadow_env <- extend_env(
  c("x"),
  list(numV(67)),
  env
)

stopifnot(identical(lookup("x", shadow_env), numV(67)))
stopifnot(identical(lookup("x", env), numV(1029)))

# test for wrong number of arguments
result <- tryCatch(
  extend_env(c("x", "y"), list(numV(1029)), env),
  error = function(e) {
    conditionMessage(e)
  }
)

stopifnot(identical(result, "DRMG: wrong number of arguments"))

# tests for top level bindings
stopifnot(identical(lookup("true", top_env), boolV(TRUE)))
stopifnot(identical(lookup("false", top_env), boolV(FALSE)))
stopifnot(identical(lookup("+", top_env), primV("+")))
stopifnot(identical(lookup("-", top_env), primV("-")))
stopifnot(identical(lookup("*", top_env), primV("*")))
stopifnot(identical(lookup("/", top_env), primV("/")))
stopifnot(identical(lookup("<=", top_env), primV("<=")))
stopifnot(identical(lookup("substring", top_env), primV("substring")))
stopifnot(identical(lookup("strlen", top_env), primV("strlen")))
stopifnot(identical(lookup("equal?", top_env), primV("equal?")))
stopifnot(identical(lookup("error", top_env), primV("error")))

print("All environment tests passed!")
