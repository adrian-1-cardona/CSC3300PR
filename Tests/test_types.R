source("R/types.R")

#these are the tests for AST data definitions whch are in R/ types.R

stopifnot(identical(numC(1029),
                    list(type = "numC", n = 1029)))

stopifnot(identical(idC("x"),
                    list(type = "idC", s = "x")))

stopifnot(identical(strC("benjamin franklin"),
                    list(type = "strC", s = "benjamin franklin")))

stopifnot(identical(
  ifC(idC("true"), numC(1029), numC(67)),
  list(type = "ifC", cond = idC("true"),
       then = numC(1029), otherwise = numC(67))
))

stopifnot(identical(
  lamC(c("x", "y"), idC("x")),
  list(type = "lamC", params = c("x", "y"), body = idC("x"))
))

stopifnot(identical(
  appC(idC("+"), list(numC(1029), numC(67))),
  list(type = "appC", fun = idC("+"),
       args = list(numC(1029), numC(67)))
))


# tests for runtime values

stopifnot(identical(numV(1029),
                    list(type = "numV", n = 1029)))

stopifnot(identical(boolV(TRUE),
                    list(type = "boolV", b = TRUE)))

stopifnot(identical(boolV(FALSE),
                    list(type = "boolV", b = FALSE)))

stopifnot(identical(strV("benjamin adrian franklin"),
                    list(type = "strV", s = "benjamin adrian franklin")))

stopifnot(identical(
  closV(c("x"), idC("x"), list()),
  list(type = "closV", params = c("x"),
       body = idC("x"), env = list())
))

stopifnot(identical(primV("+"),
                    list(type = "primV", op = "+")))

print("All data definition tests passed!")
