#ASTData Definitions
# number expression
numC <- function(n) {
  list(type = "numC", n = n)
}

# identifier expression
idC <- function(s) {
  list(type = "idC", s = s)
}

# string expression
strC <- function(s) {
  list(type = "strC", s = s)
}

# conditional expression
ifC <- function(cond, then, otherwise) {
  list(type = "ifC", cond = cond, then = then, otherwise = otherwise)
}

# lambda expression
lamC <- function(params, body) {
  list(type = "lamC", params = params, body = body)
}

# function application
appC <- function(fun, args) {
  list(type = "appC", fun = fun, args = args)
}


# Runtime Value Definitions

# number value
numV <- function(n) {
  list(type = "numV", n = n)
}

# boolean value
boolV <- function(b) {
  list(type = "boolV", b = b)
}

# string value
strV <- function(s) {
  list(type = "strV", s = s)
}

# closure value
closV <- function(params, body, env) {
  list(type = "closV", params = params, body = body, env = env)
}

# primitive operator value
primV <- function(op) {
  list(type = "primV", op = op)
}
