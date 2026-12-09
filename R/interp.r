source("R/environments.R")

#evaluates an expr using the bindings in env
interp <- function(expr, env){
  #expr$type reads the tag - racket 'match'
  #expr$n/expr$s reads the value of the literal or identifier
  
  if(expr$type == 'numC'){
    return(numV(expr$n))
  }
  
  if(expr$type == 'strC'){
    return(strV(expr$s))
  }
  
  if(expr$type == 'idC'){
    return(lookup(expr$s, env))
  }

  if(expr$type == 'lamC'){
    # saves env where the lam was created
    return(closV(expr$params, expr$body, env))
  }

  if(expr$type == 'ifC'){
    test <- interp(expr$cond, env)
    if(test$type != 'boolV'){
      stop("DRMG: if test must be a boolean, got ", serialize_value(test))
    }

    # Only evaluate the branch selected by the test.
    if(test$b){
      return(interp(expr$then, env))
    }
    return(interp(expr$otherwise, env))
  }

  if(expr$type == 'appC'){
    fun <- interp(expr$fun, env)

    #evaluate arguments in caller's environment
    args <- list()
    for(i in seq_along(expr$args)){
      args[[i]] <- interp(expr$args[[i]], env)
    }

    if(fun$type == 'primV'){
      return(apply_prim(fun$op, args))
    }

    if(fun$type != 'closV'){
      stop("DRMG: cannot apply non-function ", serialize_value(fun))
    }

    #adds param bindings to closers environment
    body_env <- extend_env(fun$params, args, fun$env)
    return(interp(fun$body, body_env))
  }
  


  stop("DRMG: unsupported expression")
}

# Applies a primitive name to a list of evaluated DRMG values.
apply_prim <- function(op, args) {
  if (op %in% c("+", "-", "*", "/", "<=")) {
    if (length(args) != 2 || args[[1]]$type != "numV" || args[[2]]$type != "numV") {
      stop("DRMG: ", op, " expects two numbers")
    }

    a <- as.numeric(args[[1]]$n)
    b <- as.numeric(args[[2]]$n)
    if (op == "+") {
      return(numV(a + b))
    }
    if (op == "-") {
      return(numV(a - b))
    }
    if (op == "*") {
      return(numV(a * b))
    }
    if (op == "/") {
      if (isTRUE(b == 0)) {
        stop("DRMG: division by zero: ", a, " / ", b)
      }
      return(numV(a / b))
    }
    return(boolV(isTRUE(a <= b)))
  }

  if (op == "strlen") {
    if (length(args) != 1 || args[[1]]$type != "strV") {
      stop("DRMG: strlen expects one string")
    }
    return(numV(as.numeric(nchar(args[[1]]$s))))
  }

  if (op == "substring") {
    if (length(args) != 3 || args[[1]]$type != "strV" ||
        args[[2]]$type != "numV" || args[[3]]$type != "numV") {
      stop("DRMG: substring expects a string and two numbers")
    }

    s <- args[[1]]$s
    start <- args[[2]]$n
    end <- args[[3]]$n
    size <- nchar(s)
    if (!is.finite(start) || !is.finite(end) || start != floor(start) ||
        end != floor(end) || start < 0 || end < start || end > size) {
      stop("DRMG: substring indices ", start, " and ", end,
           " must be whole numbers in order between 0 and ", size)
    }

    # DRMG starts counting at 0 and excludes end. R starts at 1 and includes end.
    return(strV(substr(s, start + 1, end)))
  }

  if (op == "equal?") {
    if (length(args) != 2) {
      stop("DRMG: equal? expects two arguments")
    }
    return(boolV(prim_equal(args[[1]], args[[2]])))
  }

  if (op == "error") {
    if (length(args) != 1) {
      stop("DRMG: error expects one argument")
    }
    stop("DRMG: user-error ", serialize_value(args[[1]]))
  }

  stop("DRMG: unknown primitive ", op)
}

# Compares two DRMG values. Only values of the same basic type can be equal.
prim_equal <- function(a, b) {
  if (a$type != b$type) {
    return(FALSE)
  }
  if (a$type == "numV") {
    return(isTRUE(a$n == b$n))
  }
  if (a$type == "boolV") {
    return(identical(a$b, b$b))
  }
  if (a$type == "strV") {
    return(identical(a$s, b$s))
  }
  return(FALSE)
}

# Returns the DRMG text representation of a value for error messages.
serialize_value <- function(value) {
  if (value$type == "numV") {
    return(as.character(value$n))
  }
  if (value$type == "boolV") {
    if (value$b) {
      return("true")
    }
    return("false")
  }
  if (value$type == "strV") {
    return(encodeString(value$s, quote = '"'))
  }
  if (value$type == "closV") {
    return("#<procedure>")
  }
  if (value$type == "primV") {
    return("#<primop>")
  }
  stop("DRMG: unsupported value")
}
