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

  if(expr$type == 'appC'){
    fun <- interp(expr$fun, env)

    #evaluate arguments in caller's environment
    args <- list()
    for(i in seq_along(expr$args)){
      args[[i]] <- interp(expr$args[[i]], env)
    }

    if(fun$type != 'closV'){
        stop("DRMG: expected a closure")
    }

    #adds param bindings to closers environment
    body_env <- extend_env(fun$params, args, fun$env)
    return(interp(fun$body, body_env))
  }
  


  stop("DRMG: unsupported expression")
}


