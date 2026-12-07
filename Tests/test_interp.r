source("R/interp.r")

#check literals and identifier lookup
stopifnot(identical(interp(numC(5), list()), numV(5)))
stopifnot(identical(interp(strC("hello"), list()), strV("hello")))

test_env <- list(x = numV(7))
stopifnot(identical(interp(idC("x"), test_env), numV(7)))

#check that the closure saves the binding for x
body <- idC("x")
stopifnot(identical(interp(lamC("y", body), test_env), closV("y", body, test_env)))

#check a call that returns its argument
identity_call <- appC(lamC("x", idC("x")), list(numC(7)))
stopifnot(identical(interp(identity_call, list()), numV(7)))

#check that the closure uses the x it saved
saved_fun <- interp(lamC("y", body), test_env)
caller_env <- list(f = saved_fun, x = numV(9))
saved_call <- appC(idC("f"), list(numC(0)))
stopifnot(identical(interp(saved_call, caller_env), numV(7)))

#check that interp can look up the built-in boolean values
stopifnot(identical(interp(idC("true"), top_env), boolV(TRUE)))
stopifnot(identical(interp(idC("false"), top_env), boolV(FALSE)))

#check that the argument uses the caller's binding for x
arg_fun <- interp(lamC("arg", idC("arg")), test_env)
arg_env <- list(f = arg_fun, x = numV(9))
arg_call <- appC(idC("f"), list(idC("x")))
stopifnot(identical(interp(arg_call, arg_env), numV(9)))

print("interpreter tests passed!")
