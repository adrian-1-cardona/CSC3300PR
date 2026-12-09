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

# Checks that evaluating an expression reports the expected DRMG error.
check_interp_error <- function(expr, expected) {
  message <- tryCatch(interp(expr, top_env), error = conditionMessage)
  stopifnot(is.character(message), grepl("DRMG", message, fixed = TRUE),
            grepl(expected, message, fixed = TRUE))
}

# An if evaluates only the selected branch and requires a boolean test.
missing_expr <- idC("missing")
true_if <- ifC(idC("true"), numC(1), missing_expr)
false_if <- ifC(idC("false"), missing_expr, numC(2))
stopifnot(identical(interp(true_if, top_env), numV(1)))
stopifnot(identical(interp(false_if, top_env), numV(2)))
check_interp_error(ifC(numC(0), missing_expr, missing_expr), "if test must be a boolean")

# Builds a primitive application from its name and argument expressions.
prim_call <- function(op, ...) {
  appC(idC(op), list(...))
}

# Arithmetic and comparison, including a comparison used as an if test.
stopifnot(identical(interp(prim_call("+", numC(2), numC(3)), top_env), numV(5)))
stopifnot(identical(interp(prim_call("-", numC(2), numC(3)), top_env), numV(-1)))
stopifnot(identical(interp(prim_call("*", numC(2), numC(3)), top_env), numV(6)))
stopifnot(identical(interp(prim_call("/", numC(1), numC(2)), top_env), numV(0.5)))
stopifnot(identical(interp(prim_call("<=", numC(3), numC(2)), top_env), boolV(FALSE)))
comparison_if <- ifC(prim_call("<=", numC(2), numC(2)), strC("yes"), strC("no"))
stopifnot(identical(interp(comparison_if, top_env), strV("yes")))
check_interp_error(prim_call("/", numC(1), numC(0)), "division by zero")
check_interp_error(prim_call("+", numC(1)), "+ expects two numbers")
check_interp_error(prim_call("+", numC(1), numC(2), numC(3)), "+ expects two numbers")
check_interp_error(prim_call("<=", numC(1), idC("true")), "<= expects two numbers")
check_interp_error(prim_call("+", numC(1), missing_expr), "unbound identifier missing")

# Substring uses zero-based indices and leaves out the stop index.
stopifnot(identical(interp(prim_call("strlen", strC("hello")), top_env), numV(5)))
slice <- prim_call("substring", strC("hello"), numC(1), numC(3))
stopifnot(identical(interp(slice, top_env), strV("el")))
full_slice <- prim_call("substring", strC("hello"), numC(0), numC(5))
stopifnot(identical(interp(full_slice, top_env), strV("hello")))
empty_slice <- prim_call("substring", strC("hello"), numC(5), numC(5))
stopifnot(identical(interp(empty_slice, top_env), strV("")))
check_interp_error(prim_call("strlen", numC(5)), "strlen expects one string")
check_interp_error(prim_call("substring", strC("hello")), "substring expects")
check_interp_error(prim_call("substring", strC("hello"), numC(1.5), numC(3)),
                   "substring indices")
check_interp_error(prim_call("substring", strC("hello"), numC(-1), numC(3)),
                   "substring indices")
check_interp_error(prim_call("substring", strC("hello"), numC(3), numC(1)),
                   "substring indices")
check_interp_error(prim_call("substring", strC("hello"), numC(0), numC(6)),
                   "substring indices")

# Only numbers, strings and booleans of the same kind can compare equal.
stopifnot(identical(interp(prim_call("equal?", numC(3), numC(3)), top_env), boolV(TRUE)))
stopifnot(identical(interp(prim_call("equal?", strC("a"), strC("a")), top_env), boolV(TRUE)))
stopifnot(identical(interp(prim_call("equal?", strC("a"), strC("b")), top_env), boolV(FALSE)))
stopifnot(identical(interp(prim_call("equal?", idC("true"), idC("true")), top_env), boolV(TRUE)))
stopifnot(identical(interp(prim_call("equal?", numC(3), strC("3")), top_env), boolV(FALSE)))
stopifnot(identical(interp(prim_call("equal?", idC("+"), idC("+")), top_env), boolV(FALSE)))
identity_fun <- lamC("x", idC("x"))
same_closure <- appC(lamC("f", prim_call("equal?", idC("f"), idC("f"))), list(identity_fun))
stopifnot(identical(interp(same_closure, top_env), boolV(FALSE)))
check_interp_error(prim_call("equal?", numC(1)), "equal? expects two arguments")

# A primitive can be passed to a function and called through a parameter.
call_op <- lamC("op", appC(idC("op"), list(numC(5), numC(2))))
stopifnot(identical(interp(appC(call_op, list(idC("-"))), top_env), numV(3)))
check_interp_error(appC(numC(5), list()), "cannot apply non-function 5")

# User errors include the serialized value.
check_interp_error(prim_call("error", strC("boom")), 'user-error "boom"')
check_interp_error(prim_call("error", idC("false")), "user-error false")
check_interp_error(prim_call("error", idC("+")), "user-error #<primop>")
check_interp_error(prim_call("error", identity_fun), "user-error #<procedure>")
check_interp_error(prim_call("error"), "error expects one argument")

print("interpreter tests passed!")
