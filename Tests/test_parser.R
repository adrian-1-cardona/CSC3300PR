source("R/parser.R")

# checks that expr throws an error whose message matches pattern
expect_error <- function(expr, pattern) {
  msg <- tryCatch({ expr; NULL }, error = function(e) conditionMessage(e))
  if (is.null(msg)) stop("expected an error matching '", pattern, "' but none was thrown")
  if (!grepl(pattern, msg)) stop("error '", msg, "' did not match '", pattern, "'")
}

# reader tests
stopifnot(identical(read_sexp("7"), 7))
stopifnot(identical(read_sexp("-3.5"), -3.5))
stopifnot(identical(read_sexp("\"abc\""), "abc"))
stopifnot(identical(read_sexp("\"a\\\"b\""), "a\"b"))
stopifnot(identical(read_sexp("x"), as.name("x")))
stopifnot(identical(read_sexp("-"), as.name("-")))
stopifnot(identical(read_sexp("{f 1 [a b]}"),
                    list(as.name("f"), 1, list(as.name("a"), as.name("b")))))
stopifnot(identical(read_sexp("{}"), list()))
expect_error(read_sexp("{+ 1 2"), "DRMG.*missing closing")
expect_error(read_sexp("{+ 1 2]"), "DRMG.*mismatched")
expect_error(read_sexp("1 2"), "DRMG.*after expression")
expect_error(read_sexp("\"abc"), "DRMG.*unterminated")

# parse_input_params tests
stopifnot(identical(parse_input_params(list(as.name("a"), as.name("b")), list()), c("a", "b")))
stopifnot(identical(parse_input_params(list(), list()), character(0)))
expect_error(parse_input_params(list(as.name("a"), 3), list()), "DRMG.*invalid")
expect_error(parse_input_params(list(as.name("in")), list()), "DRMG.*invalid")
expect_error(parse_input_params(list(as.name("x"), as.name("x")), list()), "DRMG.*duplicate")

# parse tests
p <- function(s) parse(read_sexp(s))
stopifnot(identical(p("7"), numC(7)))
stopifnot(identical(p("\"abc\""), strC("abc")))
stopifnot(identical(p("x"), idC("x")))
expect_error(p("if"), "DRMG.*keyword")
stopifnot(identical(p("{if true 1 2}"), ifC(idC("true"), numC(1), numC(2))))
expect_error(p("{if 1 2}"), "DRMG.*malformed if")
stopifnot(identical(p("{% a b -> 3}"), lamC(c("a", "b"), numC(3))))
stopifnot(identical(p("{% -> 3}"), lamC(character(0), numC(3))))
expect_error(p("{% x 1}"), "DRMG.*malformed function")
expect_error(p("{% x x -> 1}"), "DRMG.*duplicate")
expect_error(p("{% if -> 1}"), "DRMG.*invalid")
stopifnot(identical(p("{local [z = 1] in z}"),
                    appC(lamC("z", idC("z")), list(numC(1)))))
expect_error(p("{local [x 1] in x}"), "DRMG.*malformed local")
expect_error(p("{local [x = 1] x}"), "DRMG.*malformed local")
expect_error(p("{local [x = 1] [x = 2] in x}"), "DRMG.*duplicate")
stopifnot(identical(p("{f 1}"), appC(idC("f"), list(numC(1)))))
stopifnot(identical(p("{f}"), appC(idC("f"), list())))
expect_error(p("{}"), "DRMG.*malformed expression")

# top_interp tests
stopifnot(top_interp("{- {* 4 5} {/ 9 3}}") == "17")
stopifnot(top_interp("{if {<= 10 3} \"small\" \"big\"}") == "\"big\"")
stopifnot(top_interp("{local [a = {* 3 3}] [b = 5] in {- a b}}") == "4")
stopifnot(top_interp("{local [mult = {% x -> {% y -> {* x y}}}] in {{mult 6} 7}}") == "42")
stopifnot(top_interp("{local [- = +] in {- 10 5}}") == "15")
stopifnot(top_interp("{substring \"hello :)\" 1 8}") == "\"ello :)\"")
stopifnot(top_interp("{equal? {% x -> x} {% x -> x}}") == "false")
stopifnot(top_interp("{local [f = strlen] in f}") == "#<primop>")
stopifnot(top_interp("{% x -> x}") == "#<procedure>")
stopifnot(top_interp("true") == "true")
expect_error(top_interp("{local [g = {% -> y}] in {local [y = 10] in {g}}}"), "DRMG.*unbound")
expect_error(top_interp("{error 42}"), "DRMG.*user-error.*42")
expect_error(top_interp("{if 1 2 3}"), "DRMG.*boolean")
expect_error(top_interp("{3 4}"), "DRMG.*non-function")
expect_error(top_interp("{/ 1 0}"), "DRMG.*division by zero")

print("All parser and top_interp tests passed!")
