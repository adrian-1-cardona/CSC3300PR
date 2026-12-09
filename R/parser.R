source("R/interp.r")

number_pattern <- "^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?$"
open_to_close <- c("(" = ")", "[" = "]", "{" = "}")

# splits source text into tokens tagged paren, string, or atom
tokenize <- function(text) {
  chars <- strsplit(text, "")[[1]]
  n <- length(chars)
  tokens <- list()
  i <- 1
  while (i <= n) {
    c <- chars[i]
    if (grepl("\\s", c)) {
      i <- i + 1
    } else if (c == ";") {
      # comment runs to end of line
      while (i <= n && chars[i] != "\n") i <- i + 1
    } else if (c %in% c("(", ")", "[", "]", "{", "}")) {
      tokens[[length(tokens) + 1]] <- list(kind = "paren", value = c)
      i <- i + 1
    } else if (c == '"') {
      buf <- character(0)
      i <- i + 1
      closed <- FALSE
      while (i <= n) {
        c <- chars[i]
        if (c == '"') {
          closed <- TRUE
          i <- i + 1
          break
        }
        if (c == "\\") {
          if (i == n) break
          nxt <- chars[i + 1]
          buf <- c(buf, switch(nxt, "n" = "\n", "t" = "\t", nxt))
          i <- i + 2
        } else {
          buf <- c(buf, c)
          i <- i + 1
        }
      }
      if (!closed) stop("DRMG: unterminated string literal")
      tokens[[length(tokens) + 1]] <- list(kind = "string", value = paste(buf, collapse = ""))
    } else {
      start <- i
      while (i <= n && !grepl("\\s", chars[i]) &&
             !(chars[i] %in% c("(", ")", "[", "]", "{", "}", '"', ";"))) {
        i <- i + 1
      }
      word <- paste(chars[start:(i - 1)], collapse = "")
      tokens[[length(tokens) + 1]] <- list(kind = "atom", value = word)
    }
  }
  tokens
}

# reads exactly one s-expression from source text
read_sexp <- function(text) {
  tokens <- tokenize(text)
  pos <- 1

  read_one <- function() {
    if (pos > length(tokens)) stop("DRMG: unexpected end of input")
    tok <- tokens[[pos]]
    pos <<- pos + 1

    if (tok$kind == "string") return(tok$value)
    if (tok$kind == "atom") {
      if (grepl(number_pattern, tok$value)) return(as.numeric(tok$value))
      return(as.name(tok$value))
    }
    if (tok$value %in% names(open_to_close)) {
      close <- open_to_close[[tok$value]]
      items <- list()
      repeat {
        if (pos > length(tokens)) stop("DRMG: missing closing ", close)
        nxt <- tokens[[pos]]
        if (nxt$kind == "paren" && !(nxt$value %in% names(open_to_close))) {
          if (nxt$value != close) {
            stop("DRMG: mismatched brackets, expected ", close, " got ", nxt$value)
          }
          pos <<- pos + 1
          return(items)
        }
        items[[length(items) + 1]] <- read_one()
      }
    }
    stop("DRMG: unexpected ", tok$value)
  }

  result <- read_one()
  if (pos <= length(tokens)) stop("DRMG: unexpected input after expression")
  result
}

reserved_words <- c("if", "=", "local", "%", "->", "in")

# is x the symbol named s?
is_sym <- function(x, s) {
  is.name(x) && as.character(x) == s
}

# is x a reserved symbol?
is_reserved <- function(x) {
  is.name(x) && as.character(x) %in% reserved_words
}

# converts an s-expression back to text for error messages (like Racket ~e)
sexp_to_string <- function(sexp) {
  if (is.name(sexp)) return(as.character(sexp))
  if (is.character(sexp)) return(encodeString(sexp, quote = '"'))
  if (is.numeric(sexp)) return(as.character(sexp))
  if (is.list(sexp)) {
    parts <- vapply(sexp, sexp_to_string, character(1))
    return(paste0("{", paste(parts, collapse = " "), "}"))
  }
  "<unknown>"
}

# validates a list of parameter names: each must be a non-reserved symbol,
# with no duplicates. returns a character vector of names
parse_input_params <- function(names, whole_exp) {
  result <- character(0)
  for (name in names) {
    if (!is.name(name) || is_reserved(name)) {
      stop("DRMG: invalid identifier: ", sexp_to_string(name),
           " in ", sexp_to_string(whole_exp))
    }
    s <- as.character(name)
    if (s %in% result) {
      stop("DRMG: duplicate identifier: ", s, " in ", sexp_to_string(whole_exp))
    }
    result <- c(result, s)
  }
  result
}

# is sexp a well-formed local clause [id = expr]?
is_local_clause <- function(clause) {
  is.list(clause) && length(clause) == 3 && is_sym(clause[[2]], "=")
}

parse <- function(sexp) {
  if (is.numeric(sexp)) return(numC(sexp))
  if (is.character(sexp)) return(strC(sexp))

  if (is.name(sexp)) {
    if (is_reserved(sexp)) {
      stop("DRMG: keyword ", as.character(sexp), " used as an identifier")
    }
    return(idC(as.character(sexp)))
  }

  if (!is.list(sexp) || length(sexp) == 0) {
    stop("DRMG: malformed expression: ", sexp_to_string(sexp))
  }

  head <- sexp[[1]]
  n <- length(sexp)

  # {if test then else}
  if (is_sym(head, "if")) {
    if (n != 4) {
      stop("DRMG: malformed if: expects {if test then else}: ", sexp_to_string(sexp))
    }
    return(ifC(parse(sexp[[2]]), parse(sexp[[3]]), parse(sexp[[4]])))
  }

  # {% id* -> body}
  if (is_sym(head, "%")) {
    if (n < 3 || !is_sym(sexp[[n - 1]], "->")) {
      stop("DRMG: malformed function: expects {% id* -> body}: ", sexp_to_string(sexp))
    }
    params <- if (n > 3) sexp[2:(n - 2)] else list()
    return(lamC(parse_input_params(params, sexp), parse(sexp[[n]])))
  }

  # {local [id = expr]* in body}  desugars to  {{% id* -> body} expr*}
  if (is_sym(head, "local")) {
    clauses <- if (n > 3) sexp[2:(n - 2)] else list()
    if (n < 3 || !is_sym(sexp[[n - 1]], "in") ||
        !all(vapply(clauses, is_local_clause, logical(1)))) {
      stop("DRMG: malformed local: expects {local [id = expr]* in body}: ",
           sexp_to_string(sexp))
    }
    names <- lapply(clauses, function(cl) cl[[1]])
    rhs <- lapply(clauses, function(cl) parse(cl[[3]]))
    return(appC(lamC(parse_input_params(names, sexp), parse(sexp[[n]])), rhs))
  }

  # {fun arg*}
  appC(parse(head), lapply(sexp[-1], parse))
}

top_interp <- function(source) {
  serialize_value(interp(parse(read_sexp(source)), top_env))
}
