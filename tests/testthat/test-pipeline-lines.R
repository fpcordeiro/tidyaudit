# The lines of a block: what they make their tables from, and that they run as they would.

two <- c("a <- data.frame(id = 1:12, g = c('p', 'q', 'r'), v = 1:12 / 7)",
         "b <- data.frame(id = 1:12, g = c('p', 'q', 'r'), v = 12:1 / 7)")

# For every table that held the name: what it was made from. A table goes by its name, a step
# without one by its function. What the code only names stands in brackets.
links <- function(audit, name) {
  expect_length(audit$notes, 0L)
  called <- function(id) audit$nodes[[id]]$name %||% audit$nodes[[id]]$op
  tables <- Filter(function(n) identical(n$name, name), audit$nodes)
  vapply(tables, function(n) {
    from <- vapply(unlist(n$parents), called, "")
    ref <- n$roles == "ref"
    from[ref] <- paste0("(", from[ref], ")")
    paste(from, collapse = ", ")
  }, "", USE.NAMES = FALSE)
}

test_that("a table in a block comes from what the line that made it names", {
  given <- c(
    "{ t <- b[1:3, ]; k <- 2 }" = "(b)",
    "{ t = b[1:3, ] }" = "(b)",
    "{ t <- t[order(-t$v), ]; k <- 2 }" = "t",
    "{ t <- cbind(t, h = b$v[1:5]) }" = "t, (b)",
    "if (nrow(t) > 2) { x <- b[b$id > 3, ]; x$w <- 1; t <- x }" = "(b)",
    "if (nrow(t) > 9) t <- b[1:3, ] else t <- t[-1, ]" = "t",
    "if (nrow(t) > 9) t <- b[1:3, ] else if (nrow(t) > 2) { t <- a[1:2, ] }" = "(a)",
    "tryCatch({ t <- b[1:3, ]; k <- 2 }, error = function(e) NULL)" = "(b)",
    "try({ t <- b[1:3, ]; stop('here') }, silent = TRUE)" = "(b)",
    "try({ k <- 2; t <- stop('here') }, silent = TRUE)" = NA,
    "suppressWarnings({ t <- b[as.integer(c('1', 'x')), ]; k <- 2 })" = "(b)",
    "suppressWarnings(suppressMessages({ t <- b[1:3, ]; k <- 2 }))" = "(b)",
    "{ try(t <- b[1:3, ], silent = TRUE); k <- 2 }" = "(b)",
    "{ tryCatch(error = identity, expr = (t <- b[1:3, ])); k <- 2 }" = "(b)",
    "{ try(suppressWarnings(t <- b[1:3, ])); k <- 2 }" = "(b)",
    "{ t <- data.frame(id = 1:4); k <- 2 }" = "",
    "{ t <- head(dplyr::filter(b, id > 2), 4); k <- 2 }" = "filter",
    "{ t <- dplyr::filter(b, id > 2); t$w <- 1; k <- 2 }" = "filter",
    "{ x <- b; x$w <- 1; t <- x[x$w > 0, ] }" = "(b)",
    "{ x <- rbind(a[1:2, ], b[1:2, ]); t <- x[x$id > 1, ]; k <- 2 }" = "(a), (b)",
    "{ x <- a[1:2, ]; t <- x <- b[1:3, ] }" = "(b)",
    "{ x <- t <- b[1:3, ]; k <- 2 }" = "(b)",
    "{ t <- data.frame(id = a$id + 1, d = a$v - b$v); k <- 2 }" = "(a), (b)",
    "{ t <- b[1:3, ]; t <- t[, c('id', 'g')]; t <- t[]; k <- 2 }" = "(b)",
    "if (nrow(t <- b[1:3, ]) > 1) k <- 2" = "(b)",
    # A block can give the value.
    "t <- if (nrow(t) > 9) a[1:3, ] else b[1:3, ]" = "(b)",
    "t <- if (nrow(t) > 9) a else if (nrow(t) > 2) { x <- b; x$w <- 1; x[1:3, ] } else t" = "(b)",
    "t <- { n <- dplyr::count(a, g); x <- b[1:3, ]; x[1:2, ] }" = "(b)",
    "{ t <- tryCatch({ x <- t; t <- b[1:3, ]; t[1:2, ] }, error = function(e) NULL); k <- 2 }" = "(b)",
    "t <- tryCatch({ n <- dplyr::count(a, g); x <- dplyr::filter(b, id > 2); x[1:3, ] }, error = identity)" = "x",
    "t <- suppressWarnings(try({ x <- b[1:3, ]; x <- x[1:2, ] }))" = "(b)",
    "x <- t <- if (nrow(t) > 9) a[1:3, ] else b[1:3, ]" = "(b)",
    "t$w <- if (nrow(t) > 9) a$v[1:5] else b$v[1:5]" = "t, (a), (b)",
    # Not one with a `finally`, whose error gives the whole call.
    "{ t <- tryCatch({ t <- b[1:3, ]; t[1:2, ] }, finally = NULL); k <- 2 }" = "(b)",
    # The same lines at the top.
    "t <- b[1:3, ]" = "(b)",
    "(t <- b[1:3, ])" = "(b)",
    "suppressWarnings(t <- b[1:3, ])" = "(b)",
    "try(suppressWarnings(t <- b[1:3, ]))" = "(b)",
    "x <- t <- b[1:3, ]" = "(b)",
    "t <- t[order(-t$v), ]" = "t",
    "t <- head(dplyr::filter(b, id > 2), 4)" = "filter",
    "t <- local({ t <- dplyr::filter(b, id > 2); t[1:3, ] })" = "filter"
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "t <- a[1:5, ]", code))
    expect_identical(links(audit, "t"), c("(a)", if (!is.na(given[[code]])) given[[code]]), label = code)
  }
})

test_that("in a loop each turn has its own tables", {
  turn <- "n <- dplyr::count(t, g)"
  given <- c(
    "t <- a[a$id > k, ]; %s" = "(a)",
    "t <- a[a$id > k, ]; t <- t[order(-t$v), ]; t$w <- 1; %s" = "(a)",
    "if (k > 9) t <- b else t <- a[a$id > k, ]; %s" = "(a)",
    "t <- data.frame(id = k, g = letters[k]); %s" = "",
    "t <- data.frame(id = a$id[k], g = letters[k]); %s" = "(a)",
    "t <- tryCatch({ x <- a[a$id > k, ]; x[1:2, ] }, error = function(e) NULL); %s" = "(a)",
    "t <- tryCatch({ t <- a[a$id > k, ]; t[1:2, ] }, error = function(e) NULL); %s" = "(a)",
    "t <- if (k > 9) b else a[a$id > k, ]; %s" = "(a)",
    # A step of the line's own counts for more than the table of the turn before.
    "t <- tools$cut(dplyr::filter(a, id > k)); %s" = "filter",
    "t <- dplyr::filter(a, id > a$id[k]); t <- t[1:2, ]; %s" = "filter",
    # A function can have a variable of its own by that name.
    "own <- function(d) { t <- d[1:3, ]; t }; t <- own(a); %s" = "(a)",
    "own <- function(i) { t <- a[i, ]; t }; t <- own(1:3); %s" = "(a)",
    "t <- do.call(rbind, lapply(1:2, function(i) { t <- a[i:k, ]; t })); %s" = "(a)",
    "t <- rbind(do.call(rbind, lapply(1:2, function(i) { t <- a[i, ]; t })), t); %s" = "t, (a)",
    "t <- rbind(local({ t <- a[k, ]; t }), t); %s" = "t, (a)",
    "own <- function(d) { for (t in 1:3) d <- d[-1, ]; t <- dplyr::filter(d, id > 5); t[1:3, ] }; t <- own(a); %s" =
      "filter, (a)",
    # A handler that leaves no table is not in doubt.
    "tryCatch({ t <- a[a$id > k, ]; t <- t[1:2, ] }, error = function(e) t <<- NULL); %s" = "(a)"
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "tools <- list(cut = function(d) d[1:3, ])", "t <- b[1:2, ]",
                      sprintf("for (k in 1:3) { %s }", sprintf(code, turn))))
    expect_identical(links(audit, "t"), c("(b)", rep(given[[code]], 3L)), label = code)
  }
  # A loop goes through the parts of a table.
  audit <- pl_run(c(two, "for (part in split(a, a$g)) n <- dplyr::count(part, g)"))
  expect_identical(links(audit, "part"), rep("(a)", 3L))
  # Each of these is one of two, and only where the list has a name does the code say which.
  given <- list("for (d in list(a[1:3, ], b[1:3, ]))" = c("", ""),
                "both <- list(a[1:3, ], b[1:3, ]); for (d in both)" = c("(a)", "(b)"))
  for (code in names(given)) {
    audit <- pl_run(c(two, paste(code, "{ t <- d[1:2, ]; n <- dplyr::count(t, g) }")))
    expect_identical(links(audit, "t"), given[[code]], label = code)
  }
  # A helper is another one in the next turn.
  audit <- pl_run(c(two, "for (k in 1:2) { if (k == 1) pick <- function(i) a[i, ] else pick <- function(i) b[i, ]",
                    "t <- pick(1:3); n <- dplyr::count(t, g) }"))
  expect_identical(links(audit, "t"), c("(a)", "(b)"))
  audit <- pl_run(c(two, "{ pick <- function(i, d = a) d[i, ]; t <- pick(1:3); n <- dplyr::count(t, g)",
                    "formals(pick)$d <- quote(b); t <- pick(1:3) }"))
  expect_identical(links(audit, "t"), c("(a)", "(b)"))
  # Two branches take turns.
  audit <- pl_run(c(two, "for (k in 1:4) { if (k %% 2 == 0) t <- a[a$id > k, ] else t <- b[b$id > k, ]",
                    turn, "}"))
  expect_identical(links(audit, "t"), c("(b)", "(a)", "(b)", "(a)"))
  # The files of two variables are not mixed up.
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  audit <- pl_in_dir(dir, pl_run(c(two, "write.csv(a, 'x.csv', row.names = FALSE)",
                                   "write.csv(b, 'y.csv', row.names = FALSE)",
                                   "if (TRUE) { x <- read.csv('x.csv'); x <- x[x$id > 2, ]",
                                   "y <- read.csv('y.csv'); y <- y[y$id > 3, ] }")))
  read <- function(name) audit$nodes[[pl_named(audit, name)$parents]]$call
  expect_identical(read("x"), "read.csv(\"x.csv\")")
  expect_identical(read("y"), "read.csv(\"y.csv\")")
})

test_that("what is collected in a loop comes from the steps that gave it", {
  given <- c(
    "for (k in 1:3) out <- rbind(out, dplyr::filter(a, id > k))" = "filter, filter, filter",
    "for (k in 1:3) { part <- dplyr::filter(a, id > k); part$k <- k; out <- rbind(out, part) }" =
      "filter, filter, filter",
    "for (k in 1:3) parts[[k]] <- dplyr::filter(a, id > k); out <- do.call(rbind, parts)" =
      "filter, filter, filter",
    "for (k in 1:3) { n <- dplyr::count(b, g); out <- rbind(out, a[k, ]) }" = "(a)",
    "for (k in 1:3) if (k == 1) out <- dplyr::filter(a, id > k) else out <- rbind(out, dplyr::filter(b, id > k))" =
      "filter, filter, filter",
    # Of a loop that begins anew in each turn, the last one counts.
    "for (k in 1:3) out <- head(dplyr::filter(a, id > k), 3)" = "filter",
    "while (k < 3) { k <- k + 1; out <- head(dplyr::filter(a, id > k), 3) }" = "filter",
    "repeat { k <- k + 1; out <- head(dplyr::filter(a, id > k), 3); if (k > 2) break }" = "filter",
    "for (k in 1:3) { out <- head(dplyr::filter(a, id > k), 3); if (k == 2) next; out$w <- 1 }" = "filter",
    # What the condition of a loop asks is no step of the line before.
    "while (nrow(dplyr::filter(a, id > k)) > 9) { k <- k + 1; out <- rbind(out, b[k, ]) }" = "(b)",
    "while (nrow(d <- dplyr::filter(a, id > k)) > 9) { k <- k + 1; out <- rbind(out, d) }" =
      "filter, filter, filter",
    # By way of a vector.
    "for (k in 1:3) { d <- dplyr::filter(a, id > k); m <- tapply(d$v, d$g, mean); out <- rbind(out, data.frame(m = m)) }" =
      "(filter), (filter), (d)",
    "x <- NULL; for (k in 1:3) { d <- dplyr::filter(a, id > k); x <- c(x, d$v) }; out <- data.frame(x = x)" =
      "(filter), (filter), (d)",
    "for (g in unique(a$g)) { d <- dplyr::filter(a, g == !!g); m <- mean(d$v); out <- rbind(out, data.frame(g, m)) }" =
      "(filter), (filter), (d)",
    # In a list or an environment.
    "for (k in 1:3) parts$all <- rbind(parts$all, dplyr::filter(a, id > k)); out <- parts$all" =
      "filter, filter, filter",
    "e <- new.env(); for (k in 1:3) { d <- dplyr::filter(a, id > k); e$all <- rbind(e$all, d[1:3, ]) }; out <- e$all" =
      "filter, filter, d",
    "for (k in 1:3) parts[[k]] <- dplyr::filter(a, id > k); for (d in parts) out <- rbind(out, d[1:2, ])" =
      "filter, filter, d",
    "for (k in 1:3) parts[[k]] <- dplyr::filter(a, id > k); for (k in 1:3) parts[[k]] <- parts[[k]][1:2, ]; out <- parts[[2]]" =
      "filter",
    "for (n in c('p', 'q')) parts[[n]] <- dplyr::filter(a, g == n); for (n in names(parts)) parts[[n]] <- parts[[n]][1:2, ]; out <- parts$q" =
      "filter",
    "e <- new.env(); for (k in 1:3) { all <- e$all; e$all <- rbind(all, dplyr::filter(a, id > k)) }; out <- e$all" =
      "filter, filter, filter",
    "parts <- list(a = a); for (k in 1:3) parts$all <- rbind(parts$all, dplyr::filter(b, id > k)); out <- parts$all" =
      "filter, filter, filter",
    "for (k in 1:3) parts[[k]] <- rbind(a[k, ], b[k, ]); out <- parts[[3]][1, ]" = "(a), (b)",
    "for (k in 1:3) { change(out); d <- dplyr::filter(a, id > k); out <- rbind(out, d) }" = "filter, filter, d"
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "change <- function(d) assign('out', d[-1, ], envir = parent.frame())",
                      "out <- NULL", "parts <- list()", "k <- 0", "{", code, "}"))
    expect_identical(links(audit, "out"), given[[code]], label = code)
  }
})

test_that("a table can come from a list of tables that was made before", {
  given <- c(
    "parts <- lapply(1:2, function(k) dplyr::filter(b, id > k)); t <- do.call(rbind, parts)" = "filter, filter",
    "for (k in 1:2) parts[[k]] <- dplyr::filter(b, id > k); t <- do.call(rbind, parts)" = "filter, filter",
    "{ x <- vector('list', 2); x[[1]] <- a[1:2, ]; x[[2]] <- b[1:2, ]; t <- do.call(rbind, x) }" = "(a), (b)",
    "parts <- lapply(split(b, b$g), function(d) d[1:2, ]); t <- do.call(rbind, parts)" = "(b)",
    "parts <- split(b, b$g); t <- parts$p[1:3, ]" = "(b)",
    "parts <- list(a = a, b = b); t <- parts$b[1:3, ]" = "(b)",
    "parts <- list(a = a, b = b); t <- parts[['b']][1:3, ]" = "(b)",
    "parts <- list(a = a, b = b); k <- 2; t <- parts[[k]][1:3, ]" = "(b)",
    "parts <- list(last = b); t <- parts$la[1:3, ]" = "(b)",
    "parts <- list(last = b); t <- rbind(parts[['la']], a[1, ])" = "(a)",
    "`$.odd` <- function(x, name) .subset2(x, 'b'); parts <- structure(list(a = a, b = b), class = 'odd'); t <- parts$a[1:3, ]" =
      "(a), (b)",
    "parts <- list2env(list(a = a, b = b)); k <- 'b'; t <- parts[[k]][1:3, ]" = "(b)",
    "parts <- list(a = a, rows = 1:3); t <- b[parts$rows, ]" = "(b)",
    # Which one of several it is, nobody can tell.
    "parts <- list(a = a, b = b); t <- parts[[length(parts)]][1:3, ]" = "",
    "parts <- lapply(1:3, function(k) dplyr::filter(b, id > k)); t <- do.call(rbind, parts[-1])" = "",
    "parts <- lapply(1:2, function(k) cut_it(dplyr::filter(b, id > k))); for (t in parts[1]) k <- 2" = "",
    "parts <- list(x = list(a = a, b = b)); k <- c('x', 'b'); t <- parts[[k]][1:3, ]" = "",
    "parts <- lapply(list(a, b), function(d) list(top = d[1:3, ])); t <- parts[[1]]$top" = "",
    # A list with a class is one thing: a test, a model.
    "test <- t.test(a$v, b$v); t <- data.frame(p = test$p.value)" = "(a), (b)"
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "cut_it <- function(d) d[1:3, ]", "parts <- list()", "t <- a[1:5, ]", code))
    expect_identical(links(audit, "t"), c("(a)", given[[code]]), label = code)
  }
})

test_that("a table that is no longer in a list counts no more", {
  given <- c(
    "parts$a <- NULL" = "(b)",
    "parts[[2]] <- NULL" = "(a)",
    "parts <- head(parts, 1)" = "(a)",
    "parts <- rev(parts)" = "(b), (a)",
    "parts$a <- b[1, ]" = "(b)",
    "parts[c('a', 'b')] <- list(a[1, ], a[2, ])" = "(a)",
    "parts$a <- data.frame(id = 1, g = 'p', v = 2)" = "(b)",
    "parts$a <- get('a')[1, ]" = "(b)",
    "parts <- c(parts['a'], list(a[1, ]))" = "(a)",
    "parts <- list(a[1, ])" = "(a)",
    "parts <- Filter(nrow, parts)" = "(a), (b)",
    "parts <- within(parts, rm(b))" = "(a)",
    "e <- list2env(parts); rm('b', envir = e); e$a <- a[1, ]; parts <- as.list(e)" = "(a)",
    "e <- list2env(parts); rm('b', envir = e); parts <- as.list(e)" = "(a)",
    "e <- list2env(parts); rm('b', envir = e); cut_in(e, 'a'); parts <- as.list(e)" = "",
    "e <- list2env(parts); cut_in(e, 'a'); parts <- as.list(e)" = "(a), (b)",
    # In one line nobody can tell which one it leaves out.
    "parts <- lapply(head(parts, 1), cut_it)" = "",
    "parts <- lapply(Filter(function(d) d$v[1] < 1, parts), cut_it)" = "",
    # All that a function is given counts.
    "parts <- first(parts)" = "(a), (b)"
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "cut_it <- function(d) d[1:3, ]", "first <- function(x) lapply(x[1], cut_it)",
                      "cut_in <- function(e, n) e[[n]] <- e[[n]][1:3, ]",
                      "parts <- list(a = a, b = b)", code,
                      "t <- do.call(rbind, parts)"))
    expect_identical(links(audit, "t"), given[[code]], label = code)
  }
  # Here nobody can tell which is made from which. All of them count while they are all there.
  given <- c(
    "k <- 2" = "(a), (b)",
    "parts$new <- a[1, ]" = "(a), (b)",
    "parts$n <- 5; parts$n <- NULL" = "(a), (b)",
    "parts[[1]] <- parts[[1]][1:2, ]" = "(a), (b)",
    "parts[[1]]$w <- 1" = "(a), (b)",
    "for (n in names(parts)) { d <- parts[[n]]; d$n <- n; parts[[n]] <- d }" = "(a), (b)",
    "parts[[1]] <- dplyr::filter(parts[[1]], v > 0)" = "filter, (a), (b)",
    "parts[[1]] <- NULL" = "",
    "parts <- parts[1]" = "",
    "parts <- Filter(nrow, parts)" = "(a), (b)",
    "parts <- within(parts, rm(y))" = "",
    "parts[[1]] <- data.frame(id = 1, g = 'p', v = 2)" = "",
    "parts[[1]] <- dplyr::filter(a, id > 2)" = "filter",
    # What is not a table counts, and so does what is not looked at any more.
    "parts <- list(a[1:3, ], list(id = b$id[1:3]))" = "(a), (b)",
    "parts <- rep(list(a[1:3, ]), 200); parts[[201]] <- b" = "(a), (b)"
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "ids <- function(d) d['id']", "parts <- lapply(list(x = a, y = b), function(d) d[1:3, ])",
                      code, "t <- do.call(rbind, lapply(parts, ids))"))
    expect_identical(links(audit, "t"), given[[code]], label = code)
  }
})

test_that("the table in a list with a label gives way to another one", {
  given <- c(
    "st$data <- b[1:4, ]" = "(b)",
    "st$label <- 'y'; st$data <- b[1:4, ]" = "(b)",
    "st$data <- NULL; st$data <- b[1:4, ]" = "(b)",
    "st$data <- st$data[1:4, ]" = "(a)",
    "for (d in list(a[1:3, ], b)) st$data <- d" = "(b)",
    "st <- list2env(st); st$data <- b[1:4, ]" = "(b)"
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "run <- function(st) { d <- st$data[1:3, ]; d$label <- st$label; d }",
                      "st <- list(label = 'x', data = a[1:5, ])", code, "t <- run(st)"))
    expect_identical(links(audit, "t"), given[[code]], label = code)
  }
})

test_that("of several tables in one `list()` each comes from what its argument names", {
  given <- c(
    "l <- list(x = dplyr::filter(a, id > 2), y = data.frame(id = 1:3)); t <- rbind(b['id'], l$y)" = "(b)",
    "l <- list(x = cut_it(a), y = data.frame(id = 1:3)); t <- rbind(b['id'], l$y)" = "(b)",
    "l <- list(x = cut_it(a), y = data.frame(id = 1:3)); t <- l$x[1:2, ]" = "(a)",
    "l <- list(x = a, y = a[a$id > 2, ], z = b); t <- l$y[1:2, ]" = "(a)",
    "l <- list(x = a, y = a[a$id > 2, ], z = b); t <- l$z[1:2, ]" = "(b)",
    "l <- list(x = head(dplyr::filter(a, id > 2), 3), y = head(dplyr::select(b, id), 3)); t <- l$y[1:2, , drop = FALSE]" =
      "select",
    # A helper that uses a table without being given it, or has steps of its own.
    "l <- list(x = of_b(1:3), y = a[1:3, ]); t <- l$x[1:2, ]" = "(b)",
    "l <- list(x = of_b(1:3), y = a[1:3, ]); t <- l$y[1:2, ]" = "(a)",
    "l <- list(x = low(a), y = b[1:3, ]); t <- l$x[1:2, ]" = "filter",
    # A list with the table and a part of it.
    "both <- function(d) list(x = d, y = d[1:3, ]); l <- both(dplyr::filter(a, id > 2)); t <- l$y[1:2, ]" = "filter",
    "l <- dplyr::lst(x = cut_it(a), y = data.frame(id = 1:3)); t <- rbind(b['id'], l$y)" = "(b)",
    "l <- setNames(list(cut_it(a), data.frame(id = 1:3)), c('x', 'y')); t <- rbind(b['id'], l$y)" = "(b)",
    # Here it can be one or the other.
    "l[c('b', 'a')] <- list(a[1:3, ], b[1:3, ]); t <- l$a[1:2, ]" = "",
    "l <- list(x = a, y = Find(nrow, l)[1:3, ]); t <- l$y[1:2, ]" = "",
    "l <- fix(l, 'b'); t <- l$b[1:2, ]" = "",
    "l <- fix(l, 'b'); t <- l$a[1:2, ]" = "(a)",
    "l <- list(x = low(a), y = low(b)); t <- l$y[1:2, ]" = "",
    "l <- list(x = a, y = l$b[1:3, ]); t <- l$y[1:2, ]" = "",
    "l <- list(x = get('a')[1:3, ], y = data.frame(id = 1:3)); t <- rbind(b['id'], l$y)" = "(b)"
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "cut_it <- function(d) d[1:3, ]", "of_b <- function(i) b[i, ]",
                      "low <- function(d) { d <- dplyr::filter(d, id > 2); d[1:3, ] }",
                      "fix <- function(l, n) { l[[n]] <- l[[n]][1:4, ]; l }",
                      "l <- list(a = a[1:5, ], b = b[1:5, ])", code))
    expect_identical(links(audit, "t"), given[[code]], label = code)
  }
  # Three dots can be any number of them.
  several <- function(...) pl_run(c("l <- list(...)", "t <- l[[2]][1:2, ]"), env = environment())
  expect_identical(links(several(mtcars, iris), "t"), "")
})

test_that("what a function does to an environment is not put down to the next line", {
  given <- c(
    "t <- e$y[1:2, ]" = "(b)",
    "t <- e$x[1:2, ]" = "",
    "e$z <- b[1:4, ]; t <- e$z[1:2, ]" = "(b)",
    "e$z <- b[1:4, ]; t <- e$x[1:2, ]" = "",
    "e$z <- dplyr::filter(b, id > 2); t <- e$x[1:2, ]" = "",
    "e$z <- rbind(a[1, ], b[1, ]); t <- e$z[1:2, ]" = "(a), (b)",
    "e$y$w <- b$v[1:5]; t <- e$x[1:2, ]" = "",
    "for (n in c('p', 'q')) e[[n]] <- b[b$g == n, ]; t <- e$q[1:2, ]" = "(b)"
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "cut_in <- function(e, n) e[[n]] <- e[[n]][1:3, ]",
                      "e <- new.env()", "e$x <- a[1:5, ]", "e$y <- b[1:5, ]", "cut_in(e, 'x')", code))
    expect_identical(links(audit, "t"), given[[code]], label = code)
  }
})

test_that("a table that is changed in a list is made from the one that was there", {
  given <- c(
    "parts$b$w <- 1; t <- parts$b" = "b",
    "parts$b[2, 'v'] <- 0; t <- parts$b" = "b",
    "parts[['b']]$v[2] <- 0; t <- parts[['b']]" = "b",
    "names(parts$b)[1] <- 'key'; t <- parts$b" = "b",
    # After the first time, R changes it where it is.
    "for (k in 1:9) names(parts$b)[1] <- paste0('k', k); t <- parts$b[1:2, ]" = "(b)",
    "e$d <- b; for (k in 1:9) names(e$d)[1] <- paste0('k', k); t <- e$d[1:2, ]" = "(b)",
    "parts$b$g <- NULL; t <- parts$b[1:2, ]" = "(b)",
    "parts$b$w <- a$v; t <- parts$b" = "b, (a)",
    "parts$b$w <- a$v; t <- parts$b[1:2, ]" = "(b), (a)",
    "parts$a <- a[1:5, ]; for (k in 1:9) names(parts$b)[1] <- paste0(names(b)[1], k); t <- parts$a[1:2, ]" = "(a)",
    # That one was a list, and nobody knows what it was made from.
    "parts$c <- list(id = a$id); class(parts$c) <- 'data.frame'; attr(parts$c, 'row.names') <- 1:12; t <- parts$c" = "a",
    "for (n in names(parts)) parts[[n]]$n <- n; t <- parts$b" = "b",
    "e$d <- b; e$d$w <- 1; t <- e$d" = "b",
    "e$d <- b; e$d$w <- 1; t <- e$d[1:2, ]" = "(b)",
    "e$d <- b; e$x <- a; rm('x', envir = e); e$d$w <- 1; t <- e$d[1:2, ]" = "(b)",
    # Put there by a function that was given the environment.
    "put <- function(e, d) { d$w <- 1; e$d <- d }; put(e, b); t <- e$d" = "b",
    "put <- function(d) { d$w <- 1; parts$b <<- d }; put(b); parts$a$w <- 1; t <- parts$b" = "b",
    "set <- function() parts <<- list(x = a[1:3, ], y = b[1:3, ]); set(); parts$z <- a[1, ]; t <- parts$y[1:2, ]" = "",
    "set <- function() e <<- new.env(); set(); e$z <- a[1:3, ]; t <- e$z[1:2, ]" = "(a)",
    # It can be any of them.
    "e$x <- a; e$y <- b; t <- e[[tolower('X')]][1:3, ]" = "",
    "parts <- lapply(parts, function(d) d[1:3, ]); parts$a <- a[1, ]; t <- parts[[tolower('B')]][1:2, ]" = ""
  )
  for (code in names(given)) {
    audit <- pl_run(c(two, "parts <- list(a = a, b = b)", "e <- new.env()", code))
    expect_identical(links(audit, "t"), given[[code]], label = code)
  }
})

test_that("a script says the same when its variables are there from an earlier run", {
  lines <- c(two, "parts <- lapply(list(x = a, y = b), function(d) d[1:3, ])", "parts$x$w <- 1",
             "for (d in parts) { t <- d[1:2, ]; n <- dplyr::count(t, g) }",
             "t <- do.call(rbind, lapply(parts, function(d) d['id']))")
  env <- pl_env()
  for (run in 1:2) expect_identical(links(pl_run(lines, env = env), "t"), c("", "", "(a), (b)"))
})

test_that("what the script finds outside of its own variables is not known", {
  on.exit(detach("other_columns", character.only = TRUE), add = TRUE)
  env <- new.env(parent = pl_env())
  assign("before", data.frame(id = 1:5, v = 5:1), envir = parent.env(env))
  lines <- c(two, "attach(b, name = 'other_columns', warn.conflicts = FALSE)", "t <- data.frame(id = id, w = 1)",
             "n <- dplyr::count(before, id)", "u <- data.frame(id = before$id, w = 1)",
             "x <- data.frame(letter = letters[1:3], w = 1)")
  audit <- pl_run(lines, env = env)
  expect_identical(links(audit, "t"), "b")
  expect_identical(links(audit, "u"), "source")
  expect_identical(links(audit, "x"), "")
  expect_null(.pl_home_of(env, "letters"))
  expect_null(.pl_home_of(env, "no_such_name"))
  expect_identical(.pl_home_of(env, "before"), parent.env(env))
})

test_that("a table in a list keeps what it was made from", {
  # All the steps above a table, by function.
  above <- function(audit, name) {
    expect_length(audit$notes, 0L)
    ids <- character()
    todo <- pl_named(audit, name)$id
    while (length(todo)) {
      ids <- c(ids, todo)
      todo <- setdiff(unlist(lapply(audit$nodes[todo], `[[`, "parents")), ids)
    }
    sum(vapply(audit$nodes[ids], function(n) identical(n$op, "filter"), NA))
  }
  lines <- c(
    "for (k in 1:3) { d <- dplyr::filter(a, id > k); d <- d[d$v > 0, ]; parts[[k]] <- d }",
    "for (k in 1:3) { d <- dplyr::filter(a, id > k); d$k <- k; d <- d[-1, ]; parts <- c(parts, list(d)) }",
    "for (k in 1:3) { d <- dplyr::filter(a, id > k); d <- d[d$v > 0, ]; keep(d) }",
    "for (k in 1:3) { d <- dplyr::filter(a, id > k); parts[[k]] <- d[d$v > 0, ] }",
    "{ for (k in 1:3) { d <- dplyr::filter(a, id > k); d <- d[-1, ]; parts[[k]] <- d }; n <- dplyr::count(parts[[3]], g) }"
  )
  for (code in lines) {
    audit <- pl_run(c(two, "parts <- list()", "keep <- function(d) parts[[length(parts) + 1]] <<- d",
                      code, "out <- dplyr::bind_rows(parts)"))
    expect_identical(above(audit, "out"), 3L, label = code)
  }
  # Each one is known for itself.
  audit <- pl_run(c(two, "parts <- list(a[1:3, ], b = NULL)", "parts$b <- b[1:3, ]", "{ t <- parts$b; t <- t[1:2, ] }",
                    "u <- parts[[1]]", "x <- parts$b[1:2, ]"))
  expect_identical(links(audit, "t"), "(b)")
  expect_identical(links(audit, "u"), "(a)")
  expect_identical(links(audit, "x"), "(b)")
  # So is one that comes to lie where another one was.
  s <- new.env()
  s$env <- new.env()
  s$env$d <- data.frame(id = 1:3)
  at <- rlang::obj_address(s$env$d)
  s$made <- list(d = list(from = c(x = "n1"), at = at, kind = "table"))
  .pl_keep_item(s, "d", at)
  fp <- .pl_fp(s$env$d, deep = FALSE)
  expect_identical(.pl_item(s, fp)$from, c(x = "n1"))
  fp$col_guard <- "other values"
  expect_null(.pl_item(s, fp))
})

test_that("a table that data.table joins counts, and one that helps to choose rows does not", {
  skip_if_not_installed("data.table")
  made <- c("x <- data.table::as.data.table(a[1:5, ])", "y <- data.table::as.data.table(b[1:5, ])")
  given <- c("{ t <- y[x, on = 'id']; k <- 2 }" = "(y), (x)",
             "{ t <- y[unique(x), on = 'id']; k <- 2 }" = "(y), (x)",
             "{ data.table::setkey(x, id); data.table::setkey(y, id); t <- y[x]; k <- 2 }" = "(y), (x)",
             "{ rows <- x$id > 2; t <- y[rows]; k <- 2 }" = "(y)")
  for (code in names(given)) {
    env <- pl_env()
    env[[".datatable.aware"]] <- TRUE
    audit <- pl_run(c(two, made, code), env = env)
    expect_identical(links(audit, "t"), given[[code]], label = code)
  }
})

test_that("a helper is read once for a line, however many others call it", {
  words <- .pl_words
  read <- new.env()
  read$n <- 0L
  local_mocked_bindings(.pl_words = function(s, name, f) {
    read$n <- read$n + 1L
    words(s, name, f)
  })
  helpers <- vapply(1:12, function(k) {
    sprintf("f%d <- function(d) { %s; d }", k, paste(sprintf("d <- f%d(d)", seq_len(k) - 1L), collapse = "; "))
  }, "")
  audit <- pl_run(c(two, "f0 <- function(d) d[1:3, ]", helpers, "{ t <- f2(b); k <- 2; t <- f12(t) }"))
  expect_identical(links(audit, "t"), "(b)")
  expect_lte(read$n, 3L + 13L)
})

test_that("a table that only helped is not one that it was made from", {
  given <- c(
    "{ t <- a[a$id %in% dplyr::filter(b, id > 2)$id, ]; k <- 2 }" = "(a), (filter)",
    "{ t <- b[dplyr::count(b, id)$n > 0, ]; k <- 2 }" = "(b), (count)",
    # Nothing is drawn for what helped to choose rows.
    "{ keep <- dplyr::filter(b, id > 2); t <- a[a$id %in% keep$id, ] }" = "(a)",
    "{ ids <- b$id[b$v > 1]; t <- a[a$id %in% ids, ] }" = "(a)",
    "{ t <- a[a$id %in% t$id, ]; k <- 2 }" = "(a)",
    "{ x <- a[1:3, ]; x <- cbind(b[1:3, ], w = x$v * 2); t <- x }" = "(b), (a)",
    "{ high <- function(d) d[d$v > mean(a$v), ]; t <- high(b) }" = "(b)",
    "{ cut_b <- function(k) { b <- b[k, ]; b }; t <- cut_b(1:3) }" = "(b)",
    "{ cut_a <- function(k) { for (b in k) a <- a[-b, ]; a }; t <- cut_a(1:3) }" = "(a)",
    # What went in by way of a vector, or of a function that uses it, counts if nothing else
    # is known.
    "{ top <- max(b$v); t <- data.frame(top = top) }" = "(b)",
    "{ fit <- lm(id ~ v, b); t <- data.frame(at = coef(fit)) }" = "(b)",
    "{ pick <- function(k) a[k, ]; t <- pick(1:3) }" = "(a)",
    "{ pick <- function(k) a[k, ]; t <- do.call('pick', list(1:3)) }" = "(a)",
    "{ pick <- function(k) a[k, ]; t <- do.call(rbind, lapply(1:3, pick)) }" = "(a)",
    "{ of_b <- (function(d) function(k) d[k, ])(b); t <- of_b(1:3) }" = "(b)",
    # The same, with functions that call each other.
    "{ f <- function(k) if (k > 0) g(k) else b[1:2, ]; g <- function(k) f(k - 1); t <- f(3) }" = "(b)",
    # What a step was given has gone into its result.
    "{ both <- function(d) { n <- dplyr::count(d, g); dplyr::filter(d, id > 2) }; x <- both(b); x$w <- 1; t <- x }" =
      "filter",
    "{ deep <- function(d) dplyr::count(dplyr::filter(d, id > 2), g); t <- cbind(deep(b), w = 1) }" = "count",
    # A column of a step's is not what the table is made of.
    "{ x <- b[1:4, ]; x$h <- as.character(dplyr::filter(a, id < 5)$v); t <- x }" = "(b), (filter)",
    # One step is one line, whichever way it went in, and the first one comes first.
    "{ x <- head(dplyr::filter(b, id > 2), 9); y <- x[1:2, ]; z <- x[3, ]; t <- rbind(y, z) }" = "filter",
    "{ x <- head(dplyr::distinct(b), 9); t <- rbind(dplyr::filter(a, id > 3), x) }" = "distinct, filter",
    # A name after `$` is no variable, and one in a function can be its own.
    "{ x <- b; names(x)[3] <- 't'; t <- x[x$t > 1, ] }" = "(b)",
    "{ t <- do.call(rbind, lapply(split(b, b$g), function(t) t[1, ])); k <- 2 }" = "(b)",
    "{ t <- do.call(rbind, lapply(split(b, b$g), function(p) { t <- p[1, ]; t })); k <- 2 }" = "(b)",
    "{ t <- local({ t <- b[1:3, ]; t }); k <- 2 }" = "(b)",
    "{ t <- (function(d) d[1:3, ])(b); k <- 2 }" = "(b)",
    "{ t <- (function() b[1:3, ])(); k <- 2 }" = "(b)",
    "{ own <- function(a) a[1:3, ]; t <- own(b) }" = "(b)",
    "{ own <- function(d, t) d[t, ]; t <- own(b, 1:3) }" = "(b)",
    "{ c <- t; own <- function(d) d[c(1, 3), ]; t <- own(b) }" = "(b)",
    "{ storms <- b; t <- as.data.frame(head(dplyr::storms, 3)); k <- 2 }" = "",
    # A table is known by its own step once it has one.
    "{ x <- b[1:4, ]; n <- dplyr::count(x, g); t <- x[1:2, ] }" = "(x)",
    "{ x <- b[1:4, ]; x %<>% head(2); t <- x }" = "(b)",
    # An error keeps what was there.
    "{ x <- b[1:3, ]; try({ x <- rbind(a, stop('no')) }, silent = TRUE); t <- x }" = "(b)"
  )
  env <- pl_env()
  env[["%<>%"]] <- function(x, call) {
    call <- substitute(call)
    eval.parent(call("<-", substitute(x), as.call(append(as.list(call), substitute(x), 1L))))
  }
  for (code in names(given)) {
    audit <- pl_run(c(two, "t <- a[1:5, ]", code), env = rlang::env_clone(env))
    expect_identical(links(audit, "t"), c("(a)", given[[code]]), label = code)
  }
  # The columns of a table say more than the code does.
  audit <- pl_run(c(two, "{ u <- b; u$w <- 1; k <- 2 }"))
  expect_identical(links(audit, "u"), "b")
})

test_that("the table that the variable held before counts as long as the code leaves it open", {
  given <- c(
    "{ tools <- list(cut = function(d) d[1:3, ]); t <- tools$cut(t) }" = "t",
    "{ t <- do.call('cut_it', list(t)); k <- 2 }" = "t",
    "{ t <- cut_by('cut_it')(t); k <- 2 }" = "t",
    "{ f <- function() t[1:3, ]; t <- f() }" = "t",
    "{ f <- function(k) t[k, ]; t <- do.call(rbind, lapply(1:2, f)) }" = "t",
    "{ f <- function(d) rbind(d, t); t <- do.call('f', list(b)) }" = "t, (b)",
    "{ x <- t$v * 2; t <- data.frame(id = 1:5, v = x) }" = "t",
    "{ t <- cbind(b[1:5, ], h = t$v * 2); k <- 2 }" = "t, (b)",
    "{ t$h <- b$v[1:5]; k <- 2 }" = "t, (b)",
    # Nobody can tell what these use.
    "{ nm <- 'b'; t <- get(nm)[1:3, ] }" = "t",
    "{ f <- function(k) get('b')[k, ]; t <- f(1:3) }" = "t",
    "{ tools <- list(pick = function(k) b[k, ]); t <- tools$pick(1:3) }" = "t",
    "{ t <- eval(quote(b[1:3, ])); k <- 2 }" = "t, (b)",
    "{ t <- tools$pick(1:3, t); k <- 2 }" = "t",
    "tryCatch({ t <- rbind(b, stop('no')) }, error = function(e) t <<- t[1:3, ])" = "t, (b)",
    "tryCatch({ t <- b[1:3, ]; stop('no') }, error = function(e) t <<- a[1:2, ])" = "t",
    "tryCatch({ t <- rbind(dplyr::filter(b, id > 1), stop('no')) }, error = function(e) t <<- t[1:3, ])" = "t, (filter)",
    "{ t <- tools$pick(1:3, rbind(t, dplyr::filter(b, id > 2))); k <- 2 }" = "t, (filter)",
    "{ t <- rbind(t, dplyr::filter(b, id > 2)); k <- 2 }" = "t, (filter)",
    # A line that an error stopped has set nothing.
    "{ try({ t <- rbind(b, stop('no')) }, silent = TRUE); t <- t[1:3, ] }" = "t",
    "{ v <- a$v; try({ v <- c(b$v, stop('no')) }, silent = TRUE); t <- data.frame(v = v) }" = "a",
    # It may be the one that was taken, or not.
    "parts <- list(t, b); t <- parts[[length(parts)]][1:3, ]" = "",
    "{ set <- function() x <<- b[1:3, ]; x <- a[1:3, ]; set(); t <- x[1:2, ] }" = "t",
    # These were there before the audit, and a vector can be a column of some table.
    "{ t <- tables$x; k <- 2 }" = "t",
    "{ t <- from_before(1:3); k <- 2 }" = "t",
    "{ t <- data.frame(v = ids); k <- 2 }" = "t",
    "{ t <- data.frame(v = rep(n, 4)); k <- 2 }" = "",
    "{ t <- rbind(none, b[1:3, ]); k <- 2 }" = "(b)",
    "{ v <- b$v[1:3] * 2; t <- data.frame(v = v, w = ids); k <- 2 }" = "(b)",
    "{ t <- b[b$id %in% ids, ]; k <- 2 }" = "(b)",
    "l <- list(x = get('b')[1:3, ], y = a); t <- l$x[1:2, ]" = "t",
    # No more than 200 tables are looked at.
    "l <- lapply(1:201, function(i) b[i %% 12 + 1, ]); l[[1]] <- NULL; t <- do.call(rbind, l)" = "t, (b)",
    # An environment holds what was put there, until something else changes it.
    "e <- list2env(list(x = a, y = b)); t <- do.call(rbind, as.list(e))" = "(a), (b)",
    "e <- list2env(list(x = a, y = b)); (function(e) e$y <- NULL)(e); t <- do.call(rbind, as.list(e))" = "(a)",
    "e <- list2env(list(x = a, y = b)); (function(e) e$n <- 5)(e); t <- do.call(rbind, as.list(e)[c('x', 'y')])" = "(a), (b)"
  )
  for (code in names(given)) {
    env <- pl_env()
    env$tables <- list(x = data.frame(id = 1:3))
    env$from_before <- (function(d) function(k) d[k, , drop = FALSE])(data.frame(id = 1:3))
    env$ids <- c(3, 5, 7)
    env$n <- 3
    env$none <- NULL
    env$tools <- list(pick = function(k, d) d[k, ])
    audit <- pl_run(c(two, "cut_it <- function(d) d[1:3, ]", "cut_by <- function(name) get(name)",
                      "t <- a[1:5, ]", code), env = env)
    expect_identical(links(audit, "t"), c("(a)", given[[code]]), label = code)
  }
  # A function is looked into when it is called.
  audit <- pl_run(c(two, "f <- function(k) t[k, ]", "t <- b[1:4, ]", "{ t <- do.call(rbind, lapply(1:2, f)); k <- 2 }"))
  expect_identical(links(audit, "t"), c("(b)", "t"))
  # A table that no line has set is known by its step all the same.
  audit <- pl_run(c(two, "u <- a[1:3, ]", "set <- function() u <<- b[1:5, ]", "set()", "{ t <- u[1:2, ]; k <- 2 }"))
  expect_identical(links(audit, "t"), "(u)")
  # One with no table before it, of which not all is known.
  audit <- pl_run(c(two, "tools <- list(cut = function(d) d[1:3, ])",
                    "{ u <- tools$cut(dplyr::filter(b, id > 2)); k <- 2 }"))
  expect_identical(links(audit, "u"), "filter")
  audit <- pl_run(c(two, "tools <- list(cut = function(d) d[1:3, ])",
                    "{ x <- dplyr::filter(b, id > 2); n <- dplyr::count(x, g); u <- tools$cut(x) }"))
  expect_identical(links(audit, "u"), "x")
  audit <- pl_run(c(two, "tools <- list(cut = function(d) d[1:3, ])",
                    "{ x <- head(dplyr::filter(b, id > 2), 4); u <- tools$cut(a) }"))
  expect_identical(links(audit, "u"), "(a)")
  audit <- pl_run(c(two, "{ set <- function() u <<- b[1:3, ]; u <- a[1:3, ]; set() }"))
  expect_identical(links(audit, "u"), "")
})

test_that("a loop that empties a table says how many rows went in", {
  audit <- pl_run(c(two, "for (k in 10:12) { t <- a[a$id > k, ]; n <- dplyr::count(t, g) }"))
  empty <- Filter(function(f) f$code == "empty_result" && grepl("`t`", f$title), audit$flags)
  expect_identical(vapply(empty, `[[`, "", "title"), "the step that made `t` left no rows (12 went in)")
  audit <- pl_run(c(two, "if (nrow(a) > 3) { a <- a[a$id > 99, ]; k <- 2 }"))
  expect_match(pl_flag(audit, "empty_result")$title, "12 went in", fixed = TRUE)
})

test_that("a table that is written out in a loop is checked in every turn", {
  dir <- pl_dir()
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  audit <- pl_in_dir(dir, pl_run(c(two, "twice <- rbind(a, a)",
    "for (k in 1:2) { t <- data.frame(id = c(k, k), g = 'p'); write.csv(t, paste0(k, '.csv')) }")))
  ids <- vapply(Filter(function(n) identical(n$name, "t"), audit$nodes), `[[`, "", "id")
  found <- Filter(function(f) f$code == "duplicate_rows", audit$flags)
  expect_length(ids, 2L)
  expect_true(all(ids %in% vapply(found, `[[`, "", "node")))
})

test_that("a block runs as it does without the audit", {
  # What a script can tell of how it is run: output, conditions with their calls, values.
  old <- options("try.outFile")
  on.exit(options(old), add = TRUE)
  run <- function(lines, audited) {
    path <- pl_script(c(
      "options(try.outFile = stdout())",
      "h <- function(e) cat('h:', conditionMessage(e), '|', deparse(conditionCall(e)), '\\n')",
      "who <- function(...) cat('who:', deparse(sys.call()), identical(parent.frame(), here), '\\n')",
      "here <- environment()", "x <- 1", "d <- data.frame(a = 1:3)", "set.seed(1)",
      "makeActiveBinding('told', function(v) if (missing(v)) 5 else cat('told', v, '\n'), here)", lines
    ))
    on.exit(unlink(path), add = TRUE)
    env <- pl_env()
    notes <- NULL
    say <- function(cnd, restart) {
      cat(class(cnd)[[1L]], conditionMessage(cnd), "|", deparse(conditionCall(cnd)), "\n")
      tryInvokeRestart(restart)
    }
    out <- utils::capture.output(end <- withCallingHandlers(
      tryCatch({
        if (audited) notes <- audit_pipeline(path, env = env, report = NULL, quiet = TRUE)$notes
        else source(path, local = env)
        "done"
      }, error = function(e) gsub("ei, envir", "expr, env", c(conditionMessage(e), deparse(conditionCall(e))))),
      warning = function(w) say(w, "muffleWarning"), message = function(m) say(m, "muffleMessage")
    ))
    expect_length(notes, 0L)
    list(out = gsub("ei, envir", "expr, env", out), end = end, x = env$x, d = env$d, i = env$i,
         y = env$y, z = env$z, seed = get(".Random.seed", globalenv()))
  }
  blocks <- c(
    "for (i in 1:3) { x <- x + i; if (x > 3) next; who(i, x) }",
    "for (i in 1:3) tryCatch({ if (i == 2) next; if (i == 3) break; x <- i }, error = h)",
    "while ((x <- x + 1) < 5) { if (x == 3) next; who(x) }",
    "repeat { x <- x + 1; if (x > 3) break; d$a[x] <- 9L }",
    "if (x > 0) { x <- 5; d } else { 3 }", "if (x > 9) { x <- 5 }", "if (x > 0) invisible({ x; 7 })",
    "{ x <- rnorm(1); y <- runif(2); d }", "{ }", "{ NULL }", "for (i in 1:2) NULL",
    "for (i in factor(c('u', 'v'))) { who(i) }", "for (i in NULL) { x <- 9 }", "{ 3; invisible(4) }",
    "for (i in list(1, 'b', NULL)) { z <- i }", "for (i in quote(a + b)) { x <- 9 }",
    "for (i in sum) { x <- 9 }", "for (i in stop('no')) { x <- 9 }", "{ y <- x <- 3; stop('end') }",
    "if (NA) { x <- 9 }", "if (NULL) { x <- 9 }", "if (c(TRUE, FALSE)) { x <- 9 }", "if ('yes') { x <- 9 }",
    "while (NA) { x <- 9 }", "if (stop('no')) { x <- 9 }", "if ({ warning('w'); TRUE }) { x <- 9 }",
    "tryCatch({ if (NA) { x <- 9 } }, error = h)", "tryCatch({ x <- 2; warning('w') }, warning = h)",
    "tryCatch({ x <- 2; stop('e') }, error = h, finally = cat('last\\n'))",
    "y <- try({ x <- 2; log(-1); stop('e') }, silent = TRUE)", "suppressWarnings({ x <- 2; as.integer('a') })",
    "suppressMessages({ message('m'); who(x); x <- 3 })", "{ message('m'); who(d); x }",
    "{ x <- 2; return(invisible(3)); x <- 4 }", "{ on.exit(cat('never\\n')); x <- 2 }",
    "try(stop('e'))", "try({ x <- 2; stop('e') })", "try(if (x > 0) { stop('e') })",
    "try(for (i in 1:2) { stop('e') })", "try(tryCatch(if (x > 0) stop('e'), warning = h))",
    "try(tryCatch({ x <- 2; stop('e') }, warning = h))", "try(silent = { x <- 2; FALSE }, stop('e'))",
    "tryCatch({ x <- 2 }, finally = { x <- 3; stop('f') })", "try(silent = TRUE)", "tryCatch()",
    "{ tryCatch(, error = h); x <- 2 }", "{ for (told in 1:2) x <- x + told }",
    "y <- if (x > 0) { x <- 5; d } else 3", "x <- if (x > 9) 3", "y = if (x > 0) NULL else 3",
    "y <- if (NA) 1 else 2", "y <- if (x > 0) stop('no') else 2", "y <- if (x > 0) invisible(3)",
    "x <- y <- if (x > 9) 1 else if (x > 0) { 7 } else 8", "d$a <- if (x > 0) 9:7 else 3",
    "y <- { }", "y <- { x <- 2; who(x); d[1, ] }", "z <- while (x < 3) { x <- x + 1 }",
    "y <- tryCatch({ x <- 2; stop('e') }, error = h)", "y <- try({ x <- 2; stop('e') }, silent = TRUE)",
    "y <- tryCatch({ x <- 2; stop('e') }, error = function(e) deparse(e$call))", "y <- try({ x <- 2; stop('e') })",
    "d[['a']] <- suppressWarnings({ as.integer(c('a', '2', '3')) })", "(y <- if (x > 0) { x })",
    "y <- withVisible(x <- if (x > 0) { 4 })$visible", "told <- if (x > 0) { 4 }",
    "y <- tryCatch({ x <- 2; x }, finally = { x <- 3 })", "d$a <- { x <- 2; 1:2 }",
    "names(d)[1] <- { x <- 2; c('b', 'c') }", "x[[1]] <- if (x > 0) { NULL }", "y <- if (who(x)) 2 else 3",
    "lockBinding('x', here); for (x in sum) { y <- 9 }", "lockBinding('x', here); for (x in 1:2) { y <- 9 }",
    "`<-` <- function(a, b) cat('mine\\n'); y <- if (TRUE) { 2 }",
    "`if` <- function(a, b) cat('mine\\n'); { if (TRUE) { x <- 9 } }",
    "`if` <- function(...) { cat('mine '); base::`if`(...) }; for (i in 1:2) { x <- i; who(x) }",
    "try <- function(expr) cat('mine', deparse(substitute(expr)), '\\n'); try({ x <- 9 })",
    "{ z <- list(1, 2); k <- -1; y <- z[[k]]; k <- 1.9; x <- z[[k]]; try(y <- z[[5]]) }"
  )
  for (code in blocks) {
    expect_identical(run(code, TRUE), run(code, FALSE), label = code)
    # With a statement after it, where R gets that far.
    both <- c("for (i in 1:2) {", "  cat('turn', i, '\\n')", code, "}", "who(x)")
    expect_identical(run(both, TRUE), run(both, FALSE), label = paste("in a loop:", code))
  }
})

test_that("a function that a block calls is told the same line", {
  old <- options(keep.source = TRUE)
  on.exit(options(old), add = TRUE)
  path <- pl_script(c(
    "seen <- integer()",
    "at <- function() {",
    "  ref <- attr(sys.call(), 'srcref')",
    "  seen <<- c(seen, if (is.null(ref)) NA else ref[[1L]])",
    "}",
    "for (k in 1:2) {",
    "  at()",
    "  if (k > 1) at() else k",
    "  while (k > 1) {",
    "    for (j in 1:2) at()",
    "    break",
    "  }",
    "}",
    "tryCatch({",
    "  at()",
    "}, error = identity)",
    "x <- if (TRUE) {",
    "  at()",
    "} else 2",
    "x <- tryCatch({",
    "  at()",
    "  2",
    "}, error = identity)",
    "{",
    "  x <- if (TRUE) at() else 2",
    "}"
  ))
  on.exit(unlink(path), add = TRUE)
  plain <- pl_env()
  audited <- pl_env()
  source(path, local = plain)
  audit_pipeline(path, env = audited, report = NULL, quiet = TRUE)
  expect_identical(plain$seen, c(7L, 7L, 8L, 10L, 10L, 15L, 18L, 21L, 25L))
  expect_identical(audited$seen, plain$seen)
})

test_that("a look at the lines reads no variable that runs code, and calls no method", {
  lines <- c(
    two, "reads <- sets <- forced <- asked <- 0",
    "makeActiveBinding('now', function(new) { if (missing(new)) reads <<- reads + 1 else sets <<- sets + 1; b }, environment())",
    "delayedAssign('late', { forced <- forced + 1; b })",
    "makeActiveBinding('first', function() { reads <<- reads + 1; function(d) d[1:3, ] }, environment())",
    "length.odd <- function(x) { asked <<- asked + 1; 1L }",
    "is.na.odd <- function(x) { asked <<- asked + 1; FALSE }",
    "as.character.odd <- function(x, ...) { asked <<- asked + 1; 'x' }",
    "odd <- structure(TRUE, class = 'odd')", "use <- function(d, all = FALSE, more) { if (all) late; d }",
    "makeActiveBinding('key', function() { reads <<- reads + 1; 'b' }, environment())",
    "{ t <- use(a, FALSE, late); t <- list(a = a, b = b)[[key]]; all <- list(a = a, b = b); t <- all[[key]][1:3, ] }",
    "for (k in 1:3) { t <- now[now$id > k, ]; now <- t; if (k > 5) { late }; t <- use(t) }",
    "{ now$w <- 1; t <- first(b); u <- if (nrow(t) > 9) late else t; n <- use(t, nrow(t) > 9) }",
    "`$.odd` <- function(x, name) { asked <<- asked + 1; unclass(x)[[name]] }",
    "`[[.odd` <- function(x, i) { asked <<- asked + 1; unclass(x)[[i]] }",
    "names.odd <- function(x) { asked <<- asked + 1; names(unclass(x)) }",
    "box <- structure(list(b = b), class = c('odd', 'list'))",
    "t <- box$b[1:3, ]", "{ t <- box$b[1:2, ]; u <- box[['b']]; box$b <- t; k <- 1 }",
    "store <- new.env()", "delayedAssign('late', { forced <- forced + 1; b }, assign.env = store)",
    "makeActiveBinding('now', function() { reads <<- reads + 1; b }, store)", "t <- store$now[1:3, ]",
    "{ if (k > 5) { u <- store$late }; t <- store$now[1:2, ]; store$t <- t; u <- store$late }",
    "if (odd) { t <- a[1:2, ]; u <- odd }", "{ long <- strrep('a', 20000); k <- 1 }",
    sprintf("{ long <- '%s'; k <- 1 }", strrep("a", 20000))
  )
  plain <- pl_env()
  audited <- pl_env()
  path <- pl_script(lines)
  on.exit(unlink(path), add = TRUE)
  source(path, local = plain)
  audit <- pl_run(lines, env = audited)
  expect_length(audit$notes, 0L)
  counts <- c("reads", "sets", "forced", "asked")
  expect_identical(mget(counts, envir = audited), mget(counts, envir = plain))
})

test_that("a value that was written into a block is not looked at before the block does", {
  new_text <- get0("new_lazy_character", asNamespace("vctrs"), inherits = FALSE)
  skip_if(is.null(new_text), "vctrs has no text of this kind")
  # Text that vctrs makes when something asks for it.
  made <- 0L
  text <- new_text(function() {
    made <<- made + 1L
    "u"
  })
  run <- function(code) {
    env <- pl_env()
    expect_length(eval(call("audit_pipeline", code, report = NULL, quiet = TRUE), env)$notes, 0L)
    env$k
  }
  expect_identical(run(bquote({ k <- 1; if (k > 1) { assign(.(text), 2); u <- .(text) } })), 1)
  expect_identical(made, 0L)
  expect_identical(run(bquote({ k <- nchar(.(text)); if (k > 1) k <- .(text) })), 1L)
  expect_identical(made, 1L)
})

test_that("a line can set a variable that did not exist, in every version of R", {
  # Before R 4.6, and with rlang 1.1.7, it is an error to ask about one.
  strict <- function(look) {
    force(look)
    function(env, nms) {
      for (nm in nms) bindingIsActive(nm, env)
      look(env, nms)
    }
  }
  local_mocked_bindings(env_binding_are_lazy = strict(rlang::env_binding_are_lazy),
                        env_binding_are_active = strict(rlang::env_binding_are_active), .package = "rlang")
  audit <- pl_run(c(two, "for (k in 1:2) { t <- b[b$id > k, ]; n <- dplyr::count(t, g) }",
                    "for (k in 1:2) { u <- head(mtcars, k + 2); n <- dplyr::count(u, cyl) }"))
  expect_identical(links(audit, "t"), c("(b)", "(b)"))
  expect_identical(links(audit, "u"), c("", ""))
})

test_that("a block keeps nothing in memory for longer", {
  lines <- c(
    "gone <- 0", "done <- function(e) gone <<- gone + 1",
    "make <- function() { e <- new.env(); reg.finalizer(e, done); e }",
    "{ for (e in list(make())) x <- 1; rm(e); gc(); loop <- gone }",
    "{ d <- data.frame(id = 1:2); d$e <- list(make(), 1); d <- d[1, ]; rm(d); gc(); table <- gone }"
  )
  env <- pl_env()
  pl_run(lines, env = env)
  expect_identical(c(env$loop, env$table), c(1, 2))
})

# What R copies is its own affair: another version may copy more, and with the calls of covr in
# the code it does.
skip_if_r_copies_more <- function() {
  skip_on_cran()
  skip_on_covr()
}

test_that("what R changes where it is, it does not have to copy first", {
  skip_if_r_copies_more()
  lines <- c(
    "x <- vector('list', 9)", "y <- numeric(9)", "z <- list(data.frame(id = 1:3), 2, 3)",
    "w <- list(d = data.frame(v = c(1, 2, 3))); w$d$v[2] <- 0", "seen <- NULL",
    "for (k in 1:5) { x[[k]] <- k; y[k] <- k; z[[2]] <- k; w$d$v[2] <- k",
    "  seen <- rbind(seen, c(rlang::obj_address(x), rlang::obj_address(y), rlang::obj_address(z), rlang::obj_address(w))) }"
  )
  path <- pl_script(lines)
  on.exit(unlink(path), add = TRUE)
  plain <- pl_env()
  audited <- pl_env()
  source(path, local = plain)
  pl_run(lines, env = audited)
  places <- function(env) apply(env$seen, 2L, function(at) length(unique(at)))
  expect_identical(places(plain), c(1L, 1L, 1L, 1L))
  expect_identical(places(audited), places(plain))
  # So is a column that the audit has looked at.
  env <- pl_env()
  evalq({ v <- c(1, 2, 3); v[2] <- 5 }, env)
  at <- rlang::obj_address(env$v)
  .pl_value_guard(env$v, 3L)
  evalq(v[2] <- 6, env)
  expect_identical(rlang::obj_address(env$v), at)
})

test_that("a loop with very many turns is followed no further", {
  slow <- function(lines, n) {
    path <- pl_script(c("x <- 0", "i <- 0", sprintf(lines, as.integer(n))))
    on.exit(unlink(path), add = TRUE)
    audit_pipeline(path, env = pl_env(), report = NULL, quiet = TRUE)
  }
  noted <- new.env()
  noted$n <- 0L
  local_mocked_bindings(.pl_next_line = function(notes, k, loop = FALSE) noted$n <- noted$n + 1L)
  # A condition that is a constant is not looked at.
  asked <- .pl_asked
  local_mocked_bindings(.pl_asked = function(notes, k) {
    noted$asked <- noted$asked + 1L
    asked(notes, k)
  })
  noted$asked <- 0L
  slow("while (TRUE) { i <- i + 1; x <- x + 1; if (i >= %d) break else NULL }", 5000)
  expect_lte(noted$asked, 200L)
  for (lines in c("for (i in 1:%d) { x <- x + 1 }", "while (i < %d) { i <- i + 1; x <- x + 1 }",
                  "repeat { i <- i + 1; x <- x + 1; if (i >= %d) break }")) {
    noted$n <- 0L
    expect_length(slow(lines, 100)$notes, 0L)
    expect_gte(noted$n, 200L)
    noted$n <- 0L
    expect_length(slow(lines, 5000)$notes, 0L)
    expect_lte(noted$n, 1000L)
  }
})

test_that("the turns of a loop in another one are counted anew", {
  local_mocked_bindings(.pl_max_turns = 4L)
  inner <- function(n) {
    sprintf("for (k in 1:3) { t <- a[a$id > k, ]; for (j in 1:%d) t$w <- j; out <- rbind(out, dplyr::filter(t, v > 0)) }", n)
  }
  for (n in c(3L, 6L)) {
    audit <- pl_run(c(two, "out <- NULL", inner(n)))
    expect_identical(links(audit, "out"), "filter, filter, filter", label = n)
    expect_identical(links(audit, "t"), if (n == 3L) rep("(a)", 3L) else c("", "t", "t"), label = n)
  }
})

test_that("what the turns set that are not followed is not known", {
  # The last line that was followed is not taken for the one that set the variable.
  audit <- pl_run(c(two, "for (k in 1:230) { if (k < 220) t <- a[k %% 5 + 1, ] else t <- b[k %% 5 + 1, ] }"))
  expect_identical(links(audit, "t"), "")
  # Another object can come to lie where one of those was that are noted. What the loop does not
  # set is known as before.
  s <- new.env()
  s$made <- list(t = list(from = c(x = "n1"), at = "0x1", kind = "table"), u = list(from = c(x = "n2")))
  notes <- list2env(list(session = s, now = list(sets = "t")))
  turns <- list2env(list(on = TRUE, n = 200L, all = 200L, sets = "t"))
  expect_false(.pl_next_turn(notes, turns))
  expect_named(s$made, "u")
  # However few turns each run has, there is an end to it.
  turns <- list2env(list(on = TRUE, n = 1L, all = 10L * .pl_max_turns, sets = "t"))
  expect_false(.pl_next_turn(notes, turns))
})

test_that("no step is named that is no longer kept", {
  lines <- c(
    "for (k in 1:170) { t <- dplyr::filter(a, id > k %% 9); t$w <- k }; u <- t[1, ]" = "(t)",
    "for (k in 1:170) { if (k == 1) u <- head(dplyr::filter(b, id > 2), 4); t <- dplyr::filter(a, id > k %% 9) }" = "",
    "parts <- lapply(1:170, function(k) dplyr::filter(b, id > k %% 9)); u <- do.call(rbind, parts)" = "(b)",
    "parts <- list(); for (k in 1:170) { d <- dplyr::filter(a, id > k %% 9); if (k < 3) parts[[k]] <- d[1:2, ] }; u <- parts[[1]]" =
      "",
    # One that a line takes out of a list before it runs them all.
    "{ parts <- list(dplyr::filter(a, id > 1), b); parts[[1]] <- many(parts[[1]])[1:3, ] }; u <- parts[[1]]" = "",
    "{ x <- new.env(); x$d <- dplyr::filter(a, id > 1); x$d$w <- nrow(many(x$d)); k <- 2 }; u <- x$d" = ""
  )
  for (code in names(lines)) {
    audit <- pl_run(c(two, "t <- b[1:2, ]", "many <- function(d) { for (k in 1:170) d <- dplyr::filter(d, id > 0); d }", code))
    expect_true(all(unlist(lapply(audit$nodes, `[[`, "parents")) %in% names(audit$nodes)), label = code)
    expect_identical(links(audit, "u"), lines[[code]], label = code)
  }
})

test_that("a table that is not made from the earlier one is no change of it", {
  audit <- pl_run(c(two, "t <- a[1:5, ]", "{ t <- data.frame(id = 1:4); k <- 2 }",
                    "{ t <- cbind(dplyr::filter(b, id > 2), h = 1); k <- 2 }", "{ t <- t[order(t$v), ]; k <- 2 }"))
  tables <- Filter(function(n) identical(n$name, "t"), audit$nodes)[-1L]
  expect_identical(vapply(tables, `[[`, "", "class", USE.NAMES = FALSE), c("untracked", "untracked", "modify"))
  expect_identical(vapply(tables, `[[`, "", "label", USE.NAMES = FALSE),
                   paste(c("created", "changed", "changed"), "outside tracked functions"))
  # What was found in the one before is not said again in each turn.
  audit <- pl_run("for (k in 1:3) { t <- data.frame(id = 1:3, g = c('x', 'x ', 'y')); n <- dplyr::count(t, g) }")
  expect_identical(links(audit, "t"), c("", "", ""))
  expect_identical(sum(pl_codes(audit) == "category_variants"), 1L)
})

test_that("a column that lies where one of another table was says nothing", {
  # R uses an address again. With the same values there, it looks as if they shared a column.
  given <- c("{ t <- b[b$id > 2, ]; k <- 2 }" = "(b)", "t <- b[b$id > 2, ]" = "(b)",
             "{ t <- a; t$w <- 1; k <- 2 }" = "a",
             # A table further up counts, and so does a step of the line.
             "{ y <- dplyr::mutate(a, w = 1); t <- y; t$w <- NULL; k <- 2 }" = "a, (y)")
  local_mocked_bindings(.pl_overlap = function(s, ...) if (s$node_seq > 0L) "n1")
  for (code in names(given)) {
    expect_identical(links(pl_run(c(two, code)), "t"), given[[code]], label = code)
  }
})

test_that("a table is not made from a part of it that was seen first", {
  given <- c("{ t <- b[b$id > 2, ]; part <- t[, 1:2]; n <- dplyr::count(part, g) }" = "(b)",
             "{ t <- rbind(a, b); part <- t[, 1:2]; n <- dplyr::count(part, g) }" = "(a), (b)",
             "for (k in 1:2) { t <- b[b$id > k, ]; part <- t[, 1:2]; n <- dplyr::count(part, g) }" = "(b)",
             "t <- b[1:5, ]; { t <- t[-1, ]; part <- t[, 1:2]; n <- dplyr::count(part, g) }" = "t")
  for (code in names(given)) {
    audit <- pl_run(c(two, code))
    expect_identical(utils::tail(links(audit, "t"), 1L), given[[code]], label = code)
    # It is no new one either, which would be looked at from the beginning.
    expect_in(pl_named(audit, "t")$class, c("untracked", "modify"))
  }
})

test_that("a table that a function wrote is not made from itself", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  given <- c("{ t <- keep(b); k <- 2 }" = "(b)", "{ t <- keep(dplyr::filter(b, id > 1)); k <- 2 }" = "filter",
             "t <- keep(dplyr::filter(b, id > 1))" = "filter",
             "{ f <- function(d) { x <- keep(dplyr::mutate(d, w = 1)); x$g <- NULL; x }; t <- f(b) }" = "source, (mutate)",
             # Nor from a step that came later, or that was about something else.
             "{ late <- function(d, n) { d <- keep(d); n; d }; t <- late(b, dplyr::count(a, g)) }" = "(b)",
             "{ f <- function(d) { n <- dplyr::count(d, g); keep(d) }; t <- f(b); k <- 2 }" = "(b)")
  for (code in names(given)) {
    audit <- pl_run(c(two, sprintf("keep <- function(d) { d <- d[d$id > 2, ]; write.csv(d, '%s'); d }",
                                   normalizePath(path, winslash = "/", mustWork = FALSE)), code))
    expect_identical(links(audit, "t"), given[[code]], label = code)
  }
  # It shares its columns with no other, so it is a new one.
  audit <- pl_run(c(two, "{ t <- local({ d <- data.frame(id = 1:3); write.csv(d, tempfile()); d }); k <- 2 }"))
  expect_identical(pl_named(audit, "t")$class, "source")
})

test_that("blocks are followed in every way of running code but at the prompt", {
  on.exit(pl_end(), add = TRUE)
  lines <- c(two, "t <- b[1:5, ]", "for (k in 1:2) { t <- a[a$id > k, ]; n <- dplyr::count(t, g) }",
             "if (nrow(t) > 2) { t <- b[1:3, ]; k <- 2 }")
  path <- pl_script(c("audit_on(report = NULL, quiet = TRUE)", lines, "audit <- audit_off()"))
  on.exit(unlink(path), add = TRUE)
  env <- pl_env()
  suppressMessages(source(path, local = env))
  expect_identical(links(env$audit, "t"), c("(b)", "(a)", "(a)", "(b)"))
  expect_identical(links(pl_run(lines), "t"), c("(b)", "(a)", "(a)", "(b)"))
  audit <- suppressMessages(eval(call("audit_pipeline", as.call(c(as.name("{"), parse(text = lines))),
                                      report = NULL, quiet = TRUE), pl_env()))
  expect_identical(links(audit, "t"), c("(b)", "(a)", "(a)", "(b)"))
  # Started by a function, the audit looks at the variables of that one.
  path2 <- pl_script(c("start <- function() audit_on(report = NULL, quiet = TRUE)", "start()", "i <- 1",
                       "try({ for (i in quote(a)) 1 }, silent = TRUE)", "audit_off()"))
  on.exit(unlink(path2), add = TRUE)
  suppressMessages(source(path2, local = env))
  expect_null(env$i)
  # At the prompt a line is looked at once it is over. Nobody knows then what a list held before.
  out <- pl_rscript(c(
    two, "parts <- list(x = a[1:3, ], y = b[1:3, ])", "tidyaudit::audit_on(report = NULL, quiet = TRUE)",
    "dplyr::count(a, g)", "t <- head(dplyr::filter(b, id > 2), 4)", "parts$z <- a[1:2, ]", "u <- parts$y[1:2, ]",
    "audit <- tidyaudit::audit_off()",
    "from <- function(name) audit$nodes[Filter(function(n) identical(n$name, name), audit$nodes)[[1L]]$parents]",
    "cat('from:', vapply(from('t'), `[[`, '', 'op'), length(from('u')), '\n')"
  ))$output
  expect_identical(trimws(grep("^from:", out, value = TRUE)), "from: filter 0")
  # Once the audit is off, nothing looks at the lines that are left.
  looked <- new.env()
  looked$n <- 0L
  made <- .pl_note_made
  local_mocked_bindings(.pl_note_made = function(s, line) {
    looked$n <- looked$n + 1L
    made(s, line)
  })
  path3 <- pl_script(c("audit_on(report = NULL, quiet = TRUE)",
                       "for (k in 1:9) { if (k == 2) audit <- audit_off() else x <- k }"))
  on.exit(unlink(path3), add = TRUE)
  suppressMessages(source(path3, local = env))
  expect_identical(env$x, 9L)
  expect_lte(looked$n, 4L)
})

test_that("an error of the audit's own between two lines is noted once, and the script runs on", {
  tried <- 0L
  local_mocked_bindings(.pl_read_line = function(...) {
    tried <<- tried + 1L
    stop("of the audit's own")
  })
  env <- pl_env()
  audit <- pl_run(c(two, "x <- 0", "for (k in 1:5) { x <- x + k; t <- a[a$id > k, ] }"), env = env)
  expect_length(audit$notes, 1L)
  expect_match(audit$notes, "could not follow the lines of a statement", fixed = TRUE)
  # Once for each statement: no other line of it is looked at.
  expect_identical(tried, 4L)
  expect_identical(env$x, 15)
  expect_identical(pl_named(audit, "t")$nrow, 7L)
  # A time limit of the script's can run out there as anywhere.
  local_mocked_bindings(.pl_read_line = function(...) stop(gettext("reached elapsed time limit", domain = "R")))
  env <- pl_env()
  env$x <- 0
  expect_error(pl_run("{ x <- 1; x <- 2 }", env = env), "elapsed time limit")
  expect_identical(env$x, 0)
  local_mocked_bindings(env_binding_are_lazy = function(...) stop(gettext("reached elapsed time limit", domain = "R")),
                        .package = "rlang")
  expect_error(.pl_readable(env, "x"), "elapsed time limit")
})

test_that("what is known of a table in a list is kept as long as it is there", {
  env <- pl_env()
  env$known <- function() length(.pl$session$items)
  pl_run(c(two, "parts <- list()", "for (k in 1:3) parts[[k]] <- a[a$id > k, ]", "three <- known()",
           "parts[[1]] <- NULL", "two <- known()", "parts <- NULL", "none <- known()"), env = env)
  expect_identical(unlist(mget(c("three", "two", "none"), envir = env), use.names = FALSE), c(3L, 2L, 0L))
  # Of a long list, only the first elements are looked at.
  expect_length(.pl_keys(as.list(1:1000)), 200L)
})

test_that("the audit does not keep hold of a table", {
  skip_if_r_copies_more()
  # R changes its names where they are, so it is no other table. It would copy one that is held.
  for (code in c("names(d)[1] <- 'a'", "{ names(d)[1] <- 'a' }", "for (k in 1:3) names(d)[1] <- 'a'")) {
    audit <- pl_run(c("d <- data.frame(a = 1:3, b = 4:6)", "{ d$b <- NULL }", code))
    expect_length(audit$nodes, 2L)
  }
})

test_that("nothing that was needed for it is left in the audit", {
  path <- pl_script(c(two, "for (k in 1:2) { t <- a[a$id > k, ]; if (k == 2) stop('here') }"))
  on.exit(unlink(path), add = TRUE)
  expect_error(suppressMessages(audit_pipeline(path, env = pl_env(), report = NULL, quiet = TRUE)), "here")
  holds <- function(x) is.environment(x) || is.list(x) && any(vapply(x, holds, NA))
  expect_false(holds(unclass(audit_last())$statements))
  expect_identical(links(audit_last(), "t"), "(a)")
})
