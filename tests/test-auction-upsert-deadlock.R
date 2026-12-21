#!/usr/bin/env Rscript
### Offline tests for auction.upsert deadlock 1213 retry.  Does not
### touch MySQL, a server, or the network.

options(warn = 2, width = 120)

## lib/auction.R preconditions use the robr/checkr predicates.
library(robr)

fail <- function(...) {
    cat("FAIL: ", sprintf(...), "\n", sep = "")
    quit(save = "no", status = 1)
}

ok <- function(label) {
    cat("ok  ", label, "\n", sep = "")
}

args0 <- commandArgs(trailingOnly = FALSE)
file.arg <- grep("^--file=", args0, value = TRUE)
test.dir <- if (length(file.arg) == 1) {
    dirname(normalizePath(sub("^--file=", "", file.arg)))
} else {
    normalizePath("tests")
}
root <- normalizePath(file.path(test.dir, ".."))
lib.dir <- file.path(root, "lib")

env <- new.env(parent = globalenv())
env$logr_warn <- function(...) invisible(NULL)
sys.source(file.path(lib.dir, "auction.R"), envir = env)

deadlock.prep <- simpleError(
    "Deadlock found when trying to get lock; try restarting transaction [1213]"
)
deadlock.simple <- simpleError(
    paste(
        "Error executing query: Deadlock found when trying to get lock;",
        "try restarting transaction"
    )
)
lock.wait <- simpleError(
    "Lock wait timeout exceeded; try restarting transaction [1205]"
)
other.err <- simpleError("Error executing query: Duplicate entry 'x' for key 'PRIMARY'")

if (!isTRUE(env$auction.is_deadlock(deadlock.prep))) {
    fail("prepared-statement 1213 was not detected")
}
ok("prepared-statement message [1213] is a deadlock")

if (!isTRUE(env$auction.is_deadlock(deadlock.simple))) {
    fail("simple-query deadlock message was not detected")
}
ok("simple-query deadlock message without errno is a deadlock")

try.err <- try(stop(deadlock.prep), silent = TRUE)
if (!isTRUE(env$auction.is_deadlock(try.err))) {
    fail("try-error wrapping 1213 was not detected")
}
ok("try-error wrapping 1213 is a deadlock")

if (isTRUE(env$auction.is_deadlock(lock.wait))) {
    fail("lock wait timeout 1205 was treated as a deadlock")
}
ok("lock wait timeout 1205 is not a deadlock")

if (isTRUE(env$auction.is_deadlock(other.err))) {
    fail("duplicate-key error was treated as a deadlock")
}
ok("other errors are not deadlocks")

if (isTRUE(env$auction.is_deadlock(NULL)) ||
    isTRUE(env$auction.is_deadlock("no error here"))) {
    fail("NULL or unrelated text was treated as a deadlock")
}
ok("NULL and unrelated text are not deadlocks")

## Fail with 1213 twice, then succeed.  backoff=0 keeps this offline and instant.
n <- 0L
warns <- character()
env$logr_warn <- function(...) {
    warns <<- c(warns, sprintf(...))
    invisible(NULL)
}
got <- env$auction.with_deadlock_retry(function() {
    n <<- n + 1L
    if (n <= 2L) stop(deadlock.prep)
    "ok"
}, retry.max = 5L, backoff = 0)
if (!identical(got, "ok") || !identical(n, 3L)) {
    fail("expected success on try 3 after two 1213s; n=%s got=%s", n, got)
}
if (length(warns) != 2L ||
    !all(grepl("deadlock 1213", warns, fixed = TRUE))) {
    fail("expected 2 retry warnings, got: %s", paste(warns, collapse = " | "))
}
ok("two 1213 failures are retried, then success")

## A non-deadlock error must fail immediately.
n <- 0L
warns <- character()
r <- try(
    env$auction.with_deadlock_retry(function() {
        n <<- n + 1L
        stop(other.err)
    }, retry.max = 5L, backoff = 0),
    silent = TRUE
)
if (!inherits(r, "try-error")) {
    fail("non-deadlock error did not stop")
}
if (!identical(n, 1L)) {
    fail("non-deadlock error was retried; n=%s", n)
}
if (length(warns) != 0L) {
    fail("non-deadlock error logged a retry warning")
}
if (!grepl("Duplicate entry", r, fixed = TRUE)) {
    fail("non-deadlock message was lost: %s", r)
}
ok("non-deadlock error fails immediately")

## Exhausting 5 deadlock tries must stop with a clear message.
n <- 0L
warns <- character()
r <- try(
    env$auction.with_deadlock_retry(function() {
        n <<- n + 1L
        stop(deadlock.simple)
    }, retry.max = 5L, backoff = 0),
    silent = TRUE
)
if (!inherits(r, "try-error")) {
    fail("persistent 1213 did not stop")
}
if (!identical(n, 5L)) {
    fail("persistent 1213 tried %s times, not 5", n)
}
if (length(warns) != 4L) {
    fail("expected 4 retry warnings before the final failure, got %s", length(warns))
}
if (!grepl("failed after 5 tries", r, fixed = TRUE) ||
    !grepl("Deadlock found when trying to get lock", r, fixed = TRUE)) {
    fail("persistent 1213 message was unclear: %s", r)
}
ok("persistent 1213 stops after 5 tries")

## Full jitter: cap <= 0 is a no-sleep, and backoff=0 tests above stay instant.
if (!identical(env$auction.deadlock_wait(0), 0) ||
    !identical(env$auction.deadlock_wait(-1), 0) ||
    !identical(env$auction.deadlock_wait(NA_real_), 0)) {
    fail("auction.deadlock_wait(cap <= 0 or NA) did not return 0")
}
ok("deadlock_wait cap <= 0 or NA is 0")

set.seed(1)
got <- replicate(200L, env$auction.deadlock_wait(0.2))
if (length(got) != 200L || any(!is.finite(got)) || any(got < 0) || any(got > 0.2)) {
    fail("full jitter left [0, 0.2]: min=%s max=%s", min(got), max(got))
}
if (length(unique(got)) < 50L) {
    fail("full jitter did not vary: %s unique of 200", length(unique(got)))
}
ok("full jitter of 0.2s is in [0, 0.2] and varies")

## Intercept Sys.sleep so a positive backoff can be checked without waiting.
sleeps <- numeric()
env$Sys.sleep <- function(t) {
    sleeps <<- c(sleeps, as.numeric(t)[1])
    invisible(NULL)
}
n <- 0L
caps <- c(0.2, 0.4, 0.8, 1.6)
set.seed(2)
r <- try(
    env$auction.with_deadlock_retry(function() {
        n <<- n + 1L
        stop(deadlock.prep)
    }, retry.max = 5L, backoff = caps),
    silent = TRUE
)
if (!inherits(r, "try-error") || !identical(n, 5L)) {
    fail("jitter sleep probe did not exhaust 5 tries; n=%s", n)
}
if (length(sleeps) != 4L) {
    fail("expected 4 sleeps, got %s: %s", length(sleeps), paste(sleeps, collapse = ","))
}
for (i in seq_along(sleeps)) {
    if (!is.finite(sleeps[i]) || sleeps[i] < 0 || sleeps[i] > caps[i]) {
        fail("sleep %s=%s not in [0, %s]", i, sleeps[i], caps[i])
    }
}
ok("retry sleeps are full jitter in [0, cap] without waiting")

cat("ALL OK\n")
