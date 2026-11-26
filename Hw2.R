install.packages(c("lobstr", "bench", "data.table", "testthat"))


# A
x <- c(10, 20, 30)
y <- x
# before changing x they share the same, but after changing x 
# R will create a copy to keep it seperate
cat(tracemem(x), "\n")
cat(tracemem(y), "\n")
cat(tracemem(x), "\n")
#<000002499BAF9118> 
cat(tracemem(y), "\n")
#<000002499BAF9118> 

x[[1]] <- 0
cat(tracemem(x), "\n")
#<000002499D1FFE40> 
cat(tracemem(y), "\n")
#<000002499BAF9118> 
untracemem(x)


# B
x <- c(10, 20, 30)
#here just 1 name, but after each change tracemem will show different result
cat(tracemem(x), "\n")

x[[1]] <- 0
x[[2]] <- 0
# tracemem[0x000002499d2c8880 -> 0x000002499d3ba228]: 

# C
x <- c(1L, 2L, 3L)
x
#> [1] 1 2 3
typeof(x) #integer because numbers with L
#> [1] "integer"
 #again  vetor change tracemem will aslo change
x[[1]] <- 10
#tracemem[0x000002499cf1a8d8 -> 0x000002499d2c12e0]: 


# D: which columns of df2 are new and which are shared with df?
df <- data.frame(a = c(1, 2, 3), b = c(4, 5, 6))
df
#>   a b
#> 1 1 4
#> 2 2 5
#> 3 3 6
df2 <- df
# I was not in the lecture bu I guess same logic applies, here no change done yet so it will show same
df2$b[1] <- 0
#here alreadt changed so different
lobstr::obj_addrs(df2) %in% lobstr::obj_addrs(df)
#[1]  TRUE FALSE


# E: how many copies, and what is names(df) afterwards?
f <- function(df) {
  df$z <- df$x * 2
  nrow(df)
}
df <- data.frame(x = 1:3)
df
#i was not here too but I guess again same logic, it will change address
tracemem(df)
#>   x
#> 1 1
#> 2 2
#> 3 3
n <- f(df)
names(df)



#task 2
collect_rows <- function(n) {
  out <- data.frame()
  for (i in seq_len(n)) {
    out <- rbind(out, data.frame(id = i, value = i^2))
  }
  out
}
collect_rows(3)



collect_rows_list <- function(n) {
  rows <- vector("list", n)
  
  for (i in seq_len(n)) {
    rows[[i]] <- data.frame(id = i, value = i^2)
  }
  
  do.call(rbind, rows)
}

collect_rows_vectorized <- function(n) {
  data.frame(
    id = seq_len(n),
    value = seq_len(n)^2
  )
}

identical(collect_rows(1000), collect_rows_list(1000))

identical(collect_rows(1000), collect_rows_vectorized(1000))


library(bench)

results <- bench::mark(
  original = collect_rows(1000),
  list_based = collect_rows_list(1000),
  vectorized = collect_rows_vectorized(1000),
  check = TRUE
)

results[, c("expression", "median", "mem_alloc")]

# A tibble: 3 x 3
#expression   median mem_alloc
#<bch:expr> <bch:tm> <bch:byt>
#  1 original      331ms    19.7MB
#2 list_based    182ms   327.2KB
#3 vectorized    107us    24.9KB

#The original function repeatedly uses `rbind()` inside a loop, which creates new data frames and results in repeated memory allocations.




#task 3
library(data.table)

add_flag <- function(dt) {
  dt[, flag := value > 0]
  dt
}

dt <- data.table(value = c(-1, 2))

res <- add_flag(dt)

dt
res

library(testthat)
test_that("Test that add_flag does not modify the input data.table", {
  dt <- data.table(value = c(-1, 2))
  
  res <- add_flag(dt)
  
  expect_equal(names(dt), "value")
  expect_equal(res$flag, c(FALSE, TRUE))
})


add_flag_f <- function(dt) {
  dt <- copy(dt)
  dt[, flag := value > 0]
  dt
}

dt <- data.table(value = c(-1, 2))

res <- add_flag_f(dt)

dt
res


test_that("Test that add_flag does not modify the input data.table", {
  dt <- data.table(value = c(-1, 2))
  
  res <- add_flag_f(dt)
  
  expect_equal(names(dt), "value")
  expect_equal(res$flag, c(FALSE, TRUE))
})