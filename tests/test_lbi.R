library(testthat); source("../R/lbi.R", encoding = "UTF-8")
P <- list(unit="cm",linf=40,lmax=33,lm=20,ratio=NA,lopt=NA,mk=1.5)
cl <- clean_data(example_simple()); r <- analyse(cl,P)
test_that("hand-worked example is reproduced",{
  e <- r$est; expect_equal(unname(e[c("Pmat","Popt","Pmega")]), c(.67,.24,.04))
  expect_equal(unname(e[c("Lc","Lmean","LFM","Lmax5","L25","L95")]),c(19,3912/170,24.25,31.2,19,29)); expect_equal(r$classes,10) })
test_that("LF=M solves Beverton-Holt for other M/K",{
  l <- life_history(P); l$mk <- 1.1; i <- indicators(r$prep,r$data$count,l); expect_equal(unname((40-i["LFM"])/(i["LFM"]-i["Lc"])),2.2) })
test_that("equations and units",{
  expect_equal(lm_from_linf(18),11.2,tolerance=.005); expect_equal(lm_from_linf(105),54.529,tolerance=.001)
  d <- example_simple(); d$length <- d$length*10
  expect_equal(analyse(clean_data(d),modifyList(P,list(unit="mm",linf=NA,lmax=380,lm=NA)),B=50)$tab$value, analyse(cl,modifyList(P,list(linf=NA,lmax=38,lm=NA)),B=50)$tab$value) })
test_that("raw and grouped agree at the midpoints",{ s <- example_simple(); expect_equal(analyse(clean_data(data.frame(x=rep(s$length,s$count))),P,width=2,B=20)$est,r$est) })
test_that("files: one column, any name, no header, count, extra columns",{
  expect_false(clean_data(data.frame(TotalLen=c(12,13,15)))$grouped)
  h <- setNames(data.frame(c(13,15,17)),"12.5"); expect_equal(nrow(clean_data(h)$data),4)
  h2 <- setNames(data.frame(c(13,14),c(5,6)),c("12","4")); g <- clean_data(h2); expect_true(g$grouped); expect_equal(sum(g$data$count),15)
  expect_equal(nrow(clean_data(data.frame(length=1:5,sample="a"))$data),5)
  expect_error(clean_data(data.frame(size=1:3,n=1:3)),"length"); expect_error(clean_data(data.frame(length=c("a","b"))),"No usable"); expect_error(clean_data(data.frame(length=c(5,5))),"same") })
test_that("suggested interval gives 10 or more classes, near 20",{
  for (x in list(c(10,36.6),c(55,175),c(3,9.1),c(120,900),c(14,36))) { k <- n_classes(x,suggest_width(x)); expect_gte(k,14); expect_lte(k,30) } })
test_that("bootstrap reproducible; probabilities consistent; missing Lm widens CI",{
  expect_equal(analyse(cl,P)$tab,r$tab); expect_equal(r$tab$p_above+r$tab$p_below,rep(1,10))
  w <- function(z) with(z$tab[z$tab$key=="Pmat",],hi-lo); expect_gt(w(analyse(cl,modifyList(P,list(lm=NA)))),w(r)) })
test_that("Table 2 wording follows the probabilities",{
  expect_equal(sapply(c(.95,.7,.5,.2,.05),level),1:5); set.seed(1); bad <- analyse(clean_data(data.frame(length=rnorm(500,12,1.5))),P)
  for (z in list(r,bad)) expect_equal(sub(":.*","",meaning(z)),SIDE[sapply(z$tab$p_below,level)]) })
e <- analyse(clean_data(example_raw()),P); print(c(e$n,e$width,e$classes)); print(unname(meaning(e)))
