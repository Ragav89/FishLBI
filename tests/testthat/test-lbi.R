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

test_that("public functions give the same results as the internals", {
  d <- lbi_data(lbi_example("counts")); expect_s3_class(d, "lbi_data"); expect_true(d$grouped)
  a <- lbi_analyse(d, linf = 40, lm = 20, mk = 1.5, B = 200, lmax = 33)
  expect_s3_class(a, "lbi"); expect_equal(unname(a$est[c("Pmat", "Popt", "Pmega")]), c(.67, .24, .04))
  t1 <- lbi_table(a); expect_equal(nrow(t1), 10); expect_true(all(t1$lower <= t1$value + 1e-8 & t1$value <= t1$upper + 1e-8))
  t2 <- lbi_table(a, "comparison"); expect_equal(nrow(t2), 11); expect_equal(t2$comparison[11], "Overall")
  expect_equal(lbi_table(a, "life")$value, c("Linf", "Lm", "Lopt", "M/K"))
  expect_output(print(a), "length-based indicators")
  expect_s3_class(plot(a), "ggplot"); expect_s3_class(plot(a, "reference"), "ggplot")
})
test_that("raw vectors, files and units work", {
  x <- lbi_example("raw")$length
  expect_false(lbi_data(x)$grouped); expect_true(lbi_data(c(15, 17, 19, 21), count = c(3, 5, 4, 2))$grouped)
  f <- system.file("extdata", "dummy_fish_20_bins.xlsx", package = "FishLBI"); skip_if(f == "")
  d <- lbi_data(f); expect_true(d$grouped); expect_gte(nrow(d$data), 10)
  mm <- lbi_data(x * 10, unit = "mm")
  a <- lbi_analyse(lbi_data(x), lmax = 36, B = 50); b <- lbi_analyse(mm, lmax = 360, B = 50)
  expect_equal(a$tab$value, b$tab$value, tolerance = 1e-6)
})
test_that("estimators and errors", {
  expect_equal(estimate_lm(18), 11.2, tolerance = .005); expect_equal(estimate_lopt(40, 1.5), 40 * 3 / 4.5)
  expect_equal(estimate_linf(300, "mm"), 10 * estimate_linf(30), tolerance = 1e-8)
  d <- lbi_data(lbi_example("counts"))
  expect_error(lbi_analyse(d, linf = 40, lm = 45, B = 10), "smaller")
  expect_error(lbi_analyse(d, linf = -1, B = 10), "above zero")
  expect_error(lbi_data("no_such_file.xlsx"), "not found")
  expect_error(lbi_save_plot(ggplot2::ggplot(), "x.doc"), "must end")
  s1 <- lbi_analyse(d, lmax = 38, B = 100, seed = 1); s2 <- lbi_analyse(d, lmax = 38, B = 100, seed = 1)
  expect_equal(s1$tab, s2$tab)
})
