test_that("scale_apply_3d() trains and maps as ggplot2's scale_apply()", {
  scale_apply <- getFromNamespace("scale_apply", "ggplot2")
  data <- data.frame(x = c(3, -1, 7, 2, NA, 5, Inf), k = factor(c("b", "a", "c", "a", "b", "c", "a")))
  for (ids in list(rep(1L, 7L), rep(2L, 7L), c(1L, 2L, 1L, 2L, 2L, 1L, 2L))) {
    for (var in c("x", "k")) {
      make <- function() {
        scale <- if (var == "x") ggplot2::scale_x_continuous(limits = c(0, 6)) else ggplot2::scale_x_discrete()
        list(scale$clone(), scale$clone())
      }
      ours <- make(); theirs <- make()
      scale_apply_3d(data, var, "train", ids, ours)
      scale_apply(data, var, "train", ids, theirs)
      for (i in 1:2) expect_identical(ours[[i]]$get_limits(), theirs[[i]]$get_limits())
      expect_identical(scale_apply_3d(data, var, "map", ids, ours), scale_apply(data, var, "map", ids, theirs))
    }
  }
})
