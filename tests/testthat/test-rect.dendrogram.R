# library(testthat)
# library(dendextend)


context("rect.dendrogram")


test_that("rect.dendrogram works", {
   
   hc <- USArrests[1:10, ] %>%
      dist() %>%
      hclust() 
   dend <- as.dendrogram(hc)
   
   # standard
   plot(dend)
   rect.dendrogram(dend, k = 4, which = 3)
   rect.dendrogram(dend, k = 4, x = 4)
   rect.dendrogram(dend, h = 70, x = 1)
   
   # horizontal
   plot(dend, horiz = T)
   rect.dendrogram(dend, k = 4, which = 3, horiz = T, text = "test")
   
   # if non-denrogram object passed in
   expect_error(
      rect.dendrogram(hc, k = 4)   
   )
   # if more than one k value passed in
   expect_error(
      rect.dendrogram(dend, k = c(2,3))   
   )
   # if both k and h specified
   expect_error(
      rect.dendrogram(dend, k = 2, h = 2)   
   )
   # if neither k nor h are specified
   expect_error(
      rect.dendrogram(dend)   
   )
   # if k == 1
   expect_error(
      rect.dendrogram(dend, k = 1, stop_if_out = T)   
   )
   expect_warning(
      rect.dendrogram(dend, k = 1)   
   )
   # if both x and which are specified
   expect_error(
      rect.dendrogram(dend, k = 4, x = 2, which = 3)   
   )
   # if which > k
   expect_error(
      rect.dendrogram(dend, k = 4, which = 5)   
   )
   # if k >= number of leaves
   expect_warning(
      rect.dendrogram(dend, k = 10)
   )
   
})


test_that("identify.dendrogram works", {
   
   hc <- USArrests[1:10, ] %>%
      dist() %>%
      hclust() 
   dend <- as.dendrogram(hc)
   
   # replace locator function with one that automatically clicks to make test non-interactive
   locator_counter <<- 0
   with_mocked_bindings(
      {
         plot(dend, horiz = TRUE)
         vec <- identify(dend, horiz = TRUE, FUN = function(x) x + 1, DEV.FUN = 2)
      },
      locator = function(x) {
         locator_counter <<- locator_counter + 1
         if (locator_counter == 1) return(list(x = 172, y = 5))
         if (locator_counter == 2) return(list(x = 172, y = 1))
         return(NULL)
      }      
   )   
   expect_identical(
      vec[[2]], c("Connecticut" = 8)
   )
   expect_true(
      all(vec[[1]] == c(2:7, 9:11))
   )

})


test_that("rect.dendrogram places text labels on the vertical axis when horiz = TRUE", {
   dend15 <- c(1:5) %>%
      dist() %>%
      hclust(method = "average") %>%
      as.dendrogram()

   plot_file <- tempfile(fileext = ".pdf")
   grDevices::pdf(plot_file)
   pdf_dev <- grDevices::dev.cur()
   on.exit(
      {
         if (pdf_dev %in% grDevices::dev.list()) grDevices::dev.off(pdf_dev)
         unlink(plot_file)
      },
      add = TRUE
   )

   capture_rect_text <- function(horiz) {
      plot(dend15, horiz = horiz)
      usr <- par("usr")
      rect_calls <- list()
      text_calls <- list()
      with_mocked_bindings(
         {
            rect.dendrogram(
               dend15,
               k = 3, horiz = horiz,
               border = 8, lty = 5, lwd = 2, text = as.roman(1:3)
            )
         },
         rect = function(xleft, ybottom, xright, ytop, ...) {
            rect_calls[[length(rect_calls) + 1L]] <<- list(
               xleft = xleft, ybottom = ybottom, xright = xright, ytop = ytop
            )
            graphics::rect(xleft, ybottom, xright, ytop, ...)
         },
         text = function(x, y = NULL, labels = NULL, ...) {
            text_calls[[length(text_calls) + 1L]] <<- list(
               x = unname(x), y = unname(y), labels = as.character(labels)
            )
            graphics::text(x, y, labels, ...)
         }
      )
      list(usr = usr, rects = rect_calls, texts = text_calls)
   }

   res_h <- capture_rect_text(TRUE)
   expect_length(res_h$texts, 3L)
   xs_h <- vapply(res_h$texts, `[[`, numeric(1L), "x")
   ys_h <- vapply(res_h$texts, `[[`, numeric(1L), "y")
   labs_h <- vapply(res_h$texts, `[[`, character(1L), "labels")
   expect_equal(labs_h, as.character(as.roman(1:3)))
   expect_true(all(xs_h == xs_h[1L]))
   expect_true(all(xs_h < res_h$usr[1L] & xs_h > res_h$usr[2L]))
   expect_equal(ys_h, c(1.5, 3, 4.5))
   for (i in seq_along(res_h$texts)) {
      expect_lt(res_h$texts[[i]]$x, res_h$rects[[i]]$xleft)
      expect_gt(res_h$texts[[i]]$x, res_h$rects[[i]]$xright)
      expect_gt(res_h$texts[[i]]$y, res_h$rects[[i]]$ybottom)
      expect_lt(res_h$texts[[i]]$y, res_h$rects[[i]]$ytop)
   }

   res_v <- capture_rect_text(FALSE)
   expect_length(res_v$texts, 3L)
   xs_v <- vapply(res_v$texts, `[[`, numeric(1L), "x")
   ys_v <- vapply(res_v$texts, `[[`, numeric(1L), "y")
   labs_v <- vapply(res_v$texts, `[[`, character(1L), "labels")
   expect_equal(labs_v, as.character(as.roman(1:3)))
   expect_equal(xs_v, c(1.5, 3, 4.5))
   expect_true(all(ys_v == ys_v[1L]))
   expect_true(all(ys_v > res_v$usr[3L] & ys_v < res_v$usr[4L]))
   for (i in seq_along(res_v$texts)) {
      expect_gt(res_v$texts[[i]]$x, res_v$rects[[i]]$xleft)
      expect_lt(res_v$texts[[i]]$x, res_v$rects[[i]]$xright)
      expect_gt(res_v$texts[[i]]$y, res_v$rects[[i]]$ybottom)
      expect_lt(res_v$texts[[i]]$y, res_v$rects[[i]]$ytop)
   }
})
