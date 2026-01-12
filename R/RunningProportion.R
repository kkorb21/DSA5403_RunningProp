#' Running Proportion of Heads in a Coin-Flipping Simulation
#'
#' @param N Integer. Number of flips.
#' @param pHeads Numeric in [0,1]. Probability of heads.
#'
#' @importFrom graphics plot lines text abline
#'
#' @return Invisibly returns a list with flipSequence and runProp.
#' @export
runningprop <- function(N = 500, pHeads = 0.5) {

  flipSequence <- sample(
    x = c(0, 1),
    prob = c(1 - pHeads, pHeads),
    size = N,
    replace = TRUE
  )

  r <- cumsum(flipSequence)
  n <- 1:N
  runProp <- r / n

  plot(
    n, runProp,
    type = "o",
    log = "x",
    col = "skyblue",
    xlim = c(1, N),
    ylim = c(0, 1),
    cex.axis = 1.3,
    xlab = "Flip Number",
    ylab = "Proportion Heads",
    cex.lab = 1.4,
    main = "Running Proportion of Heads",
    cex.main = 1.5
  )

  abline(h = pHeads, lty = "dotted")

  flipLetters <- paste(c("T", "H")[flipSequence[1:10] + 1], collapse = "")
  text(N, 0.9, paste0("Flip Sequence = ", flipLetters, "..."),
       adj = c(1, .5), cex = 1.2)

  text(N, 0.8, paste("End Proportion =", runProp[N]),
       adj = c(1, .5), cex = 1.2)

  invisible(list(
    flipSequence = flipSequence,
    runProp = runProp
  ))
}
