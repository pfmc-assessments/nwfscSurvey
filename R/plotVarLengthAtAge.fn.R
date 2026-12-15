#' Plot variability of length at age
#'
#' Plots the SD and CV of age at observed and predicted length
#'
#'
#' @inheritParams pull_catch
#' @param dat A data frame of length-composition data returned from
#'   [pull_bio()].
#' @param main Name that will be used to name the saved png
#' @param ageBin Currently fixed at 1, so a moot parameter
#' @param bySex Logical to indicate if plot by sex
#' @param parStart Vector of starting parameters for Linf, k, and t0 in VonB estimation
#' @param estVB  Logical. Estimate vonB growth to plot against predicted length. If F, it uses the parameters in \code{parStart}.
#' @param bins  The bins to put ages into. If NULL then simply uses the ages as recorded.
#' @param legX legend location for x axis, defaults to "bottomleft"
#' @param legY legend location for y axis, defaults to NULL
#' @param dopng Deprecated with {nwfscSurvey} 2.1 because providing a non-NULL
#'   value to `dir` can serve the same purpose as `dopng = TRUE` without the
#'   potential for errors when `dopng = TRUE` and `dir = NULL`. Thus, users
#'   no longer have to specify `dopng` to save the plot as a png.
#' @param ...      Additional arguments for the plots
#'
#' @author Allan Hicks and Chantel Wetzel
#' @family plot_
#' @export

PlotVarLengthAtAge.fn <- function(
  dir = NULL,
  dat,
  main = NULL,
  ageBin = 1,
  bySex = T,
  parStart = c(52, 0.09, 1),
  estVB = T,
  bins = NULL,
  legX = "bottomleft",
  legY = NULL,
  verbose = verbose,
  dopng = lifecycle::deprecated(),
  ...
) {
  if (lifecycle::is_present(dopng)) {
    lifecycle::deprecate_warn(
      when = "2.1",
      what = "nwfscSurvey::PlotMap.fn(dopng =)"
    )
  }

  # calculate and plot the sd and cv for length at age
  # if you enter estVB=F, then it uses the parStart as the VB parameters

  VB.fn <- function(age, Linf, k, t0) {
    out <- Linf * (1 - exp(-k * (age - t0)))
    return(out)
  }
  VBopt.fn <- function(x, age, lengths) {
    sum((lengths - VB.fn(age, Linf = x[1], k = x[2], t0 = x[3]))^2)
  }

  colnames(dat) <- tolower(colnames(dat))
  dat <- dat[!is.na(dat$length_cm), ]

  dat <- dat[!is.na(dat$age_years), ]
  dat <- dat[dat$sex %in% c("F", "M"), ]

  datL <- dat[!is.na(dat$sge_years), ]
  if (is.null(bins)) {
    datL$age_2 <- datL$age_years
  }
  if (!is.null(bins)) {
    datL$age_2 <- findInterval(datL$age_years, bins)
  }

  if (!bySex) {
    datL <- list(allSex = datL)
    nn <- 1
  }

  if (bySex) {
    datLf <- datL[datL$sex == "F", ]
    datLm <- datL[datL$sex == "M", ]
    datL <- list(female = datLf, male = datLm)
    nn <- 2
  }

  plotdir <- file.path(dir, verbose = verbose)
  check_dir(dir = plotdir)
  main_ <- ifelse(is.null(main), "", paste0(main, "_"))
  if (!is.null(dir)) {
    grDevices::png(
      filename = file.path(
        plotdir,
        paste0(main_, "VarLengthAtAge.png")
      ),
      height = 7,
      width = 7,
      units = "in",
      res = 300
    )
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  graphics::par(mfcol = c(2, nn), mar = c(5, 5, 5, 5))

  out <- vector(mode = "list", length = nn)
  names(out) <- names(datL)
  for (i in 1:length(datL)) {
    if (estVB) {
      xpar <- optim(
        parStart,
        VBopt.fn,
        age = datL[[i]]$age_years,
        lengths = datL[[i]]$length_cm
      )$par
      cat("Estimated VB parameters for", names(datL)[i], xpar, "\n")
    }
    if (!estVB) {
      xpar <- parStart
    }
    predL <- VB.fn(1:max(datL[[i]]$age_years), xpar[1], xpar[2], xpar[3])
    names(predL) <- as.character(1:max(datL[[i]]$age_years))

    x <- split(datL[[i]]$length_cm, datL[[i]]$age_2)
    xsd <- unlist(lapply(x, sd))
    xcv <- xsd / predL[names(xsd)]
    if (is.null(bins)) {
      ages <- as.numeric(names(xsd))
    }
    if (!is.null(bins)) {
      ages <- bins[as.numeric(names(xsd))]
    }
    out[[i]] <- data.frame(ages = ages, sd = xsd, cv = xcv)

    plot(
      ages,
      xsd,
      xlab = "Age",
      ylab = "SD of L@A",
      type = "b",
      pch = 16,
      lty = 1,
      main = names(datL)[i],
      ...
    )
    par(new = T)
    plot(
      ages,
      xcv,
      xlab = "",
      ylab = "",
      yaxt = "n",
      type = "b",
      pch = 3,
      lty = 2,
      ...
    )
    graphics::axis(4)
    graphics::mtext("CV", side = 4, line = 2.6)
    graphics::legend(
      x = legX,
      y = legY,
      c("SD", "CV"),
      pch = c(16, 3),
      lty = c(1, 2)
    )

    plot(
      VB.fn(ages, xpar[1], xpar[2], xpar[3]),
      xsd,
      xlab = "Predicted Length at Age",
      ylab = "SD of L@A",
      type = "b",
      pch = 16,
      lty = 1,
      main = names(datL)[i],
      ...
    )
    graphics::par(new = T)
    plot(
      VB.fn(ages, xpar[1], xpar[2], xpar[3]),
      xcv,
      xlab = "",
      ylab = "",
      yaxt = "n",
      type = "b",
      pch = 3,
      lty = 2,
      ...
    )
    graphics::axis(4)
    graphics::mtext("CV", side = 4, line = 2.6)
    graphics::legend(
      x = legX,
      y = legY,
      c("SD", "CV"),
      pch = c(16, 3),
      lty = c(1, 2)
    )
  }

  return(out)
}
