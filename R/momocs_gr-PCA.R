# PCA plotters ------
#
# This file contains code adapted from the Momocs package
# (https://github.com/MomX/Momocs)
# Original authors: Vincent Bonhomme, Sandrine Picq, Cedric Gaucherel, Julien Claude
# Momocs is licensed under GPL-2 | GPL-3
# Reference: Bonhomme et al. (2014) J. Stat. Softw. 56(13). doi:10.18637/jss.v056.i13

# Boxplot ---------
#' Boxplot on PCA objects
#'
# @method boxplot PCA
#' @param x `PCA`, typically obtained with [PCA]
#' @param fac factor, or a name or the column id from the $fac slot
#' @param nax the range of PC to plot (1 to 99pc total variance by default)
#' @param ... useless here
#' @return a ggplot object
#' @examples
#' iris.p <- as_PCA(prcomp(iris[, 1:4]), iris[, 5])
#' boxplot(iris.p)
#' p <- boxplot(iris.p, nax = 1)
#' #p +  theme_minimal() + scale_fill_grey()
#' #p + facet_wrap(~PC, scales = "free")
#' @export
boxplot.PCA <- function(x, fac=NULL, nax, ...){
  PCA <- x
  if (missing(nax))
    nax <- 1:scree_min(x)
  if (max(nax) > ncol(PCA$x)) nax <- 1:ncol(PCA$x)
  if (is.null(fac)) {
    df <- data.frame(PCA$x[, nax])
    df <- df %>% seq_along %>%
      lapply(function(i) data.frame(Var1=rownames(df),
                                    Var2=colnames(df)[i],
                                    value=df[,i])) %>%
      do.call("rbind", .) %>%
      `colnames<-`(c("score", "PC", "value"))
    gg <- ggplot(data=df, aes(x = .data$PC, y = .data$value)) +
      geom_boxplot() + labs(x=NULL, y="score")
    return(gg)
  } else {
    ### we check and prepare everything related to groups
    ### fac not provided
    if (missing(fac)) { # mainly for density and contour
      fac <- NULL
      col.groups <- col
    } else {
      ### fac provided
      # fac provided, as formula

      fac <- fac_dispatcher(x, fac)

      df <- data.frame(PCA$x[, nax])
      df <- df %>% seq_along %>%
        lapply(function(i) data.frame(fac=fac,
                                      Var1=rownames(df),
                                      Var2=colnames(df)[i],
                                      value=df[,i])) %>%
        do.call("rbind", .) %>%
        `colnames<-`(c("fac", "name", "PC", "value"))
      gg <- ggplot(data=df, aes(x = .data$PC, y = .data$value, fill = .data$fac)) +
        geom_boxplot() + labs(x=NULL, y="score", fill=NULL)
    }
    return(gg)
  }
}


# PCcontrib ----------
#' Shape variation along PC axes
#'
#' Calculates and plots shape variation along Principal Component axes.
#'
#' @param PCA a `PCA` object
#' @param nax the range of PCs to plot (1 to 99pc total variance by default)
#' @param sd.r a single or a range of mean +/- sd values (eg: c(-1, 0, 1))
#' @param gap for combined-Coe, an adjustment variable for gap between shapes. (bug)Default
#' to 1 (whish should never superimpose shapes), reduce it to get a more compact plot.
#' @param ... additional parameter to pass to \code{coo_draw}
#' @return (invisibly) a list with \code{gg} the ggplot object and \code{shp} the list of shapes.
#' @examples
#' if (exists("bot", inherits = TRUE)) {
#'   bot.p <- PCA(efourier(bot, 12))
#'   PCcontrib(bot.p, nax=1:3)
#' }
#' \dontrun{
#' if (exists("bot", inherits = TRUE)) {
#'   gg <- PCcontrib(bot.p, nax=1:8, sd.r=c(-5, -3, -2, -1, -0.5, 0, 0.5, 1, 2, 3, 5))
#'   gg$gg + geom_polygon(fill="slategrey", col="black") + ggtitle("A nice title")
#' }
#' }
#' @rdname PCcontrib
#' @export
PCcontrib <- function(PCA, ...){
  UseMethod("PCcontrib")
}

#' @rdname PCcontrib
#' @export
PCcontrib.PCA <-
  function(PCA,
           nax,
           sd.r=c(-2, -1, -0.5, 0, 0.5, 1, 2),
           gap=1,
           ...){
    x <- PCA
    shp <- list()
    if (missing(nax))
      nax <- 1:scree_min(x)
    for (i in seq(along=nax)){
      sd.i <- sd(x$x[, nax[i]])
      pos.i <- data.frame(x=sd.r*sd.i, y=rep(0, length(sd.r)))
      shp.i <- morphospace2PCA(x, xax=nax[i], yax=1, pos = pos.i)
      shp.i$nax <- nax[i]
      shp[[i]] <- shp.i }

    shp <- dplyr::bind_rows(shp)
    shp$shp <- sd.r[shp$shp]

    gg <- ggplot(data=shp, aes(x=x_c + x_d, y=y_c + y_d, group=shp1)) +
      geom_polygon(colour="grey50", fill="grey95") + coord_equal() +
      facet_grid(nax ~ shp) + labs(x="Mean + SD", y="PC") +
      theme(axis.text.x=element_blank(),
            axis.text.y=element_blank(),
            axis.ticks=element_blank())

    print(gg)

    shp <- gg$data %>%
      # we dont want all columns
      select(x=x_c, y=y_c, shp1, nax) %>%
      # we split for each pair of nax x shp1
      split(f=list(.$shp1, .$nax))

    list(gg=gg, shp=shp) %>% invisible()
  }


# scree ---------------
#' How many axes to retain this much of variance or trace ?
#'
#' A set of functions around PCA/LDA eigen/trace. \code{scree} calculates their proportion and cumulated proportion;
#' \code{scree_min} returns the minimal number of axis to use to retain a given proportion; \code{scree_plot} displays a screeplot.
#'
#' @param x a \link{PCA} object
#' @param nax numeric range of axes to consider.
#' All by default for `scree_min`, display until `0.99` for `scree_plot`
#' @param prop numeric how many axes are enough to gather this proportion of variance.
#' Default to 1, all axes are returned
#' defaut to 1: all axis are returned
#' @return scree returns a data.frame, scree_min a numeric, scree_plot a ggplot.
#' @examples
#' # On PCA
#' iris.p <- as_PCA(prcomp(iris[, 1:4]), iris[, 5])
#' scree(iris.p)
#' scree_min(iris.p, 0.99)
#' scree_min(iris.p, 1)
#'
#' scree_plot(iris.p)
#' scree_plot(iris.p, 1:4)
#'
#' # on LDA, it uses svd
#' if (exists("olea", inherits = TRUE)) {
#'   bl <- LDA(PCA(opoly(olea)), "var")
#'   scree(bl)
#' }
#'
#' @export
#' @rdname scree
scree <- function(x, nax) {
  UseMethod("scree")}

#' @export
#' @rdname scree
scree.PCA <- function(x, nax){
  # calculate proportion for each axi
  eig <- (x$sdev^2)
  eig <- eig / sum(eig)
  # if nax not provided, take all
  if (missing(nax)){
    nax <- 1:length(eig)
  }
  # return a data_frame
  dplyr::tibble(axis=nax,
                    proportion=eig[nax],
                    cumsum=cumsum(eig)[nax])
}

#' @export
#' @rdname scree
scree.LDA <- function(x, nax){
  eig <- (x$mod$svd^2)
  eig <- eig / sum(eig)

  # if nax not provided, take all
  if (missing(nax)){
    nax <- 1:length(eig)
  }
  # return a data_frame
  dplyr::tibble(axis=nax,
                    proportion=eig[nax],
                    cumsum=cumsum(eig)[nax])

}

#' @export
#' @rdname scree
scree_min <- function(x, prop){
  # early return if prop is missing
  if (missing(prop)){
    cat("`prop` not provided. All axes returned\n")
    return(nrow(scree(x)))
  }
  enough <- scree(x)$cumsum >= prop
  ifelse(any(enough), min(which(enough)), length(enough))
}

#' @export
#' @rdname scree
scree_plot <- function(x, nax){
  # if missing,e neough to gather 99%
  if (missing(nax))
    nax <- 1:scree_min(x, 0.99)
  # obtain the df
  df <- scree(x, nax)
  # for entire x-axis
  df$axis <- ordered(df$axis)
  ggplot(df) +
    aes(x = .data$axis, y = .data$proportion) +
    geom_bar(stat="identity") +
  geom_text(label=round(df$cumsum, 3), vjust=0) +
    labs(x="Components", y="Proportion")
}


#### borrowed from ggplot2 by Hadley



##### end PCA plotters
