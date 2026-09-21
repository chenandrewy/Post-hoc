# Shared setup for all scripts: libraries, ggplot theme and fonts, colors.
#
# Run:     source(here("Code", "helpers", "setup.r")) first, from any script
# Inputs:  none
# Outputs: attached packages, theme_set(), MAT* color constants, lsos()

#%% Libraries ==============================================

library(tidyverse)
library(data.table)
library(ggplot2)
library(foreach)
library(gridExtra)
library(extrafont)

#%% ggplot theme and fonts ==============================================

# font_import() # uncomment to import fonts (can take a few minutes)
FONTSELECT <- "Palatino Linotype"
fonts <- fonttable()

# load fonts if needed
if (!FONTSELECT %in% fonts$FamilyName) {
  loadfonts()
}

# Use pretty font if available
if (FONTSELECT %in% fonts$FamilyName){
  theme_set(
    theme_minimal(base_family = FONTSELECT)
  )
} else {
  theme_set(theme_minimal())
}

#%% Colors ==============================================

MATBLUE <- rgb(0, 0.4470, 0.7410)
MATORANGE <- rgb(0.8500, 0.3250, 0.0980)
MATYELLOW <- rgb(0.9290, 0.6940, 0.1250)
MATPURPLE <- rgb(0.4940, 0.1840, 0.5560)
MATGREEN <- rgb(0.4660, 0.6740, 0.1880)
MATCYAN <- rgb(0.3010, 0.7450, 0.9330)
MATRED <- rgb(0.6350, 0.0780, 0.1840)

#%% Object listing ==============================================

# improved list of objects
.ls.objects <- function (pos = 1, pattern, order.by,
                         decreasing=FALSE, head=FALSE, n=5) {
  napply <- function(names, fn) sapply(names, function(x)
    fn(get(x, pos = pos)))
  names <- ls(pos = pos, pattern = pattern)
  obj.class <- napply(names, function(x) as.character(class(x))[1])
  obj.mode <- napply(names, mode)
  obj.type <- ifelse(is.na(obj.class), obj.mode, obj.class)
  obj.prettysize <- napply(names, function(x) {
    format(utils::object.size(x), units = "auto") })
  obj.size <- napply(names, object.size)
  obj.dim <- t(napply(names, function(x)
    as.numeric(dim(x))[1:2]))
  vec <- is.na(obj.dim)[, 1] & (obj.type != "function")
  obj.dim[vec, 1] <- napply(names, length)[vec]
  out <- data.frame(obj.type, obj.size, obj.prettysize, obj.dim)
  names(out) <- c("Type", "Size", "PrettySize", "Length/Rows", "Columns")
  if (!missing(order.by))
    out <- out[order(out[[order.by]], decreasing=decreasing), ]
  if (head)
    out <- head(out, n)
  out
}

# shorthand
lsos <- function(..., n=10) {
  .ls.objects(..., order.by="Size", decreasing=TRUE, head=TRUE, n=n)
}
