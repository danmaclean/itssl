#' Potato scab infection under sulfur treatments
#'
#' A small, real field experiment in which sulfur was applied to potato plots,
#' either in autumn ("fall") or spring and at three different rates, alongside
#' an untreated control. Each plot was scored for the percentage of the tuber
#' surface affected by scab. Because the treatment is both a dose (how much
#' sulfur) and a category (when it was applied), this one little dataset can
#' illustrate a straight-line relationship, a two-group comparison and a
#' several-group comparison.
#'
#' @format A data frame with 32 rows and 6 variables:
#' \describe{
#'   \item{infection}{percentage of the tuber surface affected by scab}
#'   \item{sulfur}{sulfur dose applied (0 = none, then 3, 6, 12 in the
#'     original coded units)}
#'   \item{season}{when the sulfur was applied: \code{none}, \code{fall} or
#'     \code{spring}}
#'   \item{treatment}{the original treatment code (e.g. \code{F3} = fall,
#'     dose 3; \code{O} = untreated control)}
#'   \item{row}{plot row position in the field}
#'   \item{col}{plot column position in the field}
#' }
#' @source W. G. Cochran and G. M. Cox (1957) \emph{Experimental Designs},
#'   2nd ed. John Wiley, New York. Obtained via the \pkg{agridat} package
#'   (dataset \code{cochran.crd}).
#' @references Tamura, R. N., Nelson, L. A. and Naderman, G. C. (1988). An
#'   investigation of the validity and usefulness of trend analysis for field
#'   plot data. \emph{Agronomy Journal}, 80, 712-718.
#' @examples
#' lm(infection ~ sulfur, data = potato_scab)
"potato_scab"

#' Potato cyst-nematode resistance across genotypes and populations
#'
#' Real data on the number of potato cyst nematode cysts that formed on each of
#' 11 potato genotypes when challenged with each of 5 different nematode
#' populations. Because every genotype meets every population, the data form a
#' genotype-by-population grid -- ideal for asking whether resistance depends on
#' which nematode population is doing the attacking (a statistical interaction).
#'
#' @format A data frame with 55 rows and 3 variables:
#' \describe{
#'   \item{genotype}{potato genotype (11 levels)}
#'   \item{population}{potato cyst nematode population (5 levels)}
#'   \item{cysts}{number of cysts that formed}
#' }
#' @source F. A. van Eeuwijk (1995). Multiplicative Interaction in Generalized
#'   Linear Models. \emph{Biometrics}, 51, 1017-1032. Obtained via the
#'   \pkg{agridat} package (dataset \code{vaneeuwijk.nematodes}).
#' @references Arntzen, F. K. and van Eeuwijk, F. A. (1992). Variation in
#'   resistance level of potato genotypes and virulence level of potato cyst
#'   nematode populations. \emph{Euphytica}, 62, 135-143.
#' @examples
#' lm(cysts ~ genotype + population + genotype:population, data = potato_nematode)
"potato_nematode"

#' Potato late blight outbreaks and the weather
#'
#' For 25 years at Prosser, Washington, whether a potato late blight outbreak
#' occurred, recorded alongside the spring and summer rainfall for that year.
#' The outcome is yes/no (1/0), which makes this a natural example for logistic
#' regression: can we predict an outbreak from the weather?
#'
#' @format A data frame with 25 rows and 6 variables:
#' \describe{
#'   \item{year}{calendar year}
#'   \item{blight}{whether a blight outbreak was detected (1 = yes, 0 = no)}
#'   \item{rain_spring}{number of rainy days in April and May}
#'   \item{rain_summer}{number of rainy days in July and August}
#'   \item{precip_may}{precipitation in May on days warmer than 5C (mm)}
#'   \item{area}{area affected by blight (hectares)}
#' }
#' @source Johnson, D. A., Alldredge, J. R. and Vakoch, D. L. (1996). Potato
#'   late blight forecasting models for the semiarid environment of
#'   south-central Washington. \emph{Phytopathology}, 86, 480-484. Obtained via
#'   the \pkg{agridat} package (dataset \code{johnson.blight}).
#' @examples
#' glm(blight ~ rain_spring, data = potato_blight, family = binomial)
"potato_blight"
