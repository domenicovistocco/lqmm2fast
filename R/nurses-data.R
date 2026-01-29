#' Nurse Stress Study Data
#'
#' A multilevel dataset from a study on nurse stress levels.
#'
#' @format A data frame with 1000 rows and variables:
#' \describe{
#'   \item{stress}{Job-related stress score}
#'   \item{hospital}{Hospital identifier (25 hospitals)}
#'   \item{ward}{Ward identifier (100 wards)}
#'   \item{expcon}{Treatment condition (0=control, 1=experimental)}
#'   \item{age}{Nurse age in years}
#'   \item{experience}{Years of experience}
#'   \item{gender}{Gender (0=male, 1=female)}
#'   \item{wardtype}{Ward type (0=general, 1=special)}
#'   \item{hospsize}{Hospital size (0=small, 1=medium, 2=large)}
#' }
#' @source Hox, J. J., Moerbeek, M., & Van de Schoot, R. (2018).
#'   Multilevel analysis: Techniques and applications (3rd ed.). Routledge.
"nurses"
