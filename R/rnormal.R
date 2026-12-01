#' Generate Random Numbers from a Normal Distribution
#'
#' Generates random numbers from a normal distribution using the
#' Box-Muller transformation. Uniform random variables are generated
#' using \code{runif()} and transformed into normal random variables
#' with a specified mean and standard deviation.
#'
#' @param n Number of random values to generate. Must be a positive integer.
#' @param mu Mean of the normal distribution. Defaults to 0.
#' @param sd Standard deviation of the normal distribution.
#'   Must be a positive value. Defaults to 1.
#'
#' @return A numeric vector of length \code{n} containing random values
#'   generated from a normal distribution with mean \code{mu} and
#'   standard deviation \code{sd}.
#'
#' @details
#' The Box-Muller transformation generates a standard normal random
#' variable from two independent uniform random variables
#' \eqn{U_1, U_2 \sim U(0,1)}.
#'
#' The transformation is defined as:
#' \deqn{
#' Z = \sqrt{-2\log(1-U_1)}\cos(2\pi U_2)
#' }
#'
#' The generated standard normal variable is then transformed as:
#' \deqn{
#' X = \mu + \sigma Z
#' }
#'
#' where \eqn{\mu} is the mean and \eqn{\sigma} is the
#' standard deviation of the target normal distribution.
#'
#' @seealso \code{\link{runif}}, \code{\link{rnorm}}
#'
#' @examples
#' # Generate 1000 values from a standard normal distribution
#' x <- rnormal(1000)
#'
#' # Generate 1000 values from a normal distribution
#' # with mean 5 and standard deviation 2
#' y <- rnormal(1000, mu = 5, sd = 2)
#'
#' # Plot the generated values
#' hist(x, main = "Normal Distribution",
#'      xlab = "Values", col = "lightblue")
#'
#' @export

rnormal <- function(n, mu=0, sd=1){
  replicate(n,{
    Uo <- runif(2)
    x <- sqrt(-2*log(1-Uo[1]))*(cos(2*pi*Uo[2]))
    mu + (x*sd)
  })
}


