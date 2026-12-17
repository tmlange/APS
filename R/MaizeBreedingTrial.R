#' Maize breeding trial data
#'
#' A simulated maize breeding data set consisting of phenotypic and genotypic
#' information for a set of individuals. The data are split into two objects:
#' \code{phenotype} and \code{genotype} which are intended to be used together. 
#'
#' @details
#' The \code{phenotype} data frame contains observed trait values while
#' \code{genotype} contains SNP marker information for the same individuals.
#' Rows describe the same individuals across both data sets.
#' The datasets can be accessed directly after loading the package:
#' \code{phenotype} and \code{genotype}.
#'
#' @name MaizeBreedingTrial
#' @aliases phenotype genotype
#' 
#' @docType data
#'
#' @format
#' \describe{
#'   \item{\code{phenotype}}{A data frame with 250 rows and 4 variables:
#'     \describe{
#'       \item{ID}{Genotype identifier}
#'       \item{yield}{Simulated maize yield}
#'       \item{leafblight}{Simulated scoring data regarding the infection of maize genotypes with leaf blight}
#'       \item{maturityclass}{Simulated maturity class of the genotypes}
#'     }
#'   }
#'   \item{\code{genotype}}{A data frame with 250 rows and 5001 variables:
#'     \describe{
#'       \item{ID}{Genotype identifier}
#'       \item{SNP_YLD_*}{Genomic markers affecting the maize yield}
#'       \item{SNP_LBS_*}{Genomic markers affecting the leaf blight scoring}
#'       \item{SNP_MAT_*}{Genomic markers affecting the maturity class}
#'       \item{SNP_LD_*}{Genomic markers being highly correlated with the causal genomic markers}
#'       \item{SNP_RND_*}{Genomic markers containing random values}
#'     }
#'   }
#' }
#'
#' @references This artificial data set was created for the APS package.
#' @keywords datasets
#'
#' @usage
#' phenotype
#' genotype
#'
#' @examples
#' head(phenotype)
#' genotype[1:5,1:5]
NULL