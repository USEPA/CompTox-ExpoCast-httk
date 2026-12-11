#' httkpop: Virtual population generator for HTTK.
#' 
#' The httkpop package generates virtual population physiologies for use in 
#' population TK.
#'
#' To simulate inter-individual variability in the TK model, a MC approach
#' is used: the model parameters are sampled from known or assumed
#' distributions, and the model is evaluated for each sampled set of
#' parameters. To simulate variability across subpopulations, the MC approach
#' needs to capture the parameter correlation structure. For example,
#' kidney function changes with age \insertCite{levey2009new}{httk}, thus the
#' distribution of GFR is likely different in 6-year-olds than in 65-year-olds.
#' To directly measure the parameter correlation structure, all parameters
#' need to be measured in each individual in a representative
#' sample population. Such direct measurements are extremely limited.
#' However, the correlation structure of the physiological parameters can
#' be inferred from their known individual correlations with demographic
#' and anthropometric quantities for which direct population measurements
#' do exist. These quantities are sex, race/ethnicity, age, height, and
#' weight \insertCite{howgate2006prediction,jamei2009framework,johnson2006prediction,mcnally2014popgen,price2003modeling}{httk}.
#' Direct measurements of these
#' quantities in a large, representative sample of the U.S. population are
#' publicly available from NHANES. NHANES also includes laboratory
#' measurements, including both serum creatinine, which can be used to
#' estimate GFR \insertCite{levey2009new}{httk}, and hematocrit. For conciseness, sex,
#' race/ethnicity, age, height, weight, serum creatinine, and hematocrit
#' will be called the NHANES quantities.
#'
#' HTTK-Pop's correlated MC approach begins by sampling from the
#' joint distribution of the NHANES quantities to simulate a population.
#' Then, for each individual in the simulated population, HTTK-Pop
#' predicts the physiological parameters from the NHANES
#' quantities using regression equations from the literature 
#' \insertCite{barter2007scaling,baxter2011bone,bosgra2012improved,koo2000physiologic,levey2009new,looker2013total,mcnally2014popgen,ogiu1997statistical,price2003modeling,schwartz2009measurement,webber2012age}{httk}.
#' Correlations among the physiological parameters are induced by
#' their mutual dependence on the correlated NHANES quantities. Finally,
#' residual variability is added to the predicted physiological parameters
#' using estimates of residual marginal variance (that is, variance not explained
#' by the regressions on the NHANES quantities) 
#' \insertCite{mcnally2014popgen}{httk}.
#' 
#' Data were combined from the three most recent publicly-available
#' NHANES cycles: 2007-2008, 2009-2010, and 2011-2012. For each
#' cycle, some NHANES quantities - height, weight, serum creatinine,
#' and hematocrit - were measured only in a subset of respondents. Only
#' these subsets were included in HTTK-Pop. The pooled subsets from the
#' three cycles contained 29,353 unique respondents. Some respondents
#' were excluded from analysis: those with age recorded as 80 years (because
#' all NHANES respondents 80 years and older were marked as
#' "80"); those with missing height, weight or hematocrit data; and those
#' aged 12 years or older with missing serum creatinine data. These criteria
#' excluded 4807 respondents, leaving 24,546 unique respondents. Each
#' NHANES respondent was assigned a cycle-specific sample weight,
#' which can be interpreted as the number of individuals in the total U.S.
#' population represented by each NHANES respondent in each cycle
#' \insertCite{johnson2013national}{httk}. Because data from three cycles were combined,
#' the sample weights were rescaled (divided by the number of cycles
#' being combined, as recommended in NHANES data analysis documentation)
#' \insertCite{johnson2013national}{httk}. To handle the complex NHANES
#' sampling structure, the R survey package was used to analyze the
#' NHANES data \insertCite{lumley2004analysis}{httk}. 
#'
#' To allow generation of virtual populations specified by weight class,
#' we coded a categorical variable for each NHANES respondent. The
#' categories Underweight, Normal, Overweight, or Obese were assigned
#' based on weight, age, and height/length 
#' \insertCite{grummer2010use,kuczmarski20022000,ogden2014prevalence,world2006child,anthroplus2009personal}{httk}.

#' We implemented two population simulation methods within HTTK-Pop:
#' the direct-resampling method and the virtual-individuals method.
#' The direct-resampling method simulated a population by sampling
#' NHANES respondents with replacement, with probabilities proportional
#' to the sample weights. Each individual in the resulting simulated population
#' was an NHANES respondent, identified by a unique NHANES
#' sequence number. By contrast, the second method generates "virtual
#' individuals" - sets of NHANES quantities that obey the approximate
#' joint distribution of the NHANES quantities (calculated using weighted
#' smoothing functions and kernel density estimators), but do not necessarily correspond to
#' any particular NHANES respondent. The direct-resampling method removed
#' the possibility of generating unrealistic combinations of the
#' NHANES quantities; the virtual-individuals method allowed the use of
#' interpolation to simulate subpopulations represented by only a small
#' number of NHANES respondents. 
#' 
#' For either method, HTTK-Pop
#' takes optional specifications about the population to be simulated
#' and then samples from the appropriate conditional joint
#' distribution of the NHANES quantities.
#' 
#' Once HTTK-Pop has simulated a population characterized by the
#' NHANES quantities, the physiological parameters of the TK model
#'  are predicted from the NHANES quantities using regression
#' equations from the literature. Liver mass was predicted for individuals
#' over age 18 using allometric scaling with height from Reference Man
#' \insertCite{valentin2002basic}{httk},
#' and for individuals under 18 using regression relationships
#' with height and weight published by 
#' \insertCite{ogiu1997statistical;textual}{httk}.
#' Residual marginal variability was added for each individual as in
#' PopGen \insertCite{mcnally2014popgen}{httk}. 
#' Similarly, hepatic portal vein blood
#' flows (in L/h) are predicted as fixed fractions of a cardiac output allometrically
#' scaled with height from Reference Man \insertCite{valentin2002basic}{httk},
#' and residual marginal variability is added for each individual 
#' \insertCite{mcnally2014popgen}{httk}. 
#' Glomerular filtration rate (GFR) (in L/h/1.73 m2 body
#' surface area) is predicted from age, race, sex, and serum creatinine
#' using the CKD-EPI equation, for individuals over age 18 
#' \insertCite{levey2009new}{httk}. 
#' For individuals under age 18, GFR is estimated from body surface
#' area (BSA) 
#' \insertCite{johnson2006prediction}{httk}; BSA is predicted using Mosteller's
#' formula 
#' \insertCite{verbraecken2006body}{httk} for adults and Haycock's
#' formula \insertCite{haycock1978geometric}{httk} for children. 
#' Hepatocellularity (in millions
#' of cells per gram of liver tissue) is predicted from age using an
#' equation developed by \insertCite{barter2007scaling;textual}{httk}. 
#' Hematocrit is estimated
#' from NHANES data for individuals 1 year and older. For individuals
#' younger than 1 year, for whom NHANES did not measure hematocrit
#' directly, hematocrit was predicted from age in months, using published
#' reference ranges \insertCite{lubin1993reference}{httk}.
#' 
#' In addition to the HTTK physiological parameters, the HTTK models
#' include chemical-specific parameters representing the fraction of chemical
#' unbound in plasma (Fup) and intrinsic clearance (CLint). Because
#' these parameters represent interactions of the chemical with the body,
#' their values will vary between individuals. To simulate this variability,
#' Fub and CLint were included in MC simulations, by sampling from estimated
#' or assumed distributions for the parameters defining them.
#' 
#' Variability in hematocrit was simulated either using NHANES data
#' (for individuals ages 1 and older) or using age-based reference ranges
#' (for individuals under age 1). Fup was treated as a random variable
#' obeying a distribution censored below the average limit of quantification
#' (LOQ) of the in vitro assay. Specifically, Fup was assumed to obey a
#' normal distribution truncated below at 0 and above at 1, centered at the
#' Fup value measured in vitro, with a 30% coefficient of variation. Below
#' the average LOQ (0.01), Fup was instead drawn from a uniform distribution
#' between 0 and 0.01. Fup was assumed to be independent of all
#' other parameters. This censored normal distribution was chosen to
#' match that used in \insertCite{wambaugh2015toxicokinetic}{httk}.
#' 
#' Variability in hepatocellularity (106 cells/g liver) and Mliver (kg)
#' were simulated. The remaining source of variability in CLint,h is variability
#' in CLint, which was simulated using a Gaussian mixture distribution
#' to represent the population proportions of poor metabolizers
#' (PMs) and non-PMs of each substance. The true prevalence of PMs is
#' isozyme-specific 
#' \insertCite{ma2002genetic,yasuda2008role}{httk};
#' however, isozyme-specific metabolism data were not available for the majority of
#' chemicals considered. We therefore made a simplifying assumption that
#' 5% of the population are PMs, metabolizing each substance ten times
#' slower than average.
#' With 95% probability, CLint was drawn from a non-PM distribution:
#' a normal distribution truncated below at zero, centered at the value
#' measured in vitro, with a 30% coefficient of variation. With 5% probability,
#' CLint was drawn from a PM distribution: a truncated normal
#' distribution centered on one-tenth of the in vitro value with 30% CV.
#' Both CLint itself and the probability of being a PM were assumed to be
#' independent of all other parameters. The truncated normal non-PM
#' distribution was chosen because it has been used (with 100% probability)
#' in previous work 
#' \insertCite{rotroff2010incorporating,wambaugh2015toxicokinetic,wetmore2014incorporating,wetmore2015incorporating,wetmore2012integration}{httk};
#' the PM distribution was chosen to comport with the non-PM distribution.
#' 
#' @name httkpop
#' @section Main function to generate a population: 
#' If you just want to generate
#'   a table of (chemical-independent) population physiology parameters, use 
#'   \code{\link{httkpop_generate}}.
#'   
#' @section Using HTTK-Pop with HTTK: 
#' To generate a population and then run an 
#'   HTTK model for that population, the workflow is as follows: \enumerate{ 
#'   \item Generate a population using \code{\link{httkpop_generate}}. \item For
#'   a given HTTK chemical and general model, convert the population data to 
#'   corresponding sets of HTTK model parameters using 
#'   \code{\link{httkpop_mc}}.}
#'   
#'   
#' @import data.table
#'
#' @concept httk-pop
#'
#' @author Caroline Ring
#'
#' @references 
#' \insertAllCited{}
#' 
#' \insertRef{ring2017identifying}{httk}
#' 
#' \insertRef{breen2022simulating}{httk}     
NULL

#' @keywords internal
"_PACKAGE"