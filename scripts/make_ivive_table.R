#
# Function to create all the rows of info for a particular chemical:
#
make.ivive.table <- function(
  this.id,
  species.list,
  model.list,
  reference.list,
  param.list,
  units.list,
  all.ids,
  RANDOM.SEED,
  which.quantiles,
  num.samples,
  measured.foral.chems,
  suppress.messages = TRUE
) {
  # Total number of unique chemicals:
  num.chems <- length(all.ids)

  # Initialize the local (chemical-specific) output table:
  output.table <- NULL

  if (!suppress.messages) {
    print(paste(this.id, "-", which(this.id == all.ids), "of", num.chems))
  }
  for (this.species in tolower(species.list)) {
    if (!suppress.messages) {
      print(this.species)
    }
    # get_cheminfo now caches its results automatically, so instead of
    # maintaining a separate HTTK.data.list lookup built once up front, we
    # check directly whether this chemical has genuine species-specific data
    # (default.to.human = FALSE) under any of the requested models:
    has.species.data <- any(sapply(model.list, function(this.model) {
      this.id %in%
        httk::get_cheminfo(
          model = this.model,
          species = this.species,
          info = "DTXSID",
          default.to.human = FALSE,
          suppress.messages = TRUE
        )
    }))
    if (has.species.data) {
      default.to.human <- FALSE
    } else {
      default.to.human <- TRUE
    }
    # Test to see if we found this chemical at all (in any model, defaulting
    # to human data if necessary):
    found.chemical <- any(sapply(model.list, function(this.model) {
      this.id %in%
        httk::get_cheminfo(
          model = this.model,
          species = this.species,
          info = "DTXSID",
          suppress.messages = TRUE
        )
    }))
    # Test to see if we found this chemical in any of the requested models:
    if (found.chemical) {
      # Run the model parameterization functions initially so that if all that is
      # needed is a point estimated parameter value (as opposed to a Monte Carlo simulation)
      # we don't waste time reparamterizing the model
      these.model.params <- list()
      for (this.model in model.list) {
        if (
          this.id %in%
            httk::get_cheminfo(
              model = this.model,
              species = this.species,
              info = "DTXSID",
              suppress.messages = TRUE
            )
        ) {
          if (!suppress.messages) {
            cat(paste0(
              "Generating ",
              this.model,
              " parameters for ",
              this.id,
              "...\n"
            ))
          }
          these.model.params[[this.model]] <-
            try(
              do.call(
                parameterize_model,
                args = list(
                  dtxsid = this.id,
                  species = this.species,
                  default.to.human = default.to.human,
                  model = this.model
                )
              ),
              silent = TRUE
            )
        }
      }
      #
      # Caclulate ionization state at pH 7.4:
      #
      this.charge <- try(calc_ionization(dtxsid = this.id, pH = 7.4))
      #
      # Determine if we use an in vivo measured Foral to make predicitons:
      #
      if (this.id %in% measured.foral.chems) {
        this.InVivoForal <- 1
      } else {
        this.InVivoForal <- 0
      }
      # Now for the big loop pulling all the needed parameters:
      for (this.param in param.list) {
        if (!suppress.messages) {
          cat(paste0(this.param, "\n"))
        }
        this.row <- data.frame(
          DTXSID = this.id,
          Parameter = this.param,
          Measured = NA,
          Predicted = NA,
          Units = units.list[[this.param]],
          Route = NA,
          Dose.Units = NA,
          Model = NA,
          Reference = NA,
          Percentile = NA,
          Uncertainty = NA,
          Variability = NA,
          InVivoForal = NA,
          Species = this.species,
          Data.Source.Species = ifelse(
            tolower(this.species) == "human" |
              default.to.human,
            "human",
            this.species
          )
        )
        # Vd:
        if (this.param == "Vd") {
          for (this.model in model.list) {
            if (
              this.id %in%
                httk::get_cheminfo(
                  model = this.model,
                  species = this.species,
                  info = "DTXSID",
                  suppress.messages = TRUE
                )
            ) {
              if ("Vdist" %in% names(these.model.params[[this.model]])) {
                this.row$Predicted <- these.model.params[[this.model]][[
                  "Vdist"
                ]]
                this.row$Model <- this.model
                this.row$Reference <- REFERENCE.LIST["Vdist"]
                output.table <- rbind(output.table, this.row)
              }
            }
          }
          # Kwater2air:
        } else if (this.param == "Kwater2air") {
          for (this.model in model.list) {
            if (
              this.id %in%
                httk::get_cheminfo(
                  model = this.model,
                  species = this.species,
                  info = "DTXSID",
                  suppress.messages = TRUE
                )
            ) {
              if ("Kblood2air" %in% names(these.model.params[[this.model]])) {
                this.row$Predicted <- try(
                  calc_kair(
                    dtxsid = this.id,
                    suppress.messages = TRUE
                  )$Kwater2air
                )
                this.row$Model <- this.model
                this.row$Reference <- REFERENCE.LIST["Kwater2air"]
                output.table <- rbind(output.table, this.row)
              }
            }
          }
          # TK.Half.Life:
        } else if (this.param == "TK.Half.Life") {
          for (this.model in model.list) {
            if (
              this.id %in%
                httk::get_cheminfo(
                  model = this.model,
                  species = this.species,
                  info = "DTXSID",
                  suppress.messages = TRUE
                )
            ) {
              this.tkhalflife <- try(
                calc_half_life(
                  parameters = these.model.params[[this.model]],
                  model = this.model,
                  suppress.messages = TRUE
                ),
                silent = TRUE
              )
              if (!inherits(this.tkhalflife, "try-error")) {
                this.row$Model <- this.model
                this.row$Predicted <- this.tkhalflife
                this.row$Reference <- reference.list[this.model]
                output.table <- rbind(output.table, this.row)
              }
            }
          }
          # total clearance:
        } else if (this.param == "Cltot") {
          for (this.model in model.list) {
            if (
              this.id %in%
                httk::get_cheminfo(
                  model = this.model,
                  species = this.species,
                  info = "DTXSID",
                  suppress.messages = TRUE
                )
            ) {
              this.cltot <- try(
                calc_total_clearance(
                  parameters = these.model.params[[this.model]],
                  model = this.model,
                  suppress.messages = TRUE
                ),
                silent = TRUE
              )
              if (!inherits(this.cltot, "try-error")) {
                this.row$Model <- this.model
                this.row$Predicted <- this.cltot
                this.row$Reference <- reference.list[this.model]
                output.table <- rbind(output.table, this.row)
              }
            }
          }
          # Foral:
        } else if (this.param %in% "Foral") {
          this.foral <- NA
          for (this.model in model.list) {
            if (
              this.id %in%
                httk::get_cheminfo(
                  model = this.model,
                  species = this.species,
                  info = "DTXSID",
                  suppress.messages = TRUE
                )
            ) {
              this.foral.pred <- NA
              if (this.InVivoForal) {
                params.with.Foral <-
                  try(
                    parameterize_model(
                      dtxsid = this.id,
                      species = this.species,
                      default.to.human = default.to.human,
                      model = this.model,
                      Caco2.options = list(
                        overwrite.invivo = TRUE
                      )
                    ),
                    silent = TRUE
                  )
              }
              if (
                all(
                  c("hepatic.bioavailability", "Fabsgut") %in%
                    names(these.model.params[[this.model]])
                )
              ) {
                this.foral <- signif(
                  these.model.params[[this.model]][[
                    "hepatic.bioavailability"
                  ]] *
                    these.model.params[[this.model]][["Fabsgut"]],
                  4
                )
                if (this.InVivoForal) {
                  this.foral.pred <-
                    signif(
                      params.with.Foral[["hepatic.bioavailability"]] *
                        params.with.Foral[["Fabsgut"]],
                      4
                    )
                } else {
                  this.foral.pred <- NA
                }
              } else if (
                all(
                  c("Fabsgut") %in%
                    names(these.model.params[[this.model]])
                )
              ) {
                this.foral <- try(
                  signif(
                    these.model.params[[this.model]][["Fabsgut"]] *
                      calc_hep_bioavailability(
                        parameters = these.model.params[[this.model]],
                        suppress.messages = TRUE,
                        species = this.species
                      ),
                    4
                  ),
                  silent = TRUE
                )
                if (this.InVivoForal) {
                  this.foral.pred <-
                    try(
                      signif(
                        params.with.Foral[["Fabsgut"]] *
                          calc_hep_bioavailability(
                            parameters = params.with.Foral,
                            suppress.messages = TRUE,
                            species = this.species
                          ),
                        4
                      ),
                      silent = TRUE
                    )
                } else {
                  this.foral.pred <- NA
                }
              }
              #
              # HTTK by default replaces predicted Foral with measured Foral if available, need
              # to document whether this is a prediction or measured value:
              #
              if (!inherits(this.foral, "try-error")) {
                if (this.InVivoForal) {
                  this.row$Measured <- this.foral
                  this.row$Predicted <- this.foral.pred
                } else {
                  this.row$Measured <- NA
                  this.row$Predicted <- this.foral
                }
                this.row$Model <- this.model
                this.row$Reference <- REFERENCE.LIST["Foral"]
                output.table <- rbind(output.table, this.row)
              }
            }
          }
          # kgutabs:
        } else if (this.param %in% "kgutabs") {
          for (this.model in model.list) {
            if (
              this.id %in%
                httk::get_cheminfo(
                  model = this.model,
                  species = this.species,
                  info = "DTXSID",
                  suppress.messages = TRUE
                )
            ) {
              if ("kgutabs" %in% names(these.model.params[[this.model]])) {
                this.kgutabs <- these.model.params[[this.model]][["kgutabs"]]
              } else {
                this.kgutabs <- NA
              }
              if (!inherits(this.kgutabs, "try-error")) {
                this.row$Predicted <- this.kgutabs
                this.row$Model <- this.model
                this.row$Reference <- REFERENCE.LIST["kgutabs"]
                output.table <- rbind(output.table, this.row)
              }
            }
          }
          # Days to Css:
        } else if (this.param == "Days.Css") {
          for (this.model in model.list) {
            if (
              this.id %in%
                httk::get_cheminfo(
                  model = this.model,
                  species = this.species,
                  info = "DTXSID",
                  suppress.messages = TRUE
                )
            ) {
              for (this.route in ROUTES) {
                if (
                  this.route %in%
                    names(get_modelinfo(
                      "routes",
                      model = this.model,
                      suppress.messages = TRUE
                    ))
                ) {
                  if (
                    !is.null(get_modelinfo(
                      "analytic.css.func",
                      model = this.model,
                      suppress.messages = TRUE
                    ))
                  ) {
                    this.dayscss <- try(
                      calc_css(
                        parameters = these.model.params[[this.model]],
                        model = this.model,
                        route = this.route,
                        f = 0.0001, # How close to analytic value do we need to get?
                        dose.units = gsub(
                          "/day",
                          "",
                          ROUTE.DOSE.UNITS[[this.route]]
                        ),
                        suppress.messages = TRUE
                      )$the.day,
                      silent = TRUE
                    )
                    if (!inherits(this.dayscss, "try-error")) {
                      this.row$Predicted <- this.dayscss
                      this.row$Model <- this.model
                      this.row$Route <- this.route
                      this.row$Reference <- reference.list[this.model]
                      output.table <- rbind(output.table, this.row)
                    }
                  }
                }
              }
            }
          }
          # ionization state in plasma:
        } else if (this.param == "PlasmaIonization") {
          if (!("try-error" %in% class(this.charge))) {
            if (this.charge[["fraction_neutral"]] > 0.5) {
              PlasmaIonization <- "neutral"
            } else if (this.charge[["fraction_negative"]] > 0.5) {
              PlasmaIonization <- "acid"
            } else if (this.charge[["fraction_positive"]] > 0.5) {
              PlasmaIonization <- "basic"
            } else if (this.charge[["fraction_zwitter"]] > 0.5) {
              PlasmaIonization <- "Zwitterion"
            } else {
              PlasmaIonization <- "mixed"
            }
            this.row$Predicted <- PlasmaIonization
            this.row$Reference <- "https://doi.org/10.1007/s10928-017-9548-7"
            output.table <- rbind(output.table, this.row)
          }
          # Dow74 and
        } else if (this.param == "Dow74") {
          if (!("try-error" %in% class(this.charge))) {
            this.logP <- get_physchem_param(param = "logP", dtxsid = this.id)
            this.dow <- calc_dow(
              Pow = 10^as.numeric(this.logP),
              pH = 7.4,
              fraction_charged = this.charge[["fraction_charged"]]
            )
            this.row$Predicted <- this.dow
            this.row$Reference <- "https://doi.org/10.1007/s10928-017-9548-7"
            output.table <- rbind(output.table, this.row)
          }
          # Css IVIVE Factor calculated various ways:
        } else if (this.param == "Css") {
          for (this.model in model.list) {
            if (
              this.id %in%
                httk::get_cheminfo(
                  model = this.model,
                  species = this.species,
                  info = "DTXSID",
                  suppress.messages = TRUE
                )
            ) {
              for (this.route in ROUTES) {
                if (
                  this.route %in%
                    names(get_modelinfo(
                      "routes",
                      model = this.model,
                      suppress.messages = TRUE
                    ))
                ) {
                  this.row$Route <- this.route
                  this.dose.units <- ROUTE.DOSE.UNITS[[this.route]]
                  this.row$Dose.Units <- this.dose.units
                  if (!suppress.messages) {
                    print(paste(this.model, "-", this.route))
                  }
                  #
                  # Calculate Css without Monte Carlo:
                  #
                  if (
                    !is.null(get_modelinfo(
                      "analytic.css.func",
                      model = this.model,
                      suppress.messages = TRUE
                    ))
                  ) {
                    this.css <- try(
                      calc_analytic_css(
                        parameters = these.model.params[[this.model]],
                        model = this.model,
                        output.units = CSS.UNITS,
                        route = this.route,
                        dose.units = this.dose.units,
                        suppress.messages = TRUE
                      ),
                      silent = TRUE
                    )
                    if (!inherits(this.css, "try-error")) {
                      this.row$Model <- this.model
                      this.row$Predicted <- this.css
                      this.row$Percentile <- NA
                      this.row$Variability <- 0
                      this.row$Uncertainty <- 0
                      this.row$InVivoForal <- this.InVivoForal
                      this.row$Reference <- reference.list[this.model]
                      output.table <- rbind(output.table, this.row)
                    }
                    #
                    # If the predictions typically use an In Vivo Foral,
                    # make one prediction without for model evaluation
                    #
                    if (this.InVivoForal & this.route == "oral") {
                      this.css <- try(
                        calc_analytic_css(
                          dtxsid = this.id,
                          model = this.model,
                          route = this.route,
                          dose.units = this.dose.units,
                          output.units = CSS.UNITS,
                          parameterize.args.list = list(
                            Caco2.options = list(overwrite.invivo = TRUE)
                          ),
                          suppress.messages = TRUE
                        ),
                        silent = TRUE
                      )
                      if (!inherits(this.css, "try-error")) {
                        this.row$Model <- this.model
                        this.row$Predicted <- this.css
                        this.row$Percentile <- NA
                        this.row$Variability <- 0
                        this.row$Uncertainty <- 0
                        this.row$InVivoForal <- 0
                        this.row$Reference <- reference.list[this.model]
                        output.table <- rbind(output.table, this.row)
                      }
                    }
                  } else {
                    # If no analytic function for Css, try using calc_css to solve ODE's:
                    if (
                      this.route == "dermal" &
                        this.model == "dermal_1subcomp" &
                        this.id %in%
                          httk::get_cheminfo(
                            model = "dermal_1subcomp",
                            species = this.species,
                            info = "DTXSID",
                            suppress.messages = TRUE
                          )
                    ) {
                      this.row$Route <- this.route
                      this.row$Dose.Units <- this.dose.units
                      out <- try(
                        solve_dermal_pbtk(
                          dtxsid = this.id,
                          days = max(dosing.dermal$time),
                          route = this.route,
                          dosing.dermal = dosing.dermal,
                          input.units = this.dose.units,
                          dose.duration.units = "hr",
                          washoff = TRUE,
                          Vvehicle = 1,
                          InfiniteDose = TRUE,
                          output.units = CSS.UNITS,
                          suppress.messages = TRUE
                        ),
                        silent = TRUE
                      )
                      this.css <- try(
                        signif(
                          mean(out[nrow(out) + seq(-20, 0), "Cplasma"]),
                          3
                        ),
                        silent = TRUE
                      )
                      if (!inherits(this.css, "try-error")) {
                        this.row$Model <- this.model
                        this.row$Predicted <- this.css
                        this.row$Percentile <- NA
                        this.row$Variability <- 0
                        this.row$Uncertainty <- 0
                        this.row$InVivoForal <- this.InVivoForal
                        this.row$Reference <- reference.list[this.model]
                        output.table <- rbind(output.table, this.row)
                      }
                    }
                  }
                  # If the model works with Monte Carlo, calculate the Css distributons:
                  #
                  if (
                    get_modelinfo(
                      "monte.carlo",
                      model = this.model,
                      suppress.messages = TRUE
                    )
                  ) {
                    # For reproducible pseudo-random numbers:
                    set.seed(RANDOM.SEED)
                    # SHOULD GENERATE A SINGLE POPULATION FOR RERUNS +- UNCERTAINTY +- VARIABILITY
                    # Cohorts -- median Css with U and V
                    # Upper 95 with U and V
                    this.css <- try(
                      calc_mc_css(
                        which.quantile = which.quantiles,
                        samples = num.samples,
                        output.units = CSS.UNITS,
                        model = this.model,
                        calc.analytic.css.arg.list = list(
                          route = this.route,
                          dose.units = this.dose.units
                        ),
                        suppress.messages = TRUE,
                        parameters = these.model.params[[this.model]]
                      ),
                      silent = TRUE
                    )
                    if (!inherits(this.css, "try-error")) {
                      for (this.quantile in names(this.css)) {
                        this.row$Model <- this.model
                        this.row$Predicted <- this.css[this.quantile]
                        this.row$Percentile <- this.quantile
                        this.row$Variability <- 1
                        this.row$Uncertainty <- 1
                        this.row$InVivoForal <- this.InVivoForal
                        this.row$Reference <- reference.list[this.model]
                        output.table <- rbind(output.table, this.row)
                      }
                    }
                    # Upper 95 with U only
                    set.seed(RANDOM.SEED)
                    this.css <- try(
                      calc_mc_css(
                        httkpop = FALSE,
                        which.quantile = which.quantiles,
                        samples = num.samples,
                        output.units = CSS.UNITS,
                        calc.analytic.css.arg.list = list(
                          route = this.route,
                          dose.units = this.dose.units
                        ),
                        model = this.model,
                        suppress.messages = TRUE,
                        parameters = these.model.params[[this.model]]
                      ),
                      silent = TRUE
                    )
                    if (!inherits(this.css, "try-error")) {
                      for (this.quantile in names(this.css)) {
                        this.row$Model <- this.model
                        this.row$Predicted <- this.css[this.quantile]
                        this.row$Percentile <- this.quantile
                        this.row$Variability <- 0
                        this.row$Uncertainty <- 1
                        this.row$InVivoForal <- this.InVivoForal
                        this.row$Reference <- reference.list[this.model]
                        output.table <- rbind(output.table, this.row)
                      }
                    }
                    # Upper 95 with V only
                    set.seed(RANDOM.SEED)
                    this.css <- try(
                      calc_mc_css(
                        invitrouv = FALSE,
                        which.quantile = which.quantiles,
                        samples = num.samples,
                        output.units = CSS.UNITS,
                        calc.analytic.css.arg.list = list(
                          route = this.route,
                          dose.units = this.dose.units
                        ),
                        model = this.model,
                        suppress.messages = TRUE,
                        parameters = these.model.params[[this.model]]
                      ),
                      silent = TRUE
                    )
                    if (!inherits(this.css, "try-error")) {
                      for (this.quantile in names(this.css)) {
                        this.row$Model <- this.model
                        this.row$Predicted <- this.css[this.quantile]
                        this.row$Percentile <- this.quantile
                        this.row$Variability <- 1
                        this.row$Uncertainty <- 0
                        this.row$InVivoForal <- this.InVivoForal
                        this.row$Reference <- reference.list[this.model]
                        output.table <- rbind(output.table, this.row)
                      }
                    }
                  }
                }
              }
            }
          }
          # End Css (IVIVE) calculations
        }
      }
    }
  }
  return(output.table)
}
