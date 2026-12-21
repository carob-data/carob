# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Final dataset from agronomic experiment in Gumara Maksegnit (2016), as elaborated by GARC researcher in charge for this trial (Muuz Gebretsadik). Please contact author and contact person at ICARDA to obtain more detailed metadata or to propose collaboration."

notes <- "
	Seven irrigation treatments (border irrigation farmer practice vs six furrow deficit/optimum irrigation regimes in RCBD; treatment_vars = 'treatment;irrigation_method').
	Start/end dates from DataDictionary_Introduction.csv (2014-11-20 to 2016-03-24); plot_area is 9.6 m2 (3 x 3.2 m) in year 1 and 7.2 m2 (3 x 2.4 m) in year 2.
	N, P, and K fertilizer rates, yield moisture, and yield_isfresh are not reported in the dataset.
"

   uri <- "hdl:20.500.11766.1/FK2/M95ZDZ"
   group <- "agronomy"
   ff  <- carobiner::get_data(uri, path, group)

   meta <- carobiner::get_metadata(uri, path, group, major=7, minor=0,
      data_organization = "ARARI",
      publication= NA,
      project= NA,
      design= "RCBD",
      data_type= "on-farm experiment",
      response_vars= "yield",
      treatment_vars = "treatment;irrigation_method",
      carob_contributor= "Cedric Ngakou",
      carob_effort = NA,
      carob_date="2024-11-06"
   )

   FF <- ff[grepl("Onion", basename(ff))]
   treat <- read.csv(ff[basename(ff) == "Treatment.csv"], sep=";")

   ## processing data
   process <- function(f){
      r <- read.csv(f, sep=";")
      data.frame(
         planting_date = c("2014-11-20", "2015")[r$Year],
         harvest_date = c("2015", "2016-03-24")[r$Year],
         plot_area = c(3 * 3.2, 3 * 2.4)[r$Year],
         treatment = trimws(sub(":.*$", "", treat$Treatment_Detail))[r$Treatment],
         irrigation_method = ifelse(r$Treatment == 1, "border", "furrow"),
         rep = as.integer(r$Replicate),
         location = r$Site_Name,
         yield_marketable = r$Yld_Marketable,
         yield = r$Yld_Total,
         crop = "onion",
         country = "Ethiopia",
         trial_id = as.character(r$Year)
      )
   }

   d <- lapply(FF, process)
   d <- do.call(rbind, d)

   d$location[is.na(d$location)] <- "Gumara Maksegnit"
   d$on_farm <- TRUE
   d$is_survey <- FALSE
   d$inoculated <- FALSE
   d$irrigated <- TRUE
   d$yield_part <- "bulbs"

   geo <- data.frame(
      location=c("Ambachew", "Abera", "Gumara Maksegnit"),
      latitude= c(11.61237, 11.57234, 12.3813),
      longitude= c(37.4275, 37.382830, 37.5558)
   )
   d$geo_from_source <- FALSE

   d <- merge(d, geo, by="location", all.x = TRUE)

   carobiner::write_files(path, meta, d, notes=notes)
}

