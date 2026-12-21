# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"The objective of the study is to test different plant arrangements between maize and Gliricidia sepium and evaluate its effects on soil quality and productivity. Below is the list of treatments applied during the experiment.
1. Traditional Maize- Groundnuts rotation [with half recommended fertilizer on maize, no fertilizer on groundnuts]
2. Maize-Groundnut rotation with Gliricidia [ Maize/Gliricidia (COMACO’s Gliricidia spacing: 5m x 1m) – Groundnuts/Gliricidia]
3. Doubled up Maize-Groundnut rotation with Gliricidia [Maize/Gliricidia (Dispersed shading spacing; 10m x 5m)/pigeonpea – Groundnuts/Gliricidia/Pigeonpea]"
  
issues <- "
	Gliricidia spacing is only in treatment text, not an explicit column.
	fertrate lists 100:0 (Compound D) on groundnuts, contradicting the abstract (no fertilizer on groundnuts).
"

notes <- "
	biomass is less than grainyield in 11 of 12 maize plots and fresh vs dry is unstated; mapped to y_residue.
	on_farm set to FALSE per on-station filename and Msekera Research Station location.
	planting_date, irrigation, and yield moisture are not reported in the dataset.
"

  uri <- "doi:10.7910/DVN/O69RDX"
  group <- "agronomy"
  ff <- carobiner::get_data(uri, path, group)
 
  meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
    project=NA,
    publication= NA,
    data_organization = "CIMMYT;ZARI",
    data_type="experiment",
    carob_contributor="Fredy Chimire",
    carob_effort = NA,
    carob_date="2024-01-16",
	treatment_vars = "intercrops",
	response_vars = "yield"
  )
   
 
  f <- ff[basename(ff) == "AR_ZAM_CIMMYT_Gliricidia_onstation_2020.csv"]
  
  # Select sheet with revised data from the excel file 
  r <- read.csv(f)
  
	d <- data.frame(
		country= r$Country,
		harvest_date=as.character(r$Year),
		rep= as.integer(r$Rep),
		crop= tolower(r$Crop),
		intercrops=tolower(r$Intercrop),
		adm2=r$District,
		location=r$Location,
		# biomass < grainyield in 11/12 maize plots; fresh vs dry unstated
		y_residue = r$biomass, 
		yield = r$grainyield,
		treatment = r$Treat
	)
	
	# fertrate = Compound D (10:20:10) : Urea (46% N) in kg/ha per codebook
	fert <- do.call(rbind, strsplit(r$fertrate, ":"))
	d$N_fertilizer <- as.numeric(fert[, 1]) * 0.10 + as.numeric(fert[, 2]) * 0.46
	d$P_fertilizer <- as.numeric(fert[, 1]) * 0.20 / 2.29
	d$K_fertilizer <- as.numeric(fert[, 1]) * 0.10 / 1.2051
	d$fertilizer_type <- ifelse(as.numeric(fert[, 2]) > 0, "D-compound; urea", "D-compound")
  
	d$crop <- gsub("groundnuts|grou", "groundnut", d$crop)
	d$crop <- gsub("pigeonpea", "pigeon pea", d$crop)
	d$intercrops <- gsub("pigeonpea", "pigeon pea", d$intercrops)
	d$intercrops <- gsub("/", ";", d$intercrops)
	d$intercrops <- gsub("nil", "none", d$intercrops)
	d$crop_rotation <- "maize;groundnut"

  # for first dataset
  
  d$is_survey <- FALSE
  d$on_farm <- FALSE
  # description of treaments
  d$treatment <- c(
	"Traditional Maize-Groundnuts rotation [with half recommended fertilizer on maize, no fertilizer on groundnuts]",
	"Maize-Groundnut rotation with Gliricidia [Maize/Gliricidia (COMACO’s Gliricidia spacing: 5m x 1m) – Groundnuts/Gliricidia]",
    "Doubled up Maize-Groundnut rotation with Gliricidia [Maize/Gliricidia (Dispersed shading spacing; 10m x 5m)/pigeonpea – Groundnuts/Gliricidia/Pigeonpea]")[d$treatment]
  
  d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")
  # https://www.findlatitudeandlongitude.com/l/Msekera+Chipata+Zambia/5548305/
  d$latitude <- -13.64451
  d$longitude <- 32.6447
  d$geo_from_source <- FALSE
  
	d$trial_id <- "1"
	d$yield_isfresh <- NA

  carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}



