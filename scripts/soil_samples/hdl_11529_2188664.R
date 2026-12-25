# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# The same 280 samples are in hdl:11529/10548219. That dataset has one more sample, but no farm codes
# hdl:11529/10548307 (TAMASA Tanzania compilation) also has the same soil data

carob_script <- function(path) {

"
TAMASA Tanzania. Soil data from farmers' maize fields in 2014/15 season

Soil analysis from 0-20 cm and 20-50 cm depths in 140 farmer fields from the in Southern Highlands, Eastern and Northern Zones of  Tanzania in 2014/2015.
"

issues <- "
	One sample has 29959 mg/kg Ca; the next highest is 4248. Kept.
	The abstract mentions the Northern Zone, but there are no samples from there.
"

notes <- "
	hhid (FarmID in the raw data) is the key to merge with the maize crop cuts of 2015 (hdl:11529/10548143).
	115 of the 137 farms with crop cuts have soil data, all within 150 m.
	EC is in uS/cm and not in dS/m as reported (values up to 241); converted to mS/cm.
	C and N are total C and total N. N was in %, but it was used as mg/kg.
	Many sampling dates (June to August 2015) had day and month switched, and were from January to October.
	Two samples have a date in 2016; assumed to be 2015.
	sample_id is missing for most samples.
	4 samples without results were removed.
"

	uri <- "hdl:11529/2188664"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIMMYT; IARI; SARI",
		publication = NA,
		project = "TAMASA",
		design = NA,
		data_type = "survey",
		response_vars = "none",
		treatment_vars = "none",
		related_to = "survey:hdl_11529_10548143;overlaps:hdl_11529_10548219",
		carob_contributor = "Blessing Dzuda",
		carob_effort = 3,
		carob_date = "2026-06-28",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "TAMASA_TZ_CC_Soil_2015.xlsx"]
	r <- carobiner::read.excel(f, sheet="Data")
	# remove the summary rows at the bottom and samples without results
	r <- r[(r$Country %in% "Tanzania") & !is.na(r$C), ]

	# numbers are Excel dates with day and month switched, except for 3 and 27 July. The others are dd/mm/yyyy
	i <- grepl("^4", r$Date)
	when <- as.Date(gsub("//", "/", r$Date), format="%d/%m/%Y")
	when[i] <- as.Date(as.numeric(r$Date[i]), origin="1899-12-30")
	i <- i & !(r$Date %in% c("42188", "42212"))
	when[i] <- as.Date(format(when[i], "%Y-%d-%m"))
	when[r$Date %in% "42620"] <- as.Date("2015-07-09")

	d <- data.frame(
		country = r$Country,
		region = r$Zone,
		adm1 = r$Region,
		adm2 = gsub("_", " ", r$District),
		adm3 = r$Ward,
		location = r$Village,
		longitude = r$Longitude,
		latitude = r$Latitude,
		elevation = r$Altitude,
		geo_uncertainty = r$GPS_Precision,
		geo_from_source = TRUE,
		on_farm = TRUE,
		is_survey = TRUE,
		date = as.character(when),
		hhid = r$FarmID,
		sample_id = r$SSID,
		depth_top = as.numeric(gsub("[^0-9].*", "", r$Depth)),
		depth_bottom = as.numeric(gsub(".*[^0-9]", "", r$Depth)),
		# total C is in %, total N from % to mg/kg
		soil_C_total = r$C,
		soil_N_total = r$N * 10000,
		soil_pH = r$pH,
		# reported as dS/m, but the values (median 70) are uS/cm
		soil_EC = r$EC.S / 1000,
		soil_P = r$P,
		soil_K = r$K,
		soil_Ca = r$Ca,
		soil_Mg = r$Mg,
		soil_Na = r$Na,
		soil_S = r$S,
		soil_Al = r$Al,
		soil_B = r$B,
		soil_Fe = r$Fe,
		soil_Mn = r$Mn,
		soil_Zn = r$Zn
	)

	# the codebook has "wet method" for Mg
	soilmeta <- data.frame(
		variable = c("soil_P", "soil_K", "soil_Ca", "soil_Na", "soil_S", "soil_Al", "soil_B", "soil_Fe", "soil_Mn", "soil_Zn"),
		method = "Mehlich3"
	)

	carobiner::write_files(path, meta, d, var_meta=soilmeta, issues=issues, notes=notes)
}
