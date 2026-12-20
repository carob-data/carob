# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Data for soil samples collected from WKIEMP project and analyzed at ICRAF using infrared spectroscopy methods and wet chemistry at Crop Nutrition labs
"

	issues <- "
	Site table has no shared SSN and mixes coordinate scales without CRS, so samples cannot be joined to plot GPS.
	Two MIR spectra (2248_545, 2248_546) lack wet chemistry and two wet-chemistry samples (2248_563, 2248_564) lack MIR spectra.
	Mehlich-3 soil_P reaches 467 mg/kg (above terminag valid_max 200 mg/kg); kept as reported.
	"

	notes <- "
	Wet chemistry (160 samples) and MIR spectra (160 samples, 158 overlapping SSNs) from the Western Kenya Integrated Ecosystem Management Project (Sila et al., 2017, doi:10.1016/j.geodrs.2017.04.003).
	Total C and acidified C (soil_SOC) are %; Total N (%) -> soil_N_total (mg/kg, * 10000); pH is 1:1 water; EC is dS/m (= mS/cm).
	Al, B, Cu, Fe, Mn, P, S, Zn are Mehlich-3 (mg/kg); exchangeable Ca, Mg, K, Na, and acidity are cmolc/kg (units confirmed against Sila 2016 Table 1).
	Infrared MIR.csv absorbance spectra (~600-7500 cm-1) are stored in long format (record_id, wavenumber, absorbance).
	Approximate Western Kenya study-area centroid (Nyando, Yala, Nzoia basins; geo_from_source = FALSE, geo_uncertainty = 60000 m) is used.
	Missing: on_farm: land-use/cultivation flag is in the unjoinable site table.
	Missing: depth_top, depth_bottom: samples are 0-20 cm and 20-50 cm SSN pairs (Sila et al., 2017), but the file does not label which SSN is topsoil.
	Not processed: Wkiemp site chracteristics.csv: LDSF plot metadata with no SSN key to link to Wet Chemistry.csv or Infrared MIR.csv.
	Not processed: Acidified nitrogen, sum of exchangeable bases, exchangeable sodium ratio/percentage, and Ca:Mg ratio (derived indices).
	"

	uri <- "doi:10.7910/DVN/FPPDCG"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRAF; UONBI",
		publication = "doi:10.1016/j.geodrs.2017.04.003",
		project = "WKIEMP",
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Wet Chemistry.csv"]
	f2 <- ff[basename(ff) == "Infrared MIR.csv"]

	r1 <- read.csv(f1, na.strings=c("", "NA"))
	r2 <- read.csv(f2, check.names=FALSE, na.strings=c("", "NA"))

	# Approximate Western Kenya study-area centroid (lower/middle Nyando, Yala, and lower Nzoia basins; Sila et al. 2017)
	d1 <- data.frame(
		sample_id = as.character(r1$SSN),
		country = "Kenya",
		location = "Western Kenya",
		latitude = -0.09,
		longitude = 34.76,
		geo_uncertainty = 60000,
		geo_from_source = FALSE,
		# % -> mg/kg
		soil_N_total = r1$Total_Nitrogen * 10000,
		soil_C_total = r1$Total_Carbon,
		soil_SOC = r1$Carbon.acid,
		soil_pH = r1$pH,
		soil_Al = r1$Al,
		soil_B = r1$B,
		soil_Cu = r1$Cu,
		soil_Fe = r1$Fe,
		soil_Mn = r1$Mn,
		soil_P = r1$P,
		soil_P_method = ifelse(is.na(r1$P), NA_character_, "Mehlich 3"),
		soil_S = r1$S,
		soil_Zn = r1$Zn,
		soil_Na_exch = r1$ExNa,
		soil_Ca_exch = r1$ExCa,
		soil_Mg_exch = r1$ExMg,
		soil_K_exch = r1$ExK,
		soil_EC = r1$Ecd,
		soil_ex_acidity = r1$ExAc,
		is_survey = TRUE
	)

	ssn2 <- as.character(r2$SSN)
	miss <- ssn2[!ssn2 %in% d1$sample_id]
	d2 <- data.frame(
		sample_id = miss,
		country = "Kenya",
		location = "Western Kenya",
		latitude = -0.09,
		longitude = 34.76,
		geo_uncertainty = 60000,
		geo_from_source = FALSE,
		is_survey = TRUE
	)

	d <- carobiner::bindr(d1, d2)
	d$record_id <- seq_len(nrow(d))

	wave <- as.numeric(sub("^w", "", names(r2)[-1]))
	dlong <- data.frame(
		record_id = d$record_id[match(rep(ssn2, times=length(wave)), d$sample_id)],
		wavenumber = rep(wave, each=nrow(r2)),
		absorbance = as.vector(as.matrix(r2[, -1]))
	)

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
