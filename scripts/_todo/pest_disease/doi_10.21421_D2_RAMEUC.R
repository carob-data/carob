# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# entry_number: trial entry number (1-32; distinguishes duplicate recurrent-parent entries)
# glossiness_score: leaf surface glossiness (1 = glossy to 5 = non-glossy)
# seedling_vigor: seedling vigor visual score (1-5; see ISSUES on direction)
# leaf_sheath_pigmentation: leaf sheath pigmentation visual score (LSP; 1-3)
# shoot_fly_egg_density: shoot fly eggs per hectare (eggs/ha; SF Total eggs / 3 m2)
# shoot_fly_egg_incidence: percentage of plants with shoot fly eggs (%)

carob_script <- function(path) {

"
Phenotypic data of shoot fly introgression lines in sorghum for the year 2014 post-rainy season

Sorghum is a major cereal crop cultivated mainly for food, feed and fodder purpose. But the major constraint in its production is shoot fly, which effects the plant at very early stage resulting in lower yield. Hence, this study was focused to develop shoot fly resistant varieties using host plant resistance mechanism. In this study, three QTLs associated with shoot fly resistance were introgressed into elite cultivars Parbhani Moti (SPV1411) and ICSB29004 using marker assisted backcrossing (MABC) and IS 18551 and 296B are used as resistant and susceptible check respectively. This database includes the phenotypic data generated in the shoot fly screening field for the development of shoot fly resistance elite varieties using marker assisted back crossing at ICRISAT Center, Patancheru . The data on five component traits contributing to shoot fly resistance were recorded in shoot fly screening block using interlard fish meal techniquethe data was recorded for season viz., 2014 post- rainy, at ICRISAT-Patancheru, Hyderabad, India. The component traits recorded in the field trial were leaf surface glossiness (GS), trichome density on adaxial (upper; TDU) and abaxial (lower; TDL) leaf surfaces, seedling vigor (SV), oviposition at 28 DAE (EG28) and dead hearts percentage (DH%). Leaf glossiness was visually scored on a scale of 1–5 scores with 1 being glossy (light green, shiny, narrow, and erect leaves), and 5 -non-glossy (dark green, dull, broad, and drooping leaves). Seedling vigor was recorded on a 1–5 scale, where 1 stands for low vigor and 5 for high vigor. Oviposition non-preference is the number of eggs laid on each seedling from each plot at 14, 21, and 28 DAE. The overall shoot fly damage was calculated by taking the percentage of dead hearts (DH%) on 14, 21, and 28 DAE. To record the trichome density both trichomes on the adaxial leaf surface (TDU) and abaxial surface (TDL) were recorded at 14 DAE. Finally the few best progenies among them are being evaluated in on-farm trials (OFTs).        Experiment location on Google Map
"

	issues <- "
	planting_date from Dataverse timePeriodCoveredStart (2014-10-15); harvest_date omitted (end dates conflict).
	Seedling vigor: abstract 1=low–5=high, but checks match ICRISAT 1=high–5=low; LSP 1-3 scale undefined.
	Recurrent parents ICSB29004 and SPV 1411 each appear under two entry numbers; entry_number kept.
	Six rows (entries 27-28 × 3 reps) have NA for all observations; kept.
	"

	notes <- "
	Missing: yield, yield_part, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date
	Shoot-fly (Atherigona soccata) screening of sorghum MABC lines at ICRISAT Patancheru BP 12B, 2014 rabi.
	Publication: Gorthy et al. (2017), Front. Plant Sci. 8:1494 (doi:10.3389/fpls.2017.01494).
	Plot 2 rows × 2 m × 0.75 m = 3 m2 (docx). pest_severity = % deadhearts at 28 DAE (0-100).
	Coords: estimated ICRISAT Patancheru station (Dataverse field bbox not used in d).
	Not processed: SF eggs per plant; Pl.with SF eggs (recoverable from shoot_fly_egg_density, plant_density, plot_area).
	"

	uri <- "doi:10.21421/D2/RAMEUC"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 3, minor = 1,
		data_organization = "ICRISAT; JNTUH",
		publication = "doi:10.3389/fpls.2017.01494",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "pest_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Phenotypic data of shoot fly introgression lines in sorghum for the year 2014 post-rainy season .xlsx"]
	r <- carobiner::read.excel(f, na = "NA")

	variety <- trimws(r$Genotype)
	vtype <- rep(NA_character_, nrow(r))
	vtype[variety == "IS18551"] <- "resistant check"
	vtype[variety == "296B"] <- "susceptible check"
	vtype[variety %in% c("ICSB29004", "SPV 1411")] <- "recurrent parent"
	# Plot area: 2 rows x 2 m x 0.75 m = 3 m2 (from docx)
	plot_area <- 3
	deadheart <- as.numeric(r[["SFDH percent at 28DAE"]])

	d <- data.frame(
		country = "India",
		adm1 = "Telangana",
		location = "ICRISAT Patancheru",
		site = "BP 12B",
		crop = "sorghum",
		variety = variety,
		variety_type = vtype,
		treatment = variety,
		rep = as.integer(r[["Replication number"]]),
		entry_number = as.integer(r[["Entry no"]]),
		plant_density = as.numeric(r[["No. of plant per plot"]]) * 10000 / plot_area,
		glossiness_score = as.numeric(r[["Glossy score"]]),
		seedling_vigor = as.numeric(r[["Vigor  score"]]),
		leaf_sheath_pigmentation = as.numeric(r$LSP),
		shoot_fly_egg_density = as.numeric(r[["SF Total eggs"]]) * 10000 / plot_area,
		shoot_fly_egg_incidence = as.numeric(r[["Percent of plants with SF eggs"]]),
		# Percent shoot fly deadhearts at 28 DAE
		pest_severity = as.character(round(deadheart, 2)),
		severity_scale = "0-100",
		pest_species = "Atherigona soccata",
		stress = "pests",
		season = "rabi",
		planting_date = "2014-10-15",
		row_spacing = 75,
		plot_length = 2,
		plot_width = 1.5,
		plot_area = plot_area,
		trial_id = "1",
		on_farm = FALSE,
		is_survey = FALSE,
		# Estimated ICRISAT Patancheru station (Dataverse field bbox not used in d)
		longitude = 78.275,
		latitude = 17.511,
		geo_uncertainty = 2000,
		geo_source = "gazetteer",
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
