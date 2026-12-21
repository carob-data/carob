# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# root_angle         root opening angle (degrees)
# root_shoot_ratio   root:shoot ratio (dimensionless)

carob_script <- function(path) {

"
Data for: Effect of biochar and basanite on maize yield,
fertilizer efficiency and phosphorus sorption in a tropical Oxisol (PyMiCCS Kenya field trial)

# Field trial and in-vitro batch experiment data; Effect of biochar and 
basanite on maize yield, fertilizer efficiency and phosphorus sorption in a tropical Oxisol &nbsp; 
This dataset contains the raw experimental data underlying the manuscript 'Effect of biochar and basanite on maize yield,
fertilizer efficiency and phosphorus sorption in a tropical Oxisol' by Meyer zu Drewer, Roobroeck, Maritim, Lotz, Kammann, 
Hartmann, Broszat, Schmidt, and Hagemann.; 
The data were collected during a three-season maize field trial on an Oxisol in Siaya, western Kenya (2023 - 2025), 
and during a complementary six-week in-vitro phosphorus sorption batch experiment.
"

issues <- "
	Root:shoot ratio denominator (total vs stover biomass) is unstated; kept as reported.
	Associated manuscript (Meyer zu Drewer et al.) is unpublished; dates, on_farm, irrigated, and yield moisture could not be verified.
"

notes <- "
	Three-season maize trial (2023-2025) in Siaya, Kenya (PyMiCCS): 9 treatments x 3 reps with biochar, basanite, and NPK.
	Fertilizer and amendment rates come from the readme; amended plots switched P/K from 0/0 (season 1) to 10/20 kg/ha (seasons 2-3).
	Soil bulk density and root angle/ratio were measured once and merged onto all three season rows.
	Soil pH ex-situ season 1 had two copy-paste mislabels in the CSV (second PK-half block -> PK-full; row 30 RE-BC_10 -> RE-BC_5); fixed from the 9-treatment block order.
	Weekly Striga counts per plot (plot area unknown) were converted to weekly striga_infected presence/absence in long; striga_trial = FALSE.
	Siaya county centroid assigned via GADM 4.1 adm1 (geo_from_source = FALSE).
	Missing: planting_date, harvest_date, on_farm, irrigated, yield_moisture.
	NOT PROCESSED
	Data_Meyer_zu_Drewer_Kenya.csv: Striga counts per plot (plot area unknown) and per-plant root biomass, length, and surface area (plant density unknown).
	Data_Meyer_zu_Drewer_Kenya.csv: Soil pH in-situ season 1 (replicates 1-9 cannot be linked to the 3 field plots).
	Data_Meyer_zu_Drewer_Kenya.csv: TFP Grain/Stover and TPP Grain (derived yield/fertilizer ratios, redundant).
	Data_Meyer_zu_Drewer_P-sorption.csv: in-vitro lab batch P-sorption experiment, out of scope for carob.
	readme_Meyer-zu-Drewer_fin.rtf: codebook only, no data.
"

	uri <- "doi:10.5281/zenodo.19929127"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=6, minor=NA,
		data_organization = "ITIN; HGU; HSO",   # Ithaka Institute
		publication = NA,
		project = "PyMiCCS",
		design = NA,
		data_type = "experiment",
		treatment_vars = "soil_amendment;soil_amendment_type;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield;y_residue",
		carob_contributor = "Stella Muthoni",
		carob_LLM = "Claude Fable 5",
		carob_date = "2026-08-30",
		carob_completion = 95,
		carob_effort = 3
	)

	f1 <- ff[basename(ff) == "Data_Meyer_zu_Drewer_Kenya.csv"]
	r1 <- read.csv(f1, sep=";", skip=1)

	## treatment table from the readme: N:P:K rates (kg/ha) and amendment rates (t/ha).
	## Season 1 rates; for seasons 2-3 the amended treatments got P/K 10/20 instead of 0/0
	trt <- data.frame(
		treatment = c("Zero Control", "Control", "PK-half", "PK-full", "RE-BC_5", "RE-BC_10", "Co-Ap_10", "BC_5", "RP_5"),
		N_fertilizer = c(0, 90, 90, 90, 90, 90, 90, 90, 90),
		P_fertilizer = c(0, 0, 10, 20, 0, 0, 0, 0, 0),
		K_fertilizer = c(0, 0, 20, 40, 0, 0, 0, 0, 0),
		soil_amendment_type = c("none", "none", "none", "none", "rock-enhanced biochar",
			"rock-enhanced biochar", "biochar; basanite", "biochar", "basanite"),
		# t/ha -> kg/ha ("Co-Ap_10" is a 1:1 biochar:basanite mix at 10 t/ha in total)
		soil_amendment = c(0, 0, 0, 0, 5, 10, 10, 5, 5) * 1000,
		# biochar and basanite are soil amendments, not organic fertilizer
		OM_used = FALSE
	)

	trt2 <- trt
	trt2$P_fertilizer[5:9] <- 10
	trt2$K_fertilizer[5:9] <- 20
	trt <- rbind(data.frame(season="1", trt), data.frame(season="2", trt2), data.frame(season="3", trt2))

	## grain and stover yield, wide
	s <- r1[grepl("season", r1$parameter) & !grepl("Soil pH|Striga|TFP|TPP", r1$parameter), ]
	s$season <- gsub("\\D", "", s$parameter)
	s$parameter <- gsub(" 1st season| 2nd season| 3rd season", "", s$parameter)
	s <- reshape(s, timevar="parameter", idvar=c("season", "treatment", "subgroup", "replicate"), direction="wide")

	d <- data.frame(
		treatment = s$treatment,
		rep = as.integer(s$replicate),
		trial_id = s$season,
		yield = s$`value.Grain Yield t ha` * 1000,     # t/ha -> kg/ha
		# moisture basis is unstated for stover yield, so store in y_residue
		y_residue = s$`value.Stover Yield t ha` * 1000
	)
	d <- merge(d, trt, by.x=c("treatment", "trial_id"), by.y=c("treatment", "season"), all.x=TRUE)

	## soil bulk density and dimensionless/angular root traits - measured once for the whole trial;
	## repeated on each season row
	bd <- r1[r1$parameter == "Soil Bulk Density g cm3", c("treatment", "replicate", "value")]
	names(bd) <- c("treatment", "rep", "soil_bd")
	d <- merge(d, bd, by=c("treatment", "rep"), all.x=TRUE)

	roots <- reshape(r1[r1$parameter %in% c("Root opening angle", "Root Shoot factor"), c("parameter", "treatment", "replicate", "value")],
		timevar="parameter", idvar=c("treatment", "replicate"), direction="wide")
	roots <- data.frame(
		treatment = roots$treatment,
		rep = as.integer(roots$replicate),
		root_angle = roots$`value.Root opening angle`,
		root_shoot_ratio = roots$`value.Root Shoot factor`
	)
	d <- merge(d, roots, by=c("treatment", "rep"), all.x=TRUE)

	d$plot_id <- paste(d$trial_id, d$treatment, d$rep, sep="_")

	d$crop <- "maize"
	d$country <- "Kenya"
	d$adm1 <- "Siaya"
	## Georeference Siaya county (adm1) per https://carob-data.org/contribute/georeference.html
	d$longitude <- 34.2488
	d$latitude <- -0.0546
	d$geo_uncertainty <- 44931
	d$geo_source <- "GADM 4.1, adm1"
	d$geo_from_source <- FALSE

	d$is_survey <- FALSE
	# not stated whether the trial was on a farm or a research site, nor whether irrigated
	d$on_farm <- NA
	d$irrigated <- NA
	d$striga_trial <- FALSE
	d$yield_part <- "grain"
	d$yield_isfresh <- NA

	############################################################
	# long records: weekly Striga presence and ex-situ soil pH by depth
	############################################################

	## weekly Striga presence/absence in seasons 2 and 3 (counts per plot cannot be normalized to plants/ha without plot area)
	striga <- r1[grepl("^Striga count", r1$parameter), c("parameter", "treatment", "replicate", "subgroup", "value")]
	d_striga <- data.frame(
		trial_id = gsub("\\D", "", striga$parameter),
		plot_id = paste(gsub("\\D", "", striga$parameter), striga$treatment, striga$replicate, sep="_"),
		# DAP assumed as week number x 7 (counting weeks are given, not dates)
		DAP = as.integer(gsub("\\D", "", striga$subgroup)) * 7L,
		striga_infected = striga$value > 0
	)

	## ex-situ soil pH at two depths (seasons 1-2), per plot and depth (not averaged).
	## In season 1, treatments follow the fixed 9-treatment order (6 rows each), but block 4 (PK-full)
	## was mislabelled "PK-half" and row 30 (RE-BC_5 15-30 cm rep 3) was mislabelled "RE-BC_10".
	ph <- r1[grepl("^Soil pH ex-situ", r1$parameter), c("parameter", "treatment", "replicate", "subgroup", "value")]
	i_s1 <- ph$parameter == "Soil pH ex-situ season 1"
	ph_s1_idx <- which(i_s1)
	ph$treatment[ph_s1_idx[19:24]] <- "PK-full"
	ph$treatment[ph_s1_idx[30]] <- "RE-BC_5"
	d_ph <- data.frame(
		trial_id = gsub("\\D", "", ph$parameter),
		plot_id = paste(gsub("\\D", "", ph$parameter), ph$treatment, ph$replicate, sep="_"),
		depth_top = ifelse(grepl("15-30", ph$subgroup), 15, 0),
		depth_bottom = ifelse(grepl("15-30", ph$subgroup), 30, 15),
		soil_pH = ph$value
	)

	d_long <- carobiner::bindr(d_striga, d_ph)

	carobiner::write_files(path, meta, wide=d, long=d_long, issues=issues, notes=notes)
}
