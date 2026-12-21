# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"ACAI fraction of photosynthetically rational for cassava.The African Cassava Agronomy Initiative (ACAI) aims at improving cassava root yield and quality, and cassava supply to the processing sector. The project has 6 use cases of which best planting practices (BPP) is one. BPP is focusing on guiding farmers in choosing best-suited planting practices for cassava, with a focus on tillage operations and in close relation with improved weed control recommendations."

notes <- "
	fPAR (fraction of intercepted PAR) is mapped to frac_int_radiation; yield is not in this dataset (published in sibling DOIs: qm2j-4q10, 88g2-xc50, zbqv-k659, vgf3-aj58).
	Site locations, coordinates, elevations, and planting dates are from Table 1 of Adiele et al. 2020/2021 (matching sibling doi:10.25502/qm2j-4q10/d).
	Secondary and micronutrient rates (S, Ca, Mg, Zn, B) were applied only to NfPfKfMn and set to 0 for NfPfK1 and NfPfKf.
	NOT PROCESSED: fPAR_sd (standard deviation of treatment-mean fPAR).
"

	uri <- "doi:10.25502/s67m-gx20/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1016/j.eja.2021.126242",
		project = "ACAI",
		carob_date = "2026-06-17",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "K_fertilizer;S_fertilizer;Ca_fertilizer;Mg_fertilizer;Zn_fertilizer;B_fertilizer",
		response_vars = "frac_int_radiation",
		carob_contributor = "Mitchelle Njukuya",
		carob_completion = 100,
		carob_effort = NA
	)

	f1 <- ff[basename(ff) == "fpar-selected-treatments-benue-edo-2016-and-2017.csv"]
	f2 <- ff[basename(ff) == "treatment.csv"]

	r1 <- read.csv(f1)
	r2 <- read.csv(f2)

	d1 <- data.frame(
		trial_id = paste(r1$Loc, r1$Year, sep = "_"),
		country = r1$Country,
		adm1 = r1$Loc,
		treatment = r1$Treatment,
		frac_int_radiation = as.numeric(r1$fPAR),
		DAP = as.integer(r1$DAP),
		crop = "cassava", # from publication
		plant_density = 12500,
		variety = "TME 419"
	)

	d2 <- data.frame(
		treatment = r2[["treatment_code"]],
		N_fertilizer = as.numeric(r2[["N_kg_ha"]]),
		P_fertilizer = as.numeric(r2[["P_kg_ha"]]),
		K_fertilizer = as.numeric(r2[["K_kg_ha"]]),
		S_fertilizer = ifelse(is.na(r2[["S_kg_ha"]]), 0, as.numeric(r2[["S_kg_ha"]])),
		Ca_fertilizer = ifelse(is.na(r2[["Ca_kg_ha"]]), 0, as.numeric(r2[["Ca_kg_ha"]])),
		Mg_fertilizer = ifelse(is.na(r2[["Mg_kg_ha"]]), 0, as.numeric(r2[["Mg_kg_ha"]])),
		Zn_fertilizer = ifelse(is.na(r2[["Zn_kg_ha"]]), 0, as.numeric(r2[["Zn_kg_ha"]])),
		B_fertilizer = ifelse(is.na(r2[["B_kg_ha"]]), 0, as.numeric(r2[["B_kg_ha"]]))
	)

	d <- merge(d1, d2, by = "treatment", all.x = TRUE)

	d$N_splits <- ifelse(!is.na(d$N_fertilizer) & d$N_fertilizer > 0, 3L, NA_integer_)
	d$fertilizer_type <- "urea;TSP;KCl"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	# Plot dimensions from publication
	d$plot_length <- 10
	d$plot_width <- 8
	d$plot_area <- 80

	# Site coordinates, elevations, and planting dates from publication Table 1
	geo <- data.frame(
		trial_id = c("Edo_2016", "Benue_2016", "Edo_2017", "Benue_2017"),
		location = c("Ekpoma", "Otukpo", "Ekpoma", "Otukpo"),
		latitude = c(7.05, 7.27, 6.80, 7.27),
		longitude = c(6.13, 8.18, 6.23, 8.19),
		elevation = c(214, 135, 215, 139),
		planting_date = c("2016-05-24", "2016-08-16", "2017-05-12", "2017-06-15"),
		geo_from_source = TRUE
	)
	d <- merge(d, geo, by = "trial_id", all.x = TRUE)

	carobiner::write_files(path, meta, d, notes=notes)
}


