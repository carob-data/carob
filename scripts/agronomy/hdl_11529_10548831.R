# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Weeds are responsible for major crop losses worldwide but can provide beneficial agroecosystem services. This study aimed to elucidate how arbuscular mycorrhizal fungi (AMF) in weeds respond to host identity and conservation agricultural practices. The study was carried out at two locations in Southern Africa during off-season and in-season maize cultivation. Off-season AMF root colonisation, diversity indices and community composition significantly differed among weed species at both locations. Glomus sp. VTX00280 explains most of the AMF community differences. In-season, implementation of conventional tillage with mulching alone (CT + M) or together with crop rotation (CT + M + R) resulted in a 20% increase in AMF colonisation of the constantly occurring weed species, Bidens pilosa (BIDPI) and Richardia scabra (RCHSC), compared with conventional tillage plus rotations (CT + R). The diversity of AMF was highest under no-tillage plus mulching (NT + M). Off-season and in-season AMF structures of both BIDPI and RCHSC were not related, but 39% of the taxa were shared. Structural equation modelling showed a significant effect of the cropping system on weed AMF diversity parameters and weed and maize root colonisation, but no significant influence of weed root AMF traits and maize colonisation was detected on maize yield. This may be explained by the improvement in weed competitive ability, which may have offset the AMF-mediated benefits on yield. Our findings highlight that implementing M and CR to CT and NT positively affected weed AMF colonisation and diversity. The similarity between the off-season and in-season AMF composition of weeds supports the fact that weeds functionally host AMF during the non-crop period.
"

issues <- "
	Off-season AMF values (IntrHyphae, Arbuscules, Vesicles) appear sqrt(x + 1)-transformed; kept as reported pending paper check.
	Verify whether in-season maize management constants from the paper apply to all UZ plots; off-season rows lack cropping system.
"

notes <- "
	Period mapped to season: In-season -> wet, Off-season -> dry.
	root_AMF mapped to IntrHyphae (%); Arbuscules and Vesicles kept as root_AMF_arbuscules and root_AMF_vesicles.
	Cropping-system treatments (land_prep_method, crop_rotation, OM_used) apply to in-season rows only (NA in off-season).
	Coordinates assigned for University of Zimbabwe and Domboshawa Training Centre (geo_from_source = FALSE).
	Missing: yield, yield_part, planting_date, harvest_date (not reported in dataset).
"

	uri <- "hdl:11529/10548831"
	group <- "agronomy"

	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIMMYT;SSSA",
		publication = "doi:10.1007/s00374-022-01678-1",
		project = NA,
		data_type = "experiment",
		response_vars = "root_AMF;root_AMF_arbuscules;root_AMF_vesicles",
		treatment_vars = "season;weed_species;land_prep_method;crop_rotation;OM_used",
		carob_contributor = "Mitchelle Njukuya",
		carob_effort = NA,
		carob_date = "2024-06-24"
	)

	f <- ff[basename(ff) == "DTC UZ - IN-SEASON - OFF-SEASON.xlsx"]
	r <- carobiner::read.excel(f, sheet = "RawData")

	d <- data.frame(
		season = ifelse(r$Period == "In-season", "wet", "dry"),
		location = r$Location,
		weed_species = r$Species,
		treatment = r$System,
		trial_id = paste(r$Location, r$Period, sep = "_"),
		plot_id = as.character(r$Plot),
		rep = as.integer(r$Replicates),
		root_AMF = as.numeric(r$IntrHyphae),
		root_AMF_arbuscules = as.numeric(r$Arbuscules),
		root_AMF_vesicles = as.numeric(r$Vesicles)
	)

	# expand weed species confirmed in abstract and clean spacing
	d$weed_species <- carobiner::replace_values(
		d$weed_species,
		c("B. pilosa", "R.scabra", "C.nlemfuensis", "M. repens"),
		c("Bidens pilosa", "Richardia scabra", "Cynodon nlemfuensis", "Melinis repens")
	)

	# treatment variables derived from System (in-season only; NA in off-season)
	in_s <- r$Period == "In-season"
	d$land_prep_method <- NA_character_
	d$land_prep_method[r$System %in% c("CT", "CT+R", "CT+M", "CT+M+R")] <- "conventional"
	d$land_prep_method[r$System %in% c("NT", "NT+R", "NT+M", "NT+M+R")] <- "none"
	d$land_prep_implement <- NA_character_
	d$land_prep_implement[r$System %in% c("CT", "CT+R", "CT+M", "CT+M+R")] <- "hoe"
	d$land_prep_implement[r$System %in% c("NT", "NT+R", "NT+M", "NT+M+R")] <- "none"
	d$crop_rotation <- NA_character_
	d$crop_rotation[r$System %in% c("CT+R", "CT+M+R", "NT+R", "NT+M+R")] <- "maize;cowpea"
	d$crop_rotation[r$System %in% c("NT", "CT", "NT+M", "CT+M")] <- "maize"
	d$OM_used <- ifelse(in_s, r$System %in% c("CT+M", "NT+M", "CT+M+R", "NT+M+R"), NA)
	d$OM_amount <- ifelse(in_s, ifelse(d$OM_used, 2500, 0), NA_real_)

	# additional in-season maize trial management extracted from publication
	d$plot_length <- ifelse(in_s, 12, NA_real_)
	d$plot_width <- ifelse(in_s, 6, NA_real_)
	d$plot_area <- ifelse(in_s, 72, NA_real_)
	d$plant_spacing <- ifelse(in_s, 25, NA_real_)
	d$row_spacing <- ifelse(in_s, 90, NA_real_)
	d$plant_density <- ifelse(in_s, 44444, NA_real_)

	# fertilizer and herbicide management from publication (in-season)
	d$P_fertilizer <- ifelse(in_s, 10.1, NA_real_)
	d$K_fertilizer <- ifelse(in_s, 9.6, NA_real_)
	d$N_fertilizer <- ifelse(in_s, 57.6, NA_real_)
	d$N_splits <- ifelse(in_s, 2L, NA_integer_)
	d$fertilizer_type <- ifelse(in_s, "D-compound;AN", NA_character_)
	d$herbicide_used <- ifelse(in_s, TRUE, NA)
	d$herbicide_product <- ifelse(in_s, "glyphosate", NA_character_)

	# geography
	d$country <- "Zimbabwe"
	d$adm1 <- ifelse(d$location == "UZ", "Harare", "Mashonaland East")
	d$longitude <- ifelse(d$location == "UZ", 31.0528, 31.140)
	d$latitude <- ifelse(d$location == "UZ", -17.7839, -17.605)
	d$location <- ifelse(d$location == "UZ", "University of Zimbabwe", "Domboshawa Training Centre")
	d$geo_from_source <- FALSE

	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$crop <- "maize"

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


