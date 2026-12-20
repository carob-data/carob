# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# (none)

carob_script <- function(path) {

"
Replication data for: Characterizing the diversity of sweetpotato through growth parameters and leaf traits: Precocity and light use efficiency as important ordination factors

The objective of this study was to assess the main factors that explain the functional diversity of eight representative sweetpotato genotypes through a multivariate ordination based on growth parameters and physiological leaf traits. Growth parameters were determined from the biomass (leaves, stems, and storage roots), dry matter fraction and canopy cover assessed in a field experiment at the Kiboko Crop Research Station (Kenya, during 2010). Physiological leaf traits were determined by leaf mass per area (LMA), N and P content in leaves, light response curve parameters and carbon discrimination assessed in potted plants at the CIP-La Molina Experimental Station (Peru, during 2016)
"

	issues <- "
	No planting day, fertilizer, or irrigation in the biomass sheet; planting_date set to year 2010 from the abstract.
	Root biomass missing on early harvests (kept as NA).
	Kiboko coordinates are approximate station location (geo_from_source = FALSE).
	"

	notes <- "
	Field growth analysis of 8 sweetpotato genotypes at Kiboko Crop Research Station, Kenya, 2010; biomass and canopy cover by DAP.
	Dictionary: FML/FMS/FMR/DML/DMS/DMR in t/ha; CC in percent; multiplied by 1000 for kg/ha.
	Jewel pedigree from Material_list.xls (CENTENNIAL x NUGGET); other accessions lack parents.
	Meteorology sheet stored as companion weather (wth). Leaf-trait and light-curve sheets are potted plants at La Molina (Peru), not the Kiboko field trial.
	Missing: yield, yield_moisture, yield_part, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date.
	Not processed: Leaf Traits Data - La Molina and Light Curves Data - La Molina: potted plants in Peru (LMA, leaf N/P, light-response curves), not Kiboko field plots.
	Not processed: Data_dictionary.xls: codebook only.
	"

	uri <- "doi:10.21223/P3/CP42SK"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; USDA-ARS; CATIE",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "fwy_leaves;fwy_stems;fwy_storage;dmy_leaves;dmy_stems;dmy_storage;ground_cover",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 60,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data.xls"]
	f1 <- ff[basename(ff) == "Material_list.xls"]

	r <- carobiner::read.excel(f, sheet="Biomass & Coverage - Kiboko", na="NA")
	r1 <- carobiner::read.excel(f1)
	rw <- carobiner::read.excel(f, sheet="Meteorology Data - Kiboko")

	variety <- trimws(as.character(r$Accession_Name))
	# plot identity: accession x rep (repeated DAP measures go in long)
	plot_key <- paste(variety, as.integer(r$REP), sep="_")
	uid <- !duplicated(plot_key)

	ped <- trimws(paste(r1$Female_AcceNumb, r1$Male_AcceNumb, sep=" x "))
	ped[is.na(r1$Female_AcceNumb) & is.na(r1$Male_AcceNumb)] <- NA_character_
	ped[grepl("^NA x NA$|^ x $", ped)] <- NA_character_
	names(ped) <- trimws(as.character(r1$Accession_Name))

	d <- data.frame(
		record_id = seq_len(sum(uid)),
		trial_id = "Kiboko_2010",
		plot_id = plot_key[uid],
		rep = as.integer(r$REP[uid]),
		crop = "sweetpotato",
		variety = variety[uid],
		variety_code = trimws(as.character(r$INSTN[uid])),
		variety_pedigree = unname(ped[variety[uid]]),
		treatment = variety[uid],
		country = "Kenya",
		adm1 = "Makueni",
		location = "Kiboko",
		# Geonames / station approximate (do not use Dataverse bounding box)
		latitude = -2.21,
		longitude = 37.72,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "approximate; Kiboko Crop Research Station",
		planting_date = "2010",
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		stringsAsFactors = FALSE
	)

	# map each biomass row to record_id
	rid <- match(plot_key, d$plot_id)
	dlong <- data.frame(
		record_id = rid,
		DAP = as.integer(r$DAP),
		fwy_leaves = as.numeric(r$FML) * 1000,
		fwy_stems = as.numeric(r$FMS) * 1000,
		fwy_storage = as.numeric(r$FMR) * 1000,
		dmy_leaves = as.numeric(r$DML) * 1000,
		dmy_stems = as.numeric(r$DMS) * 1000,
		dmy_storage = as.numeric(r$DMR) * 1000,
		ground_cover = as.numeric(r$CC),
		stringsAsFactors = FALSE
	)
	# drop rows with all measured values missing
	meas <- c("fwy_leaves", "fwy_stems", "fwy_storage", "dmy_leaves", "dmy_stems", "dmy_storage", "ground_cover")
	dlong <- dlong[rowSums(!is.na(dlong[meas])) > 0, ]

	wth <- data.frame(
		country = "Kenya",
		adm1 = "Makueni",
		location = "Kiboko",
		latitude = -2.21,
		longitude = 37.72,
		geo_from_source = FALSE,
		date = sprintf("%04d-%02d-%02d", as.integer(rw$YYYY), as.integer(rw$MM), as.integer(rw$DD)),
		tmax = as.numeric(rw$TMAX),
		tmin = as.numeric(rw$TMIN),
		# SR from POWER; dictionary does not state unit (likely MJ/m2/day)
		srad = as.numeric(rw$SR),
		stringsAsFactors = FALSE
	)

	carobiner::write_files(path, meta, d, long=dlong, wth=wth, issues = issues, notes = notes)
}
