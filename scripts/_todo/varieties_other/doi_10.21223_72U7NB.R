# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# heat_stress: season treatment code (HS = heat stress, NHS = non-heat stress).
# origin_elevation: accession collecting-site elevation (m).

carob_script <- function(path) {

"
Dataset for: Mass screening of sweetpotato germplasm for heat tolerance

This dataset presents the results of a screening for heat stress tolerance of 1973 sweetpotato accessions under field conditions in the coastal desert of Northern Peru (Piura). The experiment was laid out as an alpha lattice design with two replications in two consecutive seasons (2013-2014) characterized by hot and moderate temperatures representing a heat stress and a non-heat stress treatment. Yield performance metrics such as storage root yield, vine yield, total biomass yield, number of marketable roots, harvest index, dry matter content and  normalized difference vegetation index (NDVI) were recorded at harvest at 120 days after planting. The dataset includes selected morhological descriptors and passportdata elements  (elevation of germplasm collecting site, country of origin) originating from the database of CIP genebank . The original datasets of the screened accessions can be found at http://genebank.cipotato.org/gringlobal/search.aspx or https://www.genesys-pgr.org/. Climatic data were recorded (air temperature, air humidity, precipitation, solar radiation, and wind speed) every hour with a HOBObase weather station U30 4.0 (Onset Computer Corporation, MA, USA).
"

	issues <- "
	Rows are means across replications, so plot/rep in the file are not plot ids.
	Exact planting dates for the two 2013-2014 seasons are not in the harvest file.
	Fresh storage-root yield reaches 134.6 t/ha (left as recorded).
	2 rows with blank CIP number dropped so variety is never blank.
	"

	notes <- "
	Field heat-tolerance screening of sweetpotato germplasm at Piura, Peru (coastal desert), alpha lattice, 2 reps, seasons 2013-2014.
	treat HS = heat-stress season, NHS = non-heat-stress season; harvest at 120 and 150 DAP (description emphasizes 120 DAP).
	Observation table is means across replications; CIP numbers used decimal commas in the CSV.
	RYTHA/FYTHA/DMRY/DMVY are t/ha; HI is percent; dm is storage-root dry matter percent.
	variety_type from morph_data_biostat2.csv; variety_origin and origin_elevation from passport files (collecting sites, not the trial).
	Missing: planting_date, harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.
	Not processed: harvest_canopy_traits_mean_across_rep.csv: subset (~1963 rows) with LAI and canopy temperature; harvest_traits has the full means table.
	Not processed: Meteorol_data Piura.xlsb.xlsx: hourly HOBO station series, not joined to accession means.
	Not processed: Per-plot biomass (biom kg) and per-plant yield (ypp); plot area not used for conversion.
	Not processed: Data dictionary_swp_heat stress screening.xlsx: codebook only.
	"

	uri <- "doi:10.21223/72U7NB"
	group <- "varieties_other"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "alpha lattice",
		data_type = "experiment",
		treatment_vars = "variety;heat_stress",
		response_vars = "yield;dmy_storage;fwy_residue;dmy_residue;harvest_index;NDVI",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 70,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "harvest_traits_mean_across_rep.csv"]
	f1 <- ff[basename(ff) == "morph_data_biostat2.csv"]
	f2 <- ff[basename(ff) == "geographic_origin_accessions.csv"]
	f3 <- ff[basename(ff) == "elevation.csv"]

	r <- utils::read.csv(f, sep=";", dec=",", check.names=FALSE, colClasses=c(CIPNumber="character"), stringsAsFactors=FALSE)
	r1 <- utils::read.csv(f1, sep=";", check.names=FALSE, stringsAsFactors=FALSE)
	r2 <- utils::read.csv(f2, sep=";", dec=",", check.names=FALSE, stringsAsFactors=FALSE)
	r3 <- utils::read.csv(f3, sep=";", dec=",", check.names=FALSE, stringsAsFactors=FALSE)

	variety <- gsub(",", ".", trimws(r$CIPNumber), fixed=TRUE)
	heat <- trimws(r$treat)

	# morph biostat → variety_type
	vtype_map <- c(
		ImpVariety = "improved",
		Landrace = "landrace",
		LandRace = "landrace",
		Bredline = "breeding line",
		BredLine = "breeding line",
		AdvBred = "advanced breeding line",
		Wild = "wild"
	)
	morph <- data.frame(
		variety = gsub(",", ".", trimws(r1$CIPNumber), fixed=TRUE),
		variety_type = unname(vtype_map[trimws(r1$biostat)]),
		stringsAsFactors = FALSE
	)
	morph <- morph[!duplicated(morph$variety), ]

	# passport country of origin
	origin <- data.frame(
		variety = trimws(as.character(r2$CIP_number)),
		variety_origin = trimws(as.character(r2$Country_Na)),
		stringsAsFactors = FALSE
	)
	origin$variety_origin[!nzchar(origin$variety_origin) | origin$variety_origin == "NA"] <- NA_character_
	origin <- origin[!duplicated(origin$variety), ]

	elev <- data.frame(
		variety = trimws(as.character(r3$CIP_number)),
		origin_elevation = as.numeric(r3$Elevation),
		stringsAsFactors = FALSE
	)
	elev <- elev[!duplicated(elev$variety), ]

	d <- data.frame(
		country = "Peru",
		adm1 = "Piura",
		location = "Piura",
		# approximate coastal Piura trial area (description: northern Peru coastal desert)
		latitude = -5.1945,
		longitude = -80.6328,
		geo_from_source = FALSE,
		geo_uncertainty = 20000,
		geo_source = "approximate; Piura coastal desert trial site from dataset description",
		variety = variety,
		treatment = variety,
		heat_stress = heat,
		stress = ifelse(heat == "HS", "heat", "none"),
		DAP = as.integer(r$dap),
		crop = "sweetpotato",
		yield = as.numeric(r$rytha) * 1000,
		yield_part = "roots",
		yield_isfresh = TRUE,
		# dm is storage-root dry matter %; moisture of reported fresh yield
		yield_moisture = 100 - as.numeric(r$dm),
		harvest_index = as.numeric(r$hi),
		fwy_residue = as.numeric(r$fytha) * 1000,
		dmy_storage = as.numeric(r$dmry) * 1000,
		dmy_residue = as.numeric(r$dmvy) * 1000,
		NDVI = as.numeric(r$ndvi),
		planting_date = "2013",
		trial_id = paste0("Piura_", heat),
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		stringsAsFactors = FALSE
	)

	d <- d[!is.na(d$variety) & nzchar(d$variety), ]
	d <- merge(d, morph, by="variety", all.x=TRUE)
	d <- merge(d, origin, by="variety", all.x=TRUE)
	d <- merge(d, elev, by="variety", all.x=TRUE)
	d$yield_part[is.na(d$yield)] <- NA_character_
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
