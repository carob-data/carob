# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# land_prep_dap    days after planting when ridging and/or tie-ridging was performed ("; "-separated, or "none")
# panicle_weight   average sorghum panicle (head) weight (g)

carob_script <- function(path) {

"
Effect of ridging and tie-ridging time on the yield performance of sorghum at Gumara-Maksegnit, north-western Ethiopia. Year 1 ran from 2014-06-01 to 2014-12-01 and year 2 from 2015-06-01 to 2015-12-31. Eight treatments and three replications.
"

issues <- "
	Grain yield is not adjusted for moisture and no moisture value is given; on_farm and irrigated are not clearly stated (the dictionary replicate sentence was copy-pasted from a teff trial).
	DataDictionary_Introduction.csv gives projected coordinates (346012, 1373577) with CRS listed as unknown; converted assuming WGS84 UTM Zone 37N (12.4215 N, 37.5833 E in Gumara-Maksegnit watershed).
"

notes <- "
	Sorghum ridging and tie-ridging timing trial (RCBD, 8 treatments x 3 reps) at Gumara-Maksegnit in 2014 and 2015.
	Plot area (4.5 m x 5 m = 22.5 m2) and RCBD layout come from Experimental_Layout.pdf; Stand_Count was converted to plant_density (plants/ha).
	Grain and stover yields (t/ha -> kg/ha); stover moisture basis is unstated so stored as y_residue.
	Planting and harvest dates are the dictionary season windows (2014-06-01 to 2014-12-01; 2015-06-01 to 2015-12-31); ridging/tying timing stored as land_prep_dap rather than synthetic calendar dates.
	Head_Lenght mapped to panicle_length (cm), Tillers_N to tiller_number (tillers/plant), and Head_Weight to panicle_weight (g).
	Missing: N_fertilizer, P_fertilizer, K_fertilizer, yield_moisture, on_farm, irrigated.
	NOT PROCESSED
	DataDictionary_ElementDescription.csv, DataDictionary_Introduction.csv, DataDictionary_UniqueIdentifier.csv: metadata/codebooks only.
	Experimental_Layout.pdf: plot layout diagram used for design and plot_area.
"

	uri <- "hdl:20.500.11766.1/FK2/P024VP"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "ICARDA",
		publication = NA,
		project = "Reducing land degradation and farmers' vulnerability to climate change in the highland dry areas of north-western Ethiopia",
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "land_prep_method;land_prep_dap",
		response_vars = "yield;y_residue;plant_height;panicle_length;panicle_weight;tiller_number;plant_density",
		carob_contributor = "Cedric Ngakou",
		carob_date = "2026-10-30",
		carob_LLM = "Cursor Grok 4.7",
		carob_completion = 95,
		carob_effort = 2
	)

	f <- ff[basename(ff) == "ExperimentalData.csv"]
	f1 <- ff[basename(ff) == "Treatment.csv"]
	r <- read.csv(f, sep=";", check.names=FALSE)
	r1 <- read.csv(f1, sep=";", check.names=FALSE, fill=TRUE)
	r1 <- r1[, 1:2]
	names(r1) <- c("Treatment", "treatment")
	r <- r[!is.na(r$Year), ]

	trt <- trimws(r1$treatment[match(r$Treatment, r1$Treatment)])
	start <- c("1"="2014-06-01", "2"="2015-06-01")
	end <- c("1"="2014-12-01", "2"="2015-12-31")
	yr <- as.character(r$Year)
	# Ridging and tying timings (weeks after planting * 7) from Treatment.csv
	lp_dap <- c("0", "0; 49", "21", "21; 42", "21; 63", "21; 84", "56", "none")

	d <- data.frame(
		trial_id = paste0("year", yr),
		country = "Ethiopia",
		adm1 = "Amhara",
		location = "Gumara-Maksegnit",
		# Converted from source projected coordinates (346012 E, 1373577 N) assuming WGS84 UTM Zone 37N
		latitude = 12.4215,
		longitude = 37.5833,
		geo_from_source = TRUE,
		geo_uncertainty = 500,
		plot_id = paste(yr, r$Treatment, r$Replicate, sep="_"),
		plot_area = 22.5, # 4.5 m x 5 m from Experimental_Layout.pdf
		rep = as.integer(r$Replicate),
		crop = "sorghum",
		treatment = trt,
		land_prep_method = ifelse(r$Treatment == 8, "conventional", "tied ridges"),
		land_prep_dap = lp_dap[r$Treatment],
		planting_date = unname(start[yr]),
		harvest_date = unname(end[yr]),
		plant_density = as.numeric(r$Stand_Count) / 22.5 * 10000,
		plant_height = as.numeric(r$Plant_Height),
		tiller_number = as.numeric(r$Tillers_N),
		panicle_length = as.numeric(r$Head_Lenght),
		panicle_weight = as.numeric(r$Head_Weight),
		y_residue = as.numeric(r$Stover) * 1000,
		yield = as.numeric(r$Yield) * 1000,
		yield_part = "grain",
		yield_isfresh = NA,
		on_farm = NA,
		irrigated = NA,
		is_survey = FALSE
	)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
