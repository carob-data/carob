# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Replication data for: Demand of high quality seed in Ecuador

The use of high quality seed is one of the current strategies to increase seed and food security in the highlands of Ecuador. Unfortunately, poor information about farmers' demand of high quality seed limits the implementation of this strategy. For this reason, this study aimed to investigate the characteristics of the demand of high quality seed in the country. To do this, 150 potato producers were surveyed using the rapid market assessment in five Ecuadorian provinces: Cañar, Carchi, Chimborazo, Cotopaxi, and Tungurahua (data in 'survey_answers1' and 'survey_answers2' sheet). Also, 13 interviews were carried out with experts that are involved in the seed value chain (data in the sheets referring to interviews and in the report associated to this study).
"

	issues <- "
	No yield, fertilizer rates, or dates; coordinates are province centroids (geo_from_source = FALSE).
	Interviews.xls sheets interview1 to interview13 are empty.
	"

	notes <- "
	Dictionary codes: a3_sexo 1 = female / 0 = male; c9_riego 0 = yes / 1 = no; c8_papa is potato area planted (ha, mapped to field_size).
	Not processed: survey_answers2 and the parcel-by-variety block on survey_answers1. Those columns are preference and plot codes, not a yield.
	Not processed: X2 and X3 repeat the region and province already stored as adm1.
	Not processed: Interviews.xls sheets interview1 to interview13 are empty.
	Not processed: Dictionary.xlsx: the definitions used above.
	"

	uri <- "doi:10.21223/P3/ZP9LYT"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIP; OAGRO",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 50,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Surveys.xls"]
	r <- carobiner::read.excel(f, sheet = "survey_answers1", na=c("", "NA"))
	sex <- trimws(as.character(r$a3_sexo))
	sex <- c("1" = "female", "0" = "male")[sex]
	# dictionary: 0 = yes, 1 = no
	riego <- r$c9_riego
	irrigated <- rep(NA, nrow(r))
	irrigated[!is.na(riego) & riego == 0] <- TRUE
	irrigated[!is.na(riego) & riego == 1] <- FALSE

	adm1 <- trimws(as.character(r$c1_provin))
	adm1[tolower(adm1) == "canar"] <- "Cañar"
	# Province centroid coordinates from gazetteer
	geo <- data.frame(
		adm1 = c("Cañar", "Carchi", "Chimborazo", "Cotopaxi", "Tungurahua"),
		latitude = c(-2.559, 0.783, -1.664, -0.935, -1.254),
		longitude = c(-78.938, -77.883, -78.654, -78.615, -78.623),
		geo_uncertainty = 25000,
		geo_source = "gazetteer",
		geo_from_source = FALSE
	)

	d <- data.frame(
		trial_id = "Ecuador_seed_demand",
		hhid = trimws(as.character(r$X1)),
		country = "Ecuador",
		adm1 = adm1,
		adm2 = trimws(as.character(r$c2_canton)),
		adm3 = trimws(as.character(r$c3_parroq)),
		location = trimws(as.character(r$c4_comun)),
		crop = "potato",
		sex = unname(sex),
		age = as.numeric(r$a2_edad),
		hh_size = as.numeric(r$b1_perso),
		elevation = as.numeric(r$c5_altura),
		field_size = as.numeric(r$c8_papa),
		irrigated = irrigated,
		on_farm = TRUE,
		is_survey = TRUE
	)
	d <- merge(d, geo, by="adm1", all.x=TRUE, sort=FALSE)
	rownames(d) <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
