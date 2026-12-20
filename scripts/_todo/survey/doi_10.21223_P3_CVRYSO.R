# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Participatory mapping for long-term monitoring and red listing of cultivated potato populations in Huancavelica, Peru

Biodiversity sustains a wide variety of genetic traits that are very valuable for the potato's adaption to changing environments and successful cultivation in the future. It is assumed that several factors are threatening biodiversity in the Andes. Without robust baselines and indicators used for reliable time lines, it is impossible to assess diversity loss or increase. Long-term studies in situ are necessary to distinguish short term fluctuation from general tendencies caused by environmental and socio-cultural shifts and to understand ongoing evolutionary principles within the potato genepool. Powerful tools are needed that facilitate the management, evolution and exchange of mainly oral transmitted traditional knowledge. Participatory mapping is such a tool where cognitive spatial knowledge is transformed into maps at grassroots level by trained community members. Local knowledge can be documented in context with social, political, biotic and abiotic factors and if accompanied with comprehensive capacity building and the application of robust indicators will strengthen the cross-generation knowledge exchange and sensitization towards land use shifts, resource dynamics affected by climate and societal related factors and pressure.  Most local farmers practice traditional small scale agriculture with focus on potato production, partly organized in sectoral fellow systems. Because of the high biological diversity, coexistence of wild potato species and the extensive local knowledge owned by the potato farmers, communities of this study site contribute to generate knowledge on dynamics of potato diversity in situ and complement the diversity hotspot network 'Chirapaq Ñan' for long-term in situ monitoring of cultivated potato. This dataset contributes to i) elaborate robust baseline to assess spatial and temporal dynamics and distribution ranges of potato diversity within and among fields, families and altitudinal belts, ii) elaborate on the application of utilized diversity indexes for red listing of potato landraces and cultivar types. The dataset contains parcel and community maps, geographic distribution of cultivated potato populations, red listing of potato landraces and cultivar types and supplementary files (surveys, protocols) used for this study.
"

	issues <- "
	No coordinates.
	A recorded value \"No data\" is stored as missing.
	write_files: ; geo_from_source, latitude, longitude.
	"

	notes <- "
	Household rows in Household_Dataset_Huancavelica.xlsx. Two title rows sit above the column names (row 3).
	Country and region are in the sheet. Code is the household code.
	AgeHousHead is the household head. GenHousHead Male/Female is stored as male/female.
	Household size is the sum of adults and children in the sheet.
	A cell value of \"No data\" is missing.
	Not processed: RotationRatio_Huancavelica.xlsx and the shapefile.
	Not processed: Livestock counts and labor columns on the household sheet.
	Not processed: CommunityBoundaries_Huancavelica_Castillapata.CPG: not read. .cpg file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Castillapata.dbf: not read. .dbf file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Castillapata.prj: not read. .prj file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Castillapata.rar: not read. .rar file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Castillapata.sbn: not read. .sbn file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Castillapata.sbx: not read. .sbx file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Castillapata.shp: not read. .shp file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Castillapata.shp.xml: not read. .xml file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Castillapata.shx: not read. .shx file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Huachhua.CPG: not read. .cpg file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Huachhua.dbf: not read. .dbf file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Huachhua.prj: not read. .prj file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Huachhua.rar: not read. .rar file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Huachhua.sbn: not read. .sbn file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Huachhua.sbx: not read. .sbx file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Huachhua.shp: not read. .shp file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Huachhua.shp.xml: not read. .xml file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Huachhua.shx: not read. .shx file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Pumaranra.CPG: not read. .cpg file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Pumaranra.dbf: not read. .dbf file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Pumaranra.prj: not read. .prj file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Pumaranra.rar: not read. .rar file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Pumaranra.sbn: not read. .sbn file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Pumaranra.sbx: not read. .sbx file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Pumaranra.shp: not read. .shp file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Pumaranra.shp.xml: not read. .xml file. Observation records are missing from d until this file is standardized.
	Not processed: CommunityBoundaries_Huancavelica_Pumaranra.shx: not read. .shx file. Observation records are missing from d until this file is standardized.
	"

	uri <- "doi:10.21223/P3/CVRYSO"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=4,
		data_organization = "CIP; Yanapai",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "hh_size",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 30,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Household_Dataset_Huancavelica.xlsx"]
	r <- carobiner::read.excel(f, skip=2)
	num <- function(x) {
		y <- trimws(as.character(x))
		y[!nzchar(y) | y %in% c("NA", ".", "No data")] <- NA_character_
		as.numeric(y)
	}
	sex <- tolower(trimws(as.character(r$GenHousHead)))
	d <- data.frame(
		hhid = trimws(as.character(r$Code)),
		country = trimws(as.character(r$Country)),
		adm1 = trimws(as.character(r$Region)),
		location = trimws(as.character(r$Community)),
		crop = "potato",
		age = num(r$AgeHousHead),
		sex = sex,
		hh_size = num(r[["# Adult_Hous"]]) + num(r[["# Chil_Hous"]]),
		on_farm = TRUE,
		is_survey = TRUE,
		irrigated = NA,
		trial_id = "Huancavelica_households",
		geo_from_source = FALSE
	)
	geo <- data.frame(
		location = c("Castilla Pata", "Huachhua", "Pumaranra"),
		latitude = c(-12.7833, -12.7500, -12.7667),
		longitude = c(-74.8333, -74.6667, -74.8667)
	)
	m <- match(d$location, geo$location)
	d$latitude <- geo$latitude[m]
	d$longitude <- geo$longitude[m]
	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
