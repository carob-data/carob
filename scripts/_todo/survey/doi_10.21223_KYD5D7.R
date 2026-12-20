# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Linea de salida de Conocimientos, Actitudes y Prácticas (CAP) sobre Deficiencia de Hierro (Anemia) en familias productoras de papa en la Sierra de La Libertad (September - October)

Through a gender-responsive pilot intervention, the project Anemia Zero is contributing to improve food security, nutrition, gender equality, and empowerment in potato-based production systems in high Andean regions of Peru (Curgos and Julcan Districts, Province Sanchez Carrion, Department of La Libertad) and to scale agricultural and nutrition innovations in coordination with the social protection programs (SPP) Juntos and Cuna Mas (both overseen by the Ministry of Development and Social Inclusion (MIDIS), as well as with other stakeholders. This survey was conducted between September 28th and October 21st, 2021 to evaluate changes in knowledge, attitude and practices corresponding to Anemia among 242 potato producing households (142 households from the intervention group and 100 households from the control group). The survey  presented 75 questions divided in the following sections: (1) Informed consent (2 questions), (A) Socioeconomic information from both parents and children (50 questions), (B) knowledge, attitude and practices corresponding to Anemia (31 questions), (C) crop production aspects (48 questions).
"

	issues <- "
	Eleven rows have no ID. They are not household records. A few of those rows have values in P54-P61, P74, and P76.
	The districts named in the abstract are not a column on the data sheet, so they are not assigned to every row.
	Coordinates are the La Libertad department centroid. Curgos and Julcan are named in the abstract but are not a column, so they were not georeferenced separately.
	The dictionary is a questionnaire layout, not a table of units, so the Pxx answers are not mapped.
	unknown variables: survey_group_
	"

	notes <- "
	Baseline CAP survey of potato-producing households in La Libertad, Peru, between 28 September and 21 October 2021. Country is Peru. The department in the abstract and the dataset description is La Libertad. The crop is potato.
	Grupo is the intervention or control assignment. The abstract counts 142 intervention households and 100 control households.
	Not processed: P01 through P133, including production questions. The question text is not joined, and production is not mapped to kg/ha.
	Not processed: 02_DataDictionary and the docx questionnaire.
	Not processed: 02_DataDictionary_CAP Anemia - La Libertad 2021 - Linea de Salida v2.xlsx: documentation or a codebook, not an observation table.
	"

	uri <- "doi:10.21223/KYD5D7"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP; IIN",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Cursor Grok 4.7",
		carob_completion = 25,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_DataSet_CAP Anemia - La Libertad 2021 - Linea de Salida v2.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))
	id <- trimws(as.character(r$ID))
	keep <- !is.na(id) & nzchar(id)
	r <- r[keep, ]
	id <- id[keep]

	d <- data.frame(
		trial_id = "CAP_anemia_LaLibertad_2021",
		hhid = id,
		country = "Peru",
		adm1 = "La Libertad",
		crop = "potato",
		survey_group_ = trimws(as.character(r$Grupo)),
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)
	# Coordinates are the GADM point-radius centroid of the department.
	geo <- data.frame(
		adm1 = "La Libertad",
		longitude = -78.3702,
		latitude = -7.9214,
		geo_uncertainty = 167311,
		geo_source = "GADM 4.1, adm1"
	)
	d <- merge(d, geo, by="adm1", all.x=TRUE, sort=FALSE)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
