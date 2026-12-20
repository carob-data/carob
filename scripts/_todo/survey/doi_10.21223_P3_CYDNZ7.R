# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Estudio de base de la metodología Madre&Bebe Caso: Red Latinpapa - Peru, 2008.

El presente es un informe del estudio de base de la metodología 'Mamá y Bebé' (M&B), desde 2008, la Red Latinpapa formó un equipo de trabajo para seleccionar un grupo de clones avanzados del programa de mejoramiento del CIP, integrando a varias instituciones como los programas nacionales de investigación (INIA, universidades e institutos), las ONGs, grupos de agricultores y empresas privadas (tiendas, procesadoras y restaurantes). Cada equipo, por región o lugar, se llama 'Consorcio de SPV'. Con estos consorcios, la Red Latinpapa halló como aliado al Proyecto Alianza Cambio Andino, para difundir el método Mamá y Bebé (MyB) en Perú. En 2008, el método se implementó en cuatro regiones productoras de papa en los Andes centrales, a una altitud mayor de 3 000 msnm, donde prevalecen los pequeños agricultores: Cusco, Huancavelica, Huánuco y Junín. En el primer año, solo tres consorcios establecieron los ensayos en las parcelas Mamá y Bebé según los lineamientos del método: el consorcio Junín (liderado por el Instituto Nacional de Innovación Agraria/Santa Ana), el consorcio Huancavelica-Junín (liderado por la ONG Grupo Yanapai) y el consorcio Huancavelica (liderado por la Universidad para el Desarrollo Andino - UDEA). Los consorcios cuentan con un estudio de línea de base y un estudio de monitoreo e impacto, elaborados por Cambio Andino. La capacitación se realizó en junio de 2008, en la estación experimental del CIP en Huancayo, Junín. Participaron 14 técnicos y 3 agricultores. Luego, los técnicos ejecutaron el método. Establecieron los ensayos a finales de 2008, en la época de lluvias. En 2009, se hicieron las evaluaciones en floración (en febrero) y las evaluaciones en cosecha (en mayo). En este ciclo, los consorcios de Cusco, Huancavelica, Junín y Huancavelica-Junín establecieron los ensayos en siete lugares.
"

	issues <- "
	No latitude or longitude. The abstract describes several sites above 3000 m, not one coordinate.
	Sex is coded 1 and 2. This dictionary does not print which code is male or female, so sex is not mapped.
	missing variables: latitude, longitude
	unknown variables: survey_group_
	"

	notes <- "
	Baseline of the Mama y Bebe potato method in Peru, 2008-2009. Country is the 1Pais column. The crop is potato.
	Department, province, district, and community are columns. Grupo_Encuest is objetivo or control.
	9NroMiembros is the number of household members.
	Not processed: Names and the rest of the household roster.
	Not processed: Production and plot questions. Units are not taken from the closed questionnaire.
	Not processed: Dictionary, the docx questionnaire, and the pdf.
	Not processed: 02_Data dictionary - Metodologia Mama&Bebe - Peru.xlsx: documentation or a codebook, not an observation table.
	"

	uri <- "doi:10.21223/P3_CYDNZ7"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 30,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_DataBase Madre&Bebe - Peru.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))
	adm2 <- trimws(as.character(r[["3Provinvia"]]))
	adm2[adm2 == "Anagraes"] <- "Angaraes"

	d <- data.frame(
		trial_id = "Mama_y_Bebe_Peru_2008",
		hhid = trimws(as.character(r$NroEnc)),
		country = trimws(as.character(r[["1Pais"]])),
		adm1 = trimws(as.character(r[["2Departamento"]])),
		adm2 = adm2,
		adm3 = trimws(as.character(r[["4Distrito"]])),
		location = trimws(as.character(r[["5Comunidad"]])),
		crop = "potato",
		hh_size = as.numeric(r[["9NroMiembros"]]),
		survey_group_ = trimws(as.character(r$Grupo_Encuest)),
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)
	geo <- data.frame(
		adm2 = c("Angaraes", "Chupaca", "Huancavelica", "Huancayo", "Huanuco", "Jauja", "Urubamba"),
		latitude = c(-12.9833, -12.0617, -12.7862, -12.0651, -9.9306, -11.7758, -13.3043),
		longitude = c(-74.7167, -75.2878, -74.9764, -75.2049, -76.2422, -75.4966, -72.1157)
	)
	m <- match(d$adm2, geo$adm2)
	d$latitude <- geo$latitude[m]
	d$longitude <- geo$longitude[m]

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
