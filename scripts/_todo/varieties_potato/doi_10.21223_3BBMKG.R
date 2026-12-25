# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# data_organization: UNPRG (Universidad Nacional Pedro Ruiz Gallo, Peru)

carob_script <- function(path) {

"
Dataset for: Assessing Micronutrient Concentrations in Highland Potato Varieties during 2006

In various regions of Peru, collaborative studies were conducted in 2006 to assess local potato varieties, with the support of the National Institute of Agricultural Innovation (INIA), the Yanapai group, and Pedro Ruiz Gallo University, which provided the necessary materials for micronutrient analysis, including iron, zinc, and others. In Cusco, 19 varieties were evaluated in the Challabamba area and 41 varieties in the Anta region. Huancavelica assessed 18 varieties in Ccasapata. Puno examined 12 varieties, while Cajamarca studied 10. In Huanuco, 18 varieties were assessed, while Lambayeque conducted studies on 7 varieties, and Junin examined 17 local potato varieties.
"

issues <- "
	Planting dates are the year and month in the trial codes (file names); no other dates are available.
	The Lambayeque workbook has impossible dates (harvest in May 2005, planting in August 2006).
	File 01 has Lambayeque as district, but its localities are towns in Cajamarca (used here).
	File 05 has Vilca as district; the CIP trial doi:10.21223/NFVD8U has Ccasapata in Paucara.
	Tubers may be regional samples analyzed in duplicate, rather than from field trials.
	13 samples in Quichqui have a calcium content below the lower bound of terminag (0.0035-0.0189 mg/g).
	Four hamlets in Challabamba and one Huancavelica site were not located; district coordinates are used.
"

notes <- "
	Missing: yield, fertilizer, irrigation, on_farm.
	Concentrations below the detection limit are set to 0; Cr, Se and Pb were never detected and are omitted.
	NOT PROCESSED: fresh-weight concentrations, which follow from the dry-weight values and dry matter.
	NOT PROCESSED: TMIN200608_LAMBAY_LNP.xls, which has the same data as file 01.
"

	uri <- "doi:10.21223/3BBMKG"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIP;INIA;Yanapai;UNPRG",
		publication = NA,
		project = NA,
		# only given for Lambayeque
		design = "CRD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Mn;tuber_B;tuber_Cu;tuber_Zn;tuber_Ca;tuber_Mg;tuber_K;tuber_P;tuber_S;tuber_Na;tuber_Al;tuber_Ti;tuber_Cd;tuber_Mo;tuber_Co;tuber_Ni",
		carob_contributor = NA,
		carob_date = "2026-12-10",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	# the names of the identifier columns differ between the files
	get_fieldbook <- function(f) {
		r <- read.delim(f, check.names=FALSE, fileEncoding="UTF-8-BOM")
		names(r) <- trimws(names(r))
		names(r)[names(r) == "Accession number"] <- "INSTN"
		names(r)[names(r) == "Repetitions"] <- "REP"
		# file 05 only has INSTN
		if (is.null(r[["Accession name"]])) r[["Accession name"]] <- r$INSTN

		d <- data.frame(
			site = paste(r$Departament, r$District, gsub(" +", " ", r$Locality), sep="|"),
			# from the trial code in the file name, such as TMIN200608
			planting_date = gsub(".*_TMIN([0-9]{4})([0-9]{2})_.*", "\\1-\\2", basename(f)),
			harvest_date = as.character(r$Year),
			rep = r$REP,
			variety = gsub("\u2019", "'", trimws(r[["Accession name"]])),
			variety_code = ifelse(grepl("^CIP", r$INSTN), r$INSTN, NA),
			yield_moisture = 100 - as.numeric(r[["Percentage Dry matter(%)"]])
		)
		# mg/kg to mg/g; "< x" is below the detection limit
		for (el in c("Fe", "Mn", "B", "Cu", "Zn", "Ca", "Mg", "K", "P", "S", "Na", "Al", "Ti", "Cd", "Mo", "Co", "Ni")) {
			x <- r[[grep(paste0("^", el, " \\(mg/kg,DW"), names(r))]]
			d[[paste0("tuber_", el)]] <- as.numeric(sub("^ *<.*", "0", x)) / 1000
		}
		d
	}

	d <- lapply(grep("_Fieldbook_TMIN.*txt$", ff, value=TRUE), get_fieldbook)
	d <- do.call(rbind, d)
	d$treatment <- d$variety

	# the coordinates of Ccasapata and Santa Rosa are from the CIP trial doi:10.21223/NFVD8U;
	# the four hamlets in Challabamba and the Huancavelica site without a locality
	# could not be located and use the center and radius of their district (GADM 4.1)
	geo <- data.frame(
		site = c(
			"Lambayeque|Lambayeque|Huagal",
			"Lambayeque|Lambayeque|Cutervo",
			"Lambayeque|Lambayeque|Llama",
			"Lambayeque|Lambayeque|Chota",
			"Huánuco|Tantamayo|Quichqui",
			"Junín|Quilcas|Quilcas",
			"Cusco|Anta|Anta",
			"Huancavelica|Vilca|Ccasapata",
			"Huancavelica|Vilca|Santa Rosa",
			"Huancavelica|Huancavelica|-",
			"Puno|Paucarcolla|Illpa",
			"Cajamarca|Encañada|La Encañada",
			"Cusco|Challabamba|Atapata",
			"Cusco|Challabamba|Pachamachay",
			"Cusco|Challabamba|Cochacochayocc",
			"Cusco|Challabamba|Turuyuq",
			"Cusco|Challabamba|Kulluni",
			"Cusco|Challabamba|Rosasani",
			"Cusco|Challabamba|Atumi"
		),
		trial_id = c(
			"Huagal_2006", "Cutervo_2006", "Llama_2006", "Chota_2006",
			"Quichqui_2006", "Quilcas_2006", "Anta_2006",
			"Ccasapata_2006", "SantaRosa_2006", "Huancavelica_2006",
			"Illpa_2006", "LaEncanada_2006",
			"Atapata_2006", "Pachamachay_2006", "Cochacochayocc_2006",
			"Turuyuq_2006", "Kulluni_2006", "Rosasani_2006", "Atumi_2006"
		),
		country = "Peru",
		adm1 = c(
			"Cajamarca", "Cajamarca", "Cajamarca", "Cajamarca",
			"Huánuco", "Junín", "Cusco",
			"Huancavelica", "Huancavelica", "Huancavelica",
			"Puno", "Cajamarca",
			"Cusco", "Cusco", "Cusco",
			"Cusco", "Cusco", "Cusco", "Cusco"
		),
		adm2 = c(
			"San Marcos", "Cutervo", "Chota", "Chota",
			"Huamalíes", "Huancayo", "Anta",
			"Acobamba", "Huancavelica", "Huancavelica",
			"Puno", "Cajamarca",
			"Paucartambo", "Paucartambo", "Paucartambo",
			"Paucartambo", "Paucartambo", "Paucartambo", "Paucartambo"
		),
		adm3 = c(
			"Jose Sabogal", "Cutervo", "Llama", "Chota",
			"Tantamayo", "Quilcas", "Anta",
			"Paucara", "Huancavelica", "Huancavelica",
			"Paucarcolla", "Encañada",
			"Challabamba", "Challabamba", "Challabamba",
			"Challabamba", "Challabamba", "Challabamba", "Challabamba"
		),
		location = c(
			"Huagal", "Cutervo", "Llama", "Chota",
			"Quichqui", "Quilcas", "Anta",
			"Ccasapata", "Santa Rosa", NA_character_,
			"Illpa", "La Encañada",
			"Atapata", "Pachamachay", "Cochacochayocc",
			"Turuyuq", "Kulluni", "Rosasani", "Atumi"
		),
		longitude = c(
			-77.9820, -78.8182, -79.1201, -78.6486,
			-76.7055, -75.2610, -72.1490,
			-74.7643, -74.9475, -75.0885,
			-70.0923, -78.3467,
			-71.7167, -71.8030, -71.7759,
			-71.7677, -71.7677, -71.7677, -71.7677
		),
		latitude = c(
			-7.2130, -6.3774, -6.5146, -6.5614,
			-9.4089, -11.9381, -13.4710,
			-12.7742, -12.7819, -12.8459,
			-15.7017, -7.0859,
			-13.1167, -13.0825, -13.1069,
			-13.1355, -13.1355, -13.1355, -13.1355
		),
		geo_uncertainty = c(
			5000, 5000, 5000, 5000,
			2000, 3000, 5000,
			2000, 2000, 31721,
			5000, 5000,
			3000, 2000, 2000,
			23736, 23736, 23736, 23736
		),
		# coordinates of the places, all checked to fall in the district (adm3) of GADM 4.1
		geo_source = c(
			rep("gazetteer; GADM 4.1", 9), "GADM 4.1, adm3",
			"gazetteer; GADM 4.1", "gazetteer; GADM 4.1",
			"gazetteer; GADM 4.1", "gazetteer; GADM 4.1", "gazetteer; GADM 4.1",
			"GADM 4.1, adm3", "GADM 4.1, adm3", "GADM 4.1, adm3", "GADM 4.1, adm3"
		),

		geo_from_source = FALSE
	)

	d <- merge(d, geo, by="site", all.x=TRUE)
	d$site <- NULL
	d$crop <- "potato"
	d$yield_part <- "tubers"
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
