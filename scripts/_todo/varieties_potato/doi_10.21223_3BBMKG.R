# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# data_organization: UNPRG (Universidad Nacional Pedro Ruiz Gallo, Lambayeque, Peru)

carob_script <- function(path) {

"
Dataset for: Assessing Micronutrient Concentrations in Highland Potato Varieties during 2006

In various regions of Peru, collaborative studies were conducted in 2006 to assess local potato varieties, with the support of the National Institute of Agricultural Innovation (INIA), the Yanapai group, and Pedro Ruiz Gallo University, which provided the necessary materials for micronutrient analysis, including iron, zinc, and others. In Cusco, 19 varieties were evaluated in the Challabamba area and 41 varieties in the Anta region. Huancavelica assessed 18 varieties in Ccasapata. Puno examined 12 varieties, while Cajamarca studied 10. In Huanuco, 18 varieties were assessed, while Lambayeque conducted studies on 7 varieties, and Junin examined 17 local potato varieties.
"

	issues <- "
	Values below the ICP-OES detection limit (e.g. \"< 0.3\", \"< 0.07\", \"< 5\", \"< 1\", \"< 0.1\", \"< 0.5\", \"< 0.6\" mg/kg DW) are set to 0 per CIP fieldbook Notes rule_8; Cr, Se, Pb, and Co were below detection in all samples.
	File 01 (Lambayeque) lists Departament/Province/District = Lambayeque (and TMIN200608_LAMBAY_LNP.xls gives coastal UNPRG campus coords -6.7018, -79.9067, 19 m), while Locality lists highland Cajamarca towns (Huagal, Cutervo, Llama, Chota) where UNPRG sourced the varieties; mapped here to their Cajamarca GADM units and coordinates (geo_from_source = FALSE).
	In file 01, TMIN200608_LAMBAY_LNP.xls has conflicting dates (Minimal: 2006-12-15 to 2007-06-13; Installation: planting 2006-08-15, harvest 2005-05-10 [before planting]); the other 7 .xls workbooks are restricted, so planting_date uses the YYYY-MM encoded in each TMINYYYYMM trial code and harvest_date uses fieldbook Year = \"2007\".
	Four small hamlets in Challabamba district, Cusco (Turuyuq, Kulluni, Rosasani, Atumi) and unspecified Huancavelica rows (Locality = \"-\") could not be located precisely and fall back to GADM adm3 point-radius coordinates.
	File 05 (Huancavelica) lists District = Vilca for Ccasapata and Santa Rosa, whereas CIP coordinates from companion trial doi:10.21223/NFVD8U place them in Acobamba/Paucara and Huancavelica/Huancavelica respectively.
	One sample in file 04 (Anta, Moro Orqo rep 2, lab code 833.1) has NA dry matter (yield_moisture = NA) despite numeric FW/DW mineral values.
	13 samples in Quichqui, Huánuco have tuber_Ca below the terminag lower bound (0.0035-0.0189 vs 0.02 mg/g DW), consistent across replicates and kept as reported.
	Because individual varieties within files 01, 05, and 08 come from different localities, tubers may represent collected regional samples analyzed in duplicate rather than single-site randomized field trials (only the restricted/open Lambayeque .xls states CRD).
	"

	notes <- "
	Missing: yield, irrigated, N_fertilizer, P_fertilizer, K_fertilizer
	Fresh-weight mineral columns (mg/100g FW) are omitted as exact algebraic conversions of DW concentrations and dry matter (per 09_Data_dictionary.xlsx).
	All 8 unrestricted .txt fieldbooks are UTF-8 with BOM; TMIN200608_LAMBAY_LNP.xls has the same 14 mineral rows as 01_Fieldbook_TMIN200608_LAMBAY_LNP.txt and was used only for metadata inspection.
	Not processed: 09_Data_dictionary.xlsx: variable definitions and ontology metadata.
	Not processed: TMIN200608_LAMBAY_LNP.xls: duplicate of 01_Fieldbook_TMIN200608_LAMBAY_LNP.txt (the other 7 .xls workbooks are restricted on CIP Dataverse).
	Not processed: Breeder Code or Collecting Number, Code laboratory: redundant breeder codes (present only for varieties already having CIP numbers) and lab IDs.
	"

	uri <- "doi:10.21223/3BBMKG"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		data_organization = "CIP;INIA;Yanapai;UNPRG",
		publication = NA,
		project = NA,
		# CRD reported in TMIN200608_LAMBAY_LNP.xls Installation sheet (other 7 .xls files are restricted)
		design = "CRD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield_moisture;tuber_Fe;tuber_Mn;tuber_B;tuber_Cu;tuber_Zn;tuber_Ca;tuber_Mg;tuber_K;tuber_P;tuber_S;tuber_Na;tuber_Al;tuber_Ti;tuber_Cr;tuber_Se;tuber_Pb;tuber_Cd;tuber_Mo;tuber_Co;tuber_Ni",
		carob_contributor = NA,
		carob_LLM = "Gemini 3.1 Pro",
		carob_date = "2026-12-10",
		carob_completion = 90,
		carob_effort = 0
	)

	parse_num <- function(x) {
		z <- trimws(as.character(x))
		z[!nzchar(z) | z %in% c("NA", "-")] <- NA_character_
		# Below-detection results (e.g. "< 0.3", "< 5") are set to 0 per CIP fieldbook Notes rule_8
		z[grepl("^<", z)] <- "0"
		as.numeric(z)
	}

	read_fieldbook <- function(fname, planting_date) {
		f <- ff[basename(ff) == fname]
		r <- read.delim(f, check.names=FALSE, fileEncoding="UTF-8-BOM",
			quote="\"", comment.char="", stringsAsFactors=FALSE)
		names(r) <- trimws(names(r))

		instn_col <- if ("INSTN" %in% names(r)) "INSTN" else "Accession number"
		instn <- trimws(as.character(r[[instn_col]]))
		if ("Accession name" %in% names(r)) {
			variety <- trimws(as.character(r[["Accession name"]]))
		} else {
			variety <- instn
		}
		# Normalize curly apostrophe in Quechua variety name (e.g. "Cuchillo P’aki")
		variety <- gsub("\u2019", "'", variety)
		rep_col <- if ("REP" %in% names(r)) "REP" else "Repetitions"
		loc_raw <- gsub("\\s+", " ", trimws(as.character(r$Locality)))
		dist_raw <- trimws(as.character(r$District))
		dep_raw <- trimws(as.character(r$Departament))

		data.frame(
			raw_key = paste(dep_raw, dist_raw, loc_raw, sep="|"),
			rep = as.integer(r[[rep_col]]),
			crop = "potato",
			variety = variety,
			variety_code = ifelse(grepl("^CIP", instn), instn, NA_character_),
			treatment = variety,
			planting_date = planting_date,
			harvest_date = as.character(r$Year),
			yield_part = "tubers",
			yield_moisture = 100 - parse_num(r[["Percentage Dry matter(%)"]]),
			# Tuber dry-weight minerals converted from mg/kg DW to mg/g DW (terminag unit)
			tuber_Fe = parse_num(r[["Fe (mg/kg,DW)"]]) / 1000,
			tuber_Mn = parse_num(r[["Mn (mg/kg,DW)"]]) / 1000,
			tuber_B = parse_num(r[["B (mg/kg,DW)"]]) / 1000,
			tuber_Cu = parse_num(r[["Cu (mg/kg,DW)"]]) / 1000,
			tuber_Zn = parse_num(r[["Zn (mg/kg,DW)"]]) / 1000,
			tuber_Ca = parse_num(r[["Ca (mg/kg,DW)"]]) / 1000,
			tuber_Mg = parse_num(r[["Mg (mg/kg,DW)"]]) / 1000,
			tuber_K = parse_num(r[["K (mg/kg,DW)"]]) / 1000,
			tuber_P = parse_num(r[["P (mg/kg,DW)"]]) / 1000,
			tuber_S = parse_num(r[["S (mg/kg,DW)"]]) / 1000,
			tuber_Na = parse_num(r[["Na (mg/kg,DW)"]]) / 1000,
			tuber_Al = parse_num(r[["Al (mg/kg,DW)"]]) / 1000,
			tuber_Ti = parse_num(r[["Ti (mg/kg,DW)"]]) / 1000,
			tuber_Cr = parse_num(r[["Cr (mg/kg,DW)"]]) / 1000,
			tuber_Se = parse_num(r[["Se (mg/kg,DW)"]]) / 1000,
			tuber_Pb = parse_num(r[["Pb (mg/kg,DW)"]]) / 1000,
			tuber_Cd = parse_num(r[["Cd (mg/kg,DW)"]]) / 1000,
			tuber_Mo = parse_num(r[["Mo (mg/kg,DW)"]]) / 1000,
			tuber_Co = parse_num(r[["Co (mg/kg,DW)"]]) / 1000,
			tuber_Ni = parse_num(r[["Ni (mg/kg,DW"]]) / 1000,
			stringsAsFactors = FALSE
		)
	}

	# Planting year-month taken from CIP TMINYYYYMM trial codes in each fieldbook filename
	file_specs <- data.frame(
		fname = c(
			"01_Fieldbook_TMIN200608_LAMBAY_LNP.txt",
			"02_Fieldbook_TMIN200608_QUICHQ_LNP.txt",
			"03_Fieldbook_TMIN200610_QUILCA_LNP.txt",
			"04_Fieldbook_TMIN200612_ANTA_Cusco_LNP_II.txt",
			"05_Fieldbook_TMIN200612_CCASAP_Huancavelica_LNP.txt",
			"06_Fieldbook_TMIN200612_ILLPA_LNP.txt",
			"07_Fieldbook_TMIN200612_LAENCANADA_LNP.txt",
			"08_Fieldbook_TMIN200612_Pau_Cusco_LNP_I.txt"
		),
		planting_date = c(
			"2006-08", "2006-08", "2006-10", "2006-12",
			"2006-12", "2006-12", "2006-12", "2006-12"
		),
		stringsAsFactors = FALSE
	)

	dl <- lapply(seq_len(nrow(file_specs)), function(i) {
		read_fieldbook(file_specs$fname[i], file_specs$planting_date[i])
	})
	d <- do.call(rbind, dl)

	# Georeference lookup verified against GADM 4.1 Peru level-3 polygons.
	# Ccasapata and Santa Rosa coordinates follow companion CIP 2006 trial doi:10.21223/NFVD8U.
	# Unlocated Challabamba hamlets (Turuyuq, Kulluni, Rosasani, Atumi) and unspecified Huancavelica rows
	# use offline GADM 4.1 adm3 point-radius coordinates from carobiner::adm_pointRadius().
	geo <- data.frame(
		raw_key = c(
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
		geo_source = c(
			"Mapcarta; GADM 4.1", "Mapcarta; GADM 4.1", "GeoNames; GADM 4.1", "GeoNames; GADM 4.1",
			"Mapcarta; GADM 4.1", "Wikipedia; GADM 4.1", "Wikipedia; GADM 4.1",
			"CIP (doi:10.21223/NFVD8U); GADM 4.1", "CIP (doi:10.21223/NFVD8U); GADM 4.1", "GADM 4.1, adm3",
			"OSM; GADM 4.1", "Wikidata; GADM 4.1",
			"Mindat; GADM 4.1", "DePeru; GADM 4.1", "Mapcarta; GADM 4.1",
			"GADM 4.1, adm3", "GADM 4.1, adm3", "GADM 4.1, adm3", "GADM 4.1, adm3"
		),
		geo_from_source = FALSE,
		stringsAsFactors = FALSE
	)

	d <- merge(d, geo, by="raw_key", all.x=TRUE, sort=FALSE)
	d$raw_key <- NULL
	d$on_farm <- NA
	d$is_survey <- FALSE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
