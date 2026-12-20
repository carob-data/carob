# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Dataset for: Soil Analysis Compilation Dataset

Soil characterization of diverse localities from Peru (1989-2012) with the following variables collected: soil pH, electrical conductivity, calcium carbonate, organic matter, extractable phosporus, extractable potassium (kg/ha), sand, lime, clay, soil texture, cation exchange capacity, exchangable calcium, exchangable magnesium, exchangable potassium, exchangable sodium, exchangable aluminium + hidrogenum, total nitrogen and altitude.
"

	issues <- "
	pH method is not identified per row, so soil_pH may mix water and KCl suspensions.
	6 rows have Country = \"Peru\" and Adm1 = \"Paraguay\" with no GPS; coordinates left NA for human review.
	Extreme soil_pH, soil_EC, soil_SOM, soil_P, and soil_BS values outside terminag bounds are kept as reported.
	"

	notes <- "
	CIP compilation of soil characterization records across Peru (1989-2012, 1753 rows).
	Dictionary: EC is dS/m; CaCO3, OM, sand, silt (\"Lime\"), clay, and total N are %; P is modified Olsen (ppm); K is NH4OAc (ppm or kg/ha, never overlapping); CEC and exchangeable cations are meq/100g (NH4OAc pH 7); Fe, Cu, Zn are DTPA (ppm); B is hot-water curcumin (ppm).
	CaCO3 (%) -> g/kg (* 10); Total N (%) -> mg/kg (* 10000); Extractable K (kg/ha) -> mg/kg (/ 1.1).
	Workbook is read with col_types = \"text\" so sparse micronutrient columns (Fe, Cu, Zn, B, non-NA after row 1000) are not coerced to logical.
	Latitude and longitude are decimal degrees (dictionary mislabels unit as sexagesimal). Altitude -9999 is recoded to NA.
	10 Peru rows missing GPS are filled with province centroids (geo_from_source = FALSE, geo_uncertainty = 25000 m); 6 rows with Soil texture = \"Organic soil\" are moved to soil_type.
	Missing: on_farm: compilation mixes CIP La Molina station fields and external/farmer fields without a uniform flag.
	Missing: depth_top, depth_bottom: sampling depth is not reported in the workbook.
	Not processed: Date of submittion, Date of reporting, Sheet Reception, Researcher, Laboratory code: lab administration fields.
	Not processed: Type of Analysis: nearly all rows are \"Soil characterization\".
	Not processed: Field, Sampling area, Observation: free text notes (some rows mark \"Coordenada centroide\").
	Not processed: Total Cations, Total Bases: sums of already-mapped exchangeable cations.
	Not processed: Soluble Magnesium: completely empty column.
	Not processed: data_dictionary.xlsx: codebook, not an observation table.
	"

	uri <- "doi:10.21223/SVQF9U"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_soil_data.xlsx"]
	# Read all columns as text to prevent readxl guessing logical on sparse columns (Fe, Cu, Zn, B)
	r <- carobiner::read.excel(f, na=c("NULL", ""), col_types="text", fix_names=TRUE)

	tex <- tolower(trimws(r$Soil.texture))
	tex[tex == "silt loam"] <- "silty loam"
	tex[!nzchar(tex)] <- NA_character_
	stype <- ifelse(tex %in% "organic soil", "organic soil", NA_character_)
	tex[tex %in% "organic soil"] <- NA_character_

	k_ppm <- as.numeric(r$Extractable.Potassium.ppm)
	k_kg <- as.numeric(r$Extractable.Potassium.kg.ha)
	# Rows report either ppm or kg/ha (never both); approximate mg/kg as kg/ha / 1.1
	k_ppm[is.na(k_ppm)] <- k_kg[is.na(k_ppm)] / 1.1

	elev <- as.numeric(r$Altitude)
	elev[!is.na(elev) & elev < -200] <- NA_real_

	adm1 <- carobiner::fix_name(r$Adm1, "title")
	adm1[adm1 == "Junin"] <- "Junín"
	adm1[adm1 == "Huanuco"] <- "Huánuco"

	d <- data.frame(
		sample_id = r$Id,
		date = r$Year,
		soil_sample_date = r$Year,
		country = trimws(r$Country),
		adm1 = adm1,
		adm2 = carobiner::fix_name(r$Adm2, "title"),
		adm3 = carobiner::fix_name(r$Adm3, "title"),
		location = carobiner::fix_name(r$Locality, "title"),
		longitude = as.numeric(r$Longitude),
		latitude = as.numeric(r$Latitude),
		elevation = elev,
		soil_pH = as.numeric(r$Soil.pH),
		soil_EC = as.numeric(r$Electrical.conductivity),
		# % -> g/kg
		soil_CaCO3 = as.numeric(r$Calcium.Carbonate) * 10,
		soil_SOM = as.numeric(r$Organic.matter),
		soil_P = as.numeric(r$Extractable.Phosphorus),
		soil_P_method = "modified Olsen",
		soil_K = k_ppm,
		soil_sand = as.numeric(r$Sand),
		soil_silt = as.numeric(r$Lime),
		soil_clay = as.numeric(r$Clay),
		soil_texture = tex,
		soil_type = stype,
		soil_CEC = as.numeric(r$Cation.exchange.capacity),
		soil_Ca_exch = as.numeric(r$Exchangeable.Calcium),
		soil_Mg_exch = as.numeric(r$Exchangeable.Magnesium),
		soil_K_exch = as.numeric(r$Exchangeable.Potassium),
		soil_Na_exch = as.numeric(r$Exchangeable.Sodium),
		soil_ex_acidity = as.numeric(r$Exchangeable.Aluminium.hidrogenum),
		soil_BS = as.numeric(r$Base.Saturation),
		# % -> mg/kg
		soil_N_total = as.numeric(r$Total.nitrogen) * 10000,
		soil_Fe = as.numeric(r$Iron),
		soil_Cu = as.numeric(r$Copper),
		soil_Zn = as.numeric(r$Zinc),
		soil_B = as.numeric(r$Soluble.Boron),
		is_survey = TRUE
	)

	d$geo_from_source <- NA
	d$geo_from_source[!is.na(d$longitude) & !is.na(d$latitude)] <- TRUE
	d$geo_uncertainty <- NA_real_

	# Province centroids for 10 Peru rows missing GPS (excluding 6 contradictory Country=Peru, Adm1=Paraguay rows)
	geo <- data.frame(
		adm2 = c("Junin", "Satipo", "Oxapampa", "Lima", "Huancayo"),
		lon_est = c(-75.99, -74.64, -75.40, -76.95, -75.21),
		lat_est = c(-11.16, -11.25, -10.58, -12.08, -12.07)
	)
	miss <- is.na(d$longitude) | is.na(d$latitude)
	gi <- match(d$adm2[miss], geo$adm2)
	fill <- which(miss)[!is.na(gi)]
	d$longitude[fill] <- geo$lon_est[gi[!is.na(gi)]]
	d$latitude[fill] <- geo$lat_est[gi[!is.na(gi)]]
	d$geo_from_source[fill] <- FALSE
	d$geo_uncertainty[fill] <- 25000

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
