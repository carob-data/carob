# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# field_area: field surface area as recorded (Surf_area; unit not stated, likely m2)
# crop_age_months: cassava field age in months after planting (Field_age)
# plant_number: sampled plant number within field (1-5)
# root_number: total storage roots counted per plant (Total_root)
# root_rotten: number of rotten storage roots per plant (Rotten_root)
# bud_necrosis: logical; bud necrosis present
# necrosis_aerial: logical; necrosis on aerial plant parts
# necrosis_type: root necrosis type ("Wet", "Dry", "No necrosis")
# necrosis_color: root necrosis color ("Black", "Dark brown", "Brown")
# arts_present: logical; presence of African root and tuber scale (ARTS_presence)
# soil_moisture_class: soil moisture class from codebook ("humid", code 2)

carob_script <- function(path) {

"
Understanding cassava rotting and underlying pathogens across major production regions of Cameroon

Diagnostic and surveillance network established for characterization, monitoring and surveillance of Cassava root rot. The present initiative aims at assessing the situation of cassava rotting and underlying pathogens  in major cassava production regions in Cameroon to inform priority actions.
"

	issues <- "
	ID 69 (FieldNo 14, plant 4): Rotten_root = 5 out of Total_root = 4 → root_infection 125%; left as recorded.
	Surf_area unit not stated (values 600-40000, likely m2); FieldNo 3 has 2500–2504 across plants 1-5 (likely Excel drag-fill).
	FieldNo 5 plant 5 (Mbam essoombam) longitude 11.16602 vs 11.39218 on plants 1-4; left as recorded.
	ARTS_presence is 0/1 presence/absence (2 NAs), not a count; pest_species set when present and arts_present preserves absence/NA.
	"

	notes <- "
	Missing: planting_date
	Diagnostic survey of cassava root rot across 45 fields (5 plants/field = 225 plant observations) in Sud, Centre, and Littoral, Cameroon, October 2022.
	All 225 plant-level records kept without aggregation, grouped by field_id/hhid.
	Dates mix d/m/yyyy (4-9 Oct in South/Centre) and m/d/yyyy (12-16 Oct in Littoral); parsed accordingly.
	Weediness (code 2 = 25% weedy) and MC (code 2 = humid) constant across rows.
	Not processed: Rotting_presence: 0/1 flag completely redundant with Rotten_root > 0.
	"

	uri <- "doi:10.25502/h68d-gh32/d"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "PHI-WP1: Bridging Knowledge Gaps and Networks: Plant Health Threat Identification and Characterization",
		design = "Diagnostic field survey across 3 regions of Cameroon; 45 cassava fields, 5 plants sampled per field",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "root_infection;disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "cassava-root-rot-data.csv"]
	r <- read.csv(f, check.names=FALSE, fileEncoding="latin1")

	# October 2022 survey: South/Centre rows use d/m/yyyy (4/10/2022); Littoral rows use m/d/yyyy (10/12/2022)
	parse_date <- function(x) {
		parts <- strsplit(trimws(x), "/", fixed=TRUE)
		vapply(parts, function(z) {
			a <- as.integer(z[1])
			b <- as.integer(z[2])
			y <- z[3]
			if (a == 10L) {
				sprintf("%s-%02d-%02d", y, a, b)
			} else {
				sprintf("%s-%02d-%02d", y, b, a)
			}
		}, character(1))
	}

	adm <- c(South="Sud", Center="Centre", Littoral="Littoral")
	loc <- carobiner::fix_name(trimws(r$Loc), "title")
	variety <- trimws(r$Variety)
	variety[tolower(variety) == "local"] <- "local"
	neccol <- trimws(r$Necrosis_color)
	neccol[!nzchar(neccol)] <- NA_character_
	arts <- r$ARTS_presence == 1L

	d <- data.frame(
		record_id = seq_len(nrow(r)),
		trial_id = paste(loc, r$FieldNo, sep="_"),
		hhid = paste(loc, r$FieldNo, sep="_"),
		field_id = as.character(r$FieldNo),
		plot_id = as.character(r$FieldNo),
		country = "Cameroon",
		adm1 = unname(adm[trimws(r$Region)]),
		location = loc,
		latitude = as.numeric(r$Lat),
		longitude = as.numeric(r$Long),
		elevation = as.numeric(r$Altitude),
		geo_from_source = TRUE,
		date = parse_date(r$Date),
		crop = "cassava",
		variety = variety,
		yield_part = "roots",
		field_area = as.numeric(r$Surf_area),
		crop_age_months = as.integer(r$Field_age),
		plant_number = as.integer(r$Plant_no),
		root_number = as.integer(r$Total_root),
		root_rotten = as.integer(r$Rotten_root),
		root_infection = as.numeric(r$rotting_incidence),
		disease = "cassava root rot",
		disease_severity = as.character(r$Necrosis_severity),
		severity_scale = "1-5",
		bud_necrosis = r$bud_necrosis == 1L,
		necrosis_aerial = r$Necrosis_aerial_part == 1L,
		necrosis_type = trimws(r$Necrosis_type),
		necrosis_color = neccol,
		pest_species = ifelse(!is.na(arts) & arts, "Stictococcus vayssierei", NA_character_),
		arts_present = arts,
		# Dictionary codes constant across all rows: Weediness 2 = 25% weedy, MC 2 = humid
		weed_cover = 25,
		soil_moisture_class = "humid",
		stress = ifelse(!is.na(arts) & arts, "disease;pests", "disease"),
		on_farm = TRUE,
		is_survey = TRUE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
