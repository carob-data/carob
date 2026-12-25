# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_moisture: class of the soil moisture ("dry", "average" or "humid")
# plant_number: number of the sampled plant within the field
# roots_plant: number of storage roots of the plant
# roots_rotten: number of rotten storage roots of the plant
# bud_necrosis: the plant had necrosis of the buds
# shoot_necrosis: the plant had necrosis on parts above the ground
# necrosis_type: type of the root necrosis ("wet", "dry" or "none")
# necrosis_color: color of the root necrosis
# pest_present: the pest was present on the plant

carob_script <- function(path) {

"
Understanding cassava rotting and underlying pathogens across major production regions of Cameroon

Diagnostic and surveillance network established for characterization, monitoring and surveillance of Cassava root rot. The present initiative aims at assessing the situation of cassava rotting and underlying pathogens  in major cassava production regions in Cameroon to inform priority actions.
"

issues <- "
	There is no yield, only the number of (rotten) roots of 5 plants per field.
	The unit of the field size is not given; it is assumed to be m2.
"

notes <- "
	Missing: yield, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, harvest_date
	There is one record per field; the observations of 5 plants per field are in the long table.
	root_infection is the percentage of all roots of the 5 plants that were rotten.
	planting_date is the month of the survey minus the age of the field in months.
	The dates are day/month in the South and Center, and month/day in Littoral.
	ID 69 has 5 rotten roots of 4 roots; the numbers of roots of this plant are NA.
	The size of field 3 goes from 2500 to 2504, and the longitude of field 5 changes at plant 5; the first value was used.
	Weediness and soil moisture have the same value for all fields (25% weed cover, humid).
	Not processed: Rotting_presence and rotting_incidence, which can be computed from the number of roots.
"

	uri <- "doi:10.25502/h68d-gh32/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "PHI-WP1: Bridging Knowledge Gaps and Networks: Plant Health Threat Identification and Characterization",
		design = "survey of 45 cassava fields in 3 regions; 5 plants per field",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "root_infection;disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "cassava-root-rot-data.csv"]
	r <- read.csv(f, fileEncoding="latin1")

	date <- as.Date(r$Date, "%d/%m/%Y")
	i <- r$Region == "Littoral"
	date[i] <- as.Date(r$Date[i], "%m/%d/%Y")

	total <- r$Total_root
	rotten <- r$Rotten_root
	wrong <- rotten > total
	total[wrong] <- NA
	rotten[wrong] <- NA

	# month of planting
	month <- 12 * 2022 + 9 - r$Field_age

	d <- data.frame(
		plot_id = as.character(r$FieldNo),
		country = "Cameroon",
		adm1 = c("South" = "Sud", "Center" = "Centre", "Littoral" = "Littoral")[r$Region],
		location = carobiner::fix_name(trimws(r$Loc), "title"),
		latitude = r$Lat,
		longitude = r$Long,
		elevation = r$Altitude,
		geo_from_source = TRUE,
		date = as.character(date),
		planting_date = sprintf("%d-%02d", month %/% 12, month %% 12 + 1),
		crop = "cassava",
		variety = sub("^Local", "local", trimws(r$Variety)),
		yield_part = "roots",
		field_size = r$Surf_area / 10000,
		weed_cover = 25,
		soil_moisture = "humid",
		stress = "disease",
		on_farm = TRUE,
		is_survey = TRUE
	)
	d <- d[r$Plant_no == 1, ]
	infected <- 100 * tapply(rotten, r$FieldNo, sum, na.rm = TRUE) / tapply(total, r$FieldNo, sum, na.rm = TRUE)
	d$root_infection <- as.vector(infected[d$plot_id])
	d$record_id <- 1:nrow(d)

	base <- data.frame(
		record_id = d$record_id[match(r$FieldNo, d$plot_id)],
		plant_number = r$Plant_no
	)

	type <- tolower(trimws(r$Necrosis_type))
	type[type == "no necrosis"] <- "none"
	color <- tolower(trimws(r$Necrosis_color))
	color[color == ""] <- "none"

	dd <- carobiner::bindr(
		data.frame(base,
			disease = "cassava root rot",
			disease_severity = as.character(r$Necrosis_severity),
			severity_scale = "1-5",
			roots_plant = total,
			roots_rotten = rotten,
			bud_necrosis = r$bud_necrosis == 1,
			shoot_necrosis = r$Necrosis_aerial_part == 1,
			necrosis_type = type,
			necrosis_color = color
		),
		# African root and tuber scale
		data.frame(base, pest_species = "Stictococcus vayssierei", pest_present = r$ARTS_presence == 1)[!is.na(r$ARTS_presence), ]
	)

	carobiner::write_files(path, meta, d, long = dd, issues = issues, notes = notes)
}
