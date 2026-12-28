# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# soil_quality_relative: soil fertility of the trial field, relative to other fields of the farmer
# storm_severity: how severe was the damage from storms and hail?
# frost_severity: how severe was the damage from frost?
# previous_fertilizer_type: fertilizer(s) used in the previous season
# previous_OM_type: organic fertilizer(s) used in the previous season


carob_script <- function(path) {

"
N2Africa demonstration trial

N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project.



The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries.
"

issues <- "
	The fertilizer rates are not in the data. N, P, K are only known where they are zero, and for sympal in Kenya.
	The fertilizer in the treatments '+P', 'Blend', 'Conventional rate' and 'Grain Pulse rate' is not named.
	The names of the varieties V1 to V4 are not given.
	Not clear if the grain, pods and residues were dry when they were weighed.
	The germination classes (1-4) are not explained.
	Most plots of 'SC-Samba' and 'Local' in 8 trials in Tanzania have 0 kg grain. It is not clear if these were harvested.
"

notes <- "
	Each form is one trial on one farm. The number of the form (SN) is used for trial_id, because farm_id is not unique.
	Forms 844, 1886, 2031, 2062 and 2106 have the same yields and dates as 833, 1850, 1948, 2009 and 1944. These are not used.
	Plots 13 to 16 are in columns that start with 'i_'.
	yield = weight / plot area. The area is number of rows * row spacing * width of the harvested plot.
	Weights of 100 kg or more in Ethiopia are in kg/ha. The plots are 100 m2, and the values fit the other yields.
	The cowpea weights of trial 1651 (3300 to 6640) are in g, not in kg.
	The area is NA if the harvested width is less than 2 m, or if there are less than 5 rows. The width was often 0.6 (= row spacing).
	Row and plant spacing were swapped if row spacing was less than 30 and plant spacing at least 40 cm.
	Yields above 6000 (legume seeds), 8000 (cereals) and 8500 kg/ha (pods) were set to NA.
	A yield of 0 is only used if the remarks explain the failure of the crop. Other zeros are NA.
	The 'above-ground biomass' is husks, stover and residue according to the codebook, so it is fwy_residue.
	Residue below 10% of the yield (all of Mozambique and Kenya), above 40000 kg/ha, or zero was set to NA.
	Crop is maize or sorghum for the plots with these as a sole crop. The legume of the trial was used before.
	For intercrops, only the legume was weighed. The other crop is in 'intercrops'.
	inoculated is from the treatment. It is NA if the field was inoculated but the treatments do not name an inoculant.
	The years 1999 and earlier are codes for missing dates. Years that do not fit the weeding date were changed by one.
	Coordinates are rounded to 0.1 degree. Signs were corrected with the country or district.
	Coordinates that are missing, or more than 0.7 degree from the district median, were replaced with the district median.
	NOT PROCESSED
	names of partners; farm_id; soil sample codes; ownership 'other'; severity of 'other' problems
	area and production of the most important crop of the two previous seasons (the crop is not named)
	crops, fertilizers and inoculants of the season before the previous season
	storage and mixing of the inoculant; observations; germination classes
	crop 2 of seven farms in Nigeria (the crop is not named)
"

	uri <- "doi:10.25502/vhf4-rn77"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; ICRAF; WUR",
		publication = NA,
		project = "N2Africa",
		design = NA,
		data_type = "on-farm experiment",
		treatment_vars = "fertilizer_type;inoculated;variety;OM_used;plant_spacing;insecticide_used",
		response_vars = "yield",
		carob_contributor = "Mitchelle Njukuya",
		carob_date = "2026-09-01",
		carob_completion = 90,
		carob_effort = 9,
		carob_LLM = "Claude Opus 5.6"
	)

	f1 <- ff[basename(ff) == "data_table.csv"]
	r1 <- read.csv(f1, na.strings = c("", "NA"))
	# this column has a different name for plot 3
	names(r1)[names(r1) == "number_of_rows_crop_1_plot__nr"] <- "number_of_rows_crop_1_plot_3_nr"

### plots
	d1 <- lapply(1:16, \(p) {
		if (p < 13) {
			v <- paste0(c("row_spacing", "plant_spacing", "no_plants_hole", "width_of_harvested_plot", "number_of_rows",
				"grain_weight", "pod_weight_groundnut", "above_ground_biomass_weight"),
				"_crop_1_plot_", p, c("_cm", "_cm", "_nr", "_m", "_nr", "_kg", "_kg", "_kg"))
		} else {
			v <- paste0("i_", c("8_4", "8_5", "8_6", "8_1", "8_3", "9_1", "9_2", "9_3"), "_", p, "_1_0")
		}
		x <- r1[, v]
		names(x) <- c("row_spacing", "plant_spacing", "plants_hole", "width", "nrows", "grain", "pod", "residue")
		x$germination <- if (p < 13) r1[[paste0("germination_crop_1_treatment_", p)]] else r1[[paste0("i_6_0_", p, "_1_0")]]
		data.frame(trial_id = as.character(r1$SN), plot_id = as.character(p), treatment = r1[[paste0("treatment", p)]], x)
	})
	d1 <- do.call(rbind, d1)
	d1 <- d1[!is.na(d1$treatment) | (rowSums(!is.na(d1[, 4:12])) > 0), ]
	d1$germination <- NULL
	d1$treatment <- trimws(gsub(" +", " ", d1$treatment))
	d1$treatment[d1$treatment == "#NAME?"] <- NA

### farms
	d2 <- data.frame(
		trial_id = as.character(r1$SN),
		hhid = as.character(r1$SN),
		country = carobiner::fix_name(r1$country, "title"),
		district = trimws(r1$lga_district_woreda),
		location = carobiner::fix_name(r1$sector_ward, "title"),
		date = as.character(as.Date(r1$date_hhsurvey_1_date, "%m/%d/%Y")),
		farmer_gender = c(m = "male", f = "female")[r1$gender_of_farmer],
		legume = c(soya_bean = "soybean", cowpea = "cowpea", groundnut = "groundnut", bush_bean = "common bean",
			climbing_bean = "common bean", chickpea = "chickpea", faba_bean = "faba bean",
			pigeon_pea = "pigeon pea")[r1$legume_planted_in_the_n2africa_trial],
		field_inoculated = c(y = TRUE, n = FALSE)[r1$inoculation_n2africa_field],
		land_ownedby = c(family_land = "family", hired_land = "rented", other_communal_land = "community",
			school_land = "school", church_land = "church")[r1$ownership_field],
		soil_quality = r1$farmer_perception_fertility_n2africa_field,
		soil_quality_relative = r1$relative_fertility_n2africa_field,
		soil_drainage = c(good = "well drained", moderate = "moderately well drained", poor = "poorly drained")[r1$drainage_field],
		land_form = c(flat = "flat", moderate = "moderate slope", steep = "steep slope")[r1$slope_of_the_field],
		drought_stress = r1$severity_drought,
		waterlogging_severity = r1$severity_water_logging,
		storm_severity = r1$severity_storm_hail,
		frost_severity = r1$severity_frost,
		pest_severity = r1$severity_pests,
		weed_severity = r1$severity_weeds,
		disease_severity = r1$severity_disease,
		disease = r1$type_of_disease,
		pest_species = r1$type_of_pest,
		weed_species = tolower(r1$type_of_weeds)
	)

	for (v in grep("_severity$|drought_stress", names(d2), value = TRUE)) {
		d2[[v]][which(d2[[v]] == "unknown_pro")] <- NA
		d2[[v]][which(d2[[v]] == "absent")] <- "none"
	}
	d2$weed_species[grep("^(none|nil|no|n/a|#name.*|not known|unknown)$", trimws(d2$weed_species))] <- NA
	d2$weed_species <- gsub(" *(,|;|/| and ) *", ";", trimws(d2$weed_species))
	# correct the spelling and use the accepted names
	weed_names <- c(
		"asprilla africana" = "Aspilia africana", "back jack" = "Bidens pilosa", "bidden pilosa" = "Bidens pilosa",
		"bidens pilosa" = "Bidens pilosa", "black hack" = "Bidens pilosa", "black jack" = "Bidens pilosa", "black jack." = "Bidens pilosa",
		"black jar" = "Bidens pilosa", "blackjack" = "Bidens pilosa", "broad leaf" = "broadleaf", "broad leaf weeds" = "broadleaf",
		"broad leave weeds" = "broadleaf", "broad leaved" = "broadleaf", "broad leaved weeds" = "broadleaf", "broad leaves" = "broadleaf",
		"broad leaves weeds" = "broadleaf", "broad-leaved weeds" = "broadleaf", "broadleaved" = "broadleaf", "broadleaves" = "broadleaf",
		"broard leaved" = "broadleaf", "comelina  species" = "Commelina sp.", "comelina  spp" = "Commelina sp.", "comelina sp" = "Commelina sp.",
		"commelina bengalensis" = "Commelina benghalensis", "commelina benghalensis" = "Commelina benghalensis",
		"commelina benghalisis" = "Commelina benghalensis", "commelina spp" = "Commelina sp.", "commelina spp." = "Commelina sp.",
		"cynodon dactylon" = "Cynodon dactylon", "cyperus spp" = "Cyperus sp.", "digitalia scalarum" = "Digitaria scalarum",
		"digitalia spp" = "Digitaria sp.", "galinsoga parviflora" = "Galinsoga parviflora", "galinsoga purviflora" = "Galinsoga parviflora",
		"ganlinsoga paviflora" = "Galinsoga parviflora", "goat weed" = "Ageratum conyzoides", "goat weeds" = "Ageratum conyzoides",
		"goats weeds" = "Ageratum conyzoides", "grass weed" = "grass", "grass weeds" = "grass", "grasses" = "grass", "grassy weeds" = "grass",
		"guizotia spp" = "Guizotia sp.", "imperative cylindrica" = "Imperata cylindrica", "impetata cylindrica" = "Imperata cylindrica",
		"lantana camara" = "Lantana camara", "macdonald" = "Galinsoga parviflora", "macdonald eye" = "Galinsoga parviflora",
		"macdonald weed" = "Galinsoga parviflora", "macdonald's eye" = "Galinsoga parviflora", "macdonald's weed" = "Galinsoga parviflora",
		"macdonald's weed." = "Galinsoga parviflora", "machdonalds weed" = "Galinsoga parviflora", "mackdonald weed" = "Galinsoga parviflora",
		"mcdonald eye" = "Galinsoga parviflora", "mcdonald weed" = "Galinsoga parviflora", "mcdonald weeds" = "Galinsoga parviflora",
		"nicandra spp" = "Nicandra sp.", "oxalis latifolia" = "Oxalis latifolia", "penisetum purpureum" = "Pennisetum purpureum",
		"pidens pilosa" = "Bidens pilosa", "sedges" = "sedge", "sida acuta" = "Sida acuta", "side acute" = "Sida acuta",
		"tridal procumbens" = "Tridax procumbens", "tridax procumbens" = "Tridax procumbens"
	)
	i <- !is.na(d2$weed_species)
	d2$weed_species[i] <- sapply(strsplit(d2$weed_species[i], ";"), function(w) {
		j <- w %in% names(weed_names)
		w[j] <- weed_names[w[j]]
		paste(unique(w), collapse=";")
	})

	# fix disease names to match terminag values_disease.csv
	clean_dis <- function(x) {
		x <- gsub("([a-z])([A-Z])", "\\1 \\2", x)          # split run-together words (spotBacterial)
		x <- tolower(x)
		x <- gsub("\\s+", " ", x)
		x <- gsub("\\bbr?ights?\\b", "blight", x)           # bright / bight -> blight
		x <- gsub("lateb[rl]ights?", "late blight", x)
		x <- gsub("early and late blights?", "early blight, late blight", x)
		x <- gsub("late and early blights?", "late blight, early blight", x)
		x <- gsub("sport", "spot", x)
		x <- gsub("lesf", "leaf", x)
		x <- gsub("bacter(ia|ial|ail)\\b", "bacterial", x)
		x <- gsub("willt", "wilt", x)
		x <- gsub("\\broo?t ?roo?ts?\\b", "root rot", x)      # rootroot, rot rot, rootrot
		x <- gsub("dry root(?! rot)", "dry root rot", x, perl = TRUE)
		x <- gsub("\\brott\\b", "rot", x)
		x <- gsub("checolate", "chocolate", x)
		x <- gsub("milder\\b", "mildew", x)
		x <- gsub("hallow", "halo", x)
		x
	}

	# order -> specific terms first, generic ones (rust, leaf spot, blight, wilt) last
	# anything not matched (nil, none, not known, #NAME?, pests, weeds, vague symptoms) -> dropped

	dis_pat <- c(
		"angular leaf spot"        = "angular ?leaf ?(spot|blight)|\\bals\\b",
		"common bacterial blight"  = "common (bacterial |bean )?blight|\\bcbb\\b|ubacterial blight|bean (bacterial )?blight",
		"halo blight"              = "halo blight",
		"ashy stem blight"         = "ashy stem blight|dry root rot",
		"web blight"               = "web blight|\\bwebs\\b",
		"potato late blight"       = "late blight",
		"early blight"             = "early blight",
		"bean common mosaic virus" = "(bean )?common (bean )?mosaic( virus)?|bean mosaic",
		"bean yellow mosaic virus" = "(bean )?yellow mosaic( virus)?",
		"bacterial brown spot"     = "bacterial brown spot",
		"alternaria leaf spot"     = "alternaria leaf spot",
		"floury leaf spot"         = "floury leaf spot",
		"faba bean gall"           = "faba ?bean gall",
		"chocolate spot"           = "chocolate ?spot",
		"anthracnose"              = "\\b(an|a|n)[ty]?h?r[ao]c[ao]?n[ao]?s?e?\\b",
		"ascochyta blight"         = "\\ban?sc[a-z]*ta( blight| leaf and pod spot)?\\b|anscocaitus",
		"bacterial wilt"           = "(common )?bacterial wilt",
		"bacterial blight"         = "bacterial blight",
		"groundnut rosette virus"  = "(groundnut )?rosette",
		"maize streak virus"       = "maize streak",
		"sorghum streak"           = "sorghum streak",
		"sorghum smut"             = "sorghum sm[au]r?t",
		"cercospora leaf spot"     = "cercospora leaf (smut|spot)",
		"downy mildew"             = "downy mildew",
		"powdery mildew"           = "powdery mildew",
		"bean rust"                = "bean rust",
		"common rust"              = "common rust",
		"leaf rust"                = "leaf rust",
		"rust"                     = "\\brusty?\\b",
		"stem rot"                 = "stem rot",
		"pod rot"                  = "pod rot",
		"damping off"              = "damping off",
		"root rot"                 = "root rots?",
		"witches broom"            = "bruch broom",
		"leaf spot"                = "leaf ?spots?",
		"blight"                   = "\\bblights?\\b",
		"wilt"                     = "\\bwilt(ing|ed)?\\b",
		"fungal disease"           = "\\bfungal( des?eases?| diseases?)?\\b",
		"virus"                    = "\\bvirus\\b"
	)

	# standardize free-text disease entries to semicolon-separated terminag names
	fix_dis <- function(x) {
		s <- clean_dis(x)
		sapply(s, function(v) {
			if (is.na(v)) return(NA_character_)
			out <- character(0)
			for (i in seq_along(dis_pat)) {
				if (grepl(dis_pat[i], v, perl = TRUE)) {
					out <- c(out, names(dis_pat)[i])
					v <- gsub(dis_pat[i], " ", v, perl = TRUE)
				}
			}
			out <- unique(out)
			if (length(out) == 0) NA_character_ else paste(out, collapse = ";")
		}, USE.NAMES = FALSE)
	}

	has_rkn <- grepl("root ?knot ?nematode", d2$disease, ignore.case = TRUE)
	d2$disease <- fix_dis(d2$disease)

	# standardize free-text pest entries to semicolon-separated terminag values_pest.csv names
	pest_pat <- c(
		"Spodoptera frugiperda" = "fall ?army ?worms?",
		"Helicoverpa armigera"  = "(african|american) ?b[ao]ll ?worms?|american caterpillar",
		"Ootheca mutabilis"     = "(o|de)th(a|eca|aca|ica)( mutabilis)?|bean ?(leaf ?)?bea?tt?les?|foliage ?bea?tt?les?",
		"bean fly"              = "bean ?fl(y|ies)|bean ?stem ?magg?ots?|\\bbsm\\b|stem ?magg?ots?|black ?fl(y|ies)",
		"pod borer"             = "pod ?borers?|spotted cow ?pea borer|bean ?borer",
		"pod sucker"            = "pods? ?suckers?|r[ei]ptortus( giant corriburg)?",
		"blister beetle"        = "blister ?(be|le)tt?les?|flower ?bea?tt?les?|flower ?bugs?",
		"pentatomid bug"        = "(green )?stink(ing)? ?b[eu]r?g(ess|s)?|(green )?sting ?b[aeu]r?g(ess|s)?",
		"jassid"                = "leaf ?hoppers?",
		"leaf folder"           = "leaf ?fl?o[ld]d?ers?",
		"leaf roller"           = "l(ea|i)fe? ?roll(ers?)?",
		"leafminer"             = "leaf ?miners?",
		"leaf beetle"           = "leaf ?bea?tt?les?",
		"stem borer"            = "stem ?borers?",
		"borer"                 = "leaf ?borer|\\bborers?\\b",
		"armyworm"              = "army ?worms?",
		"cutworm"               = "cut ?w[ao]rms?",
		"webworm"               = "w(eb|ave) ?w[ao]rms?",
		"bollworm"              = "b[ao]ll ?w[ao]rms?",
		"mealybug"              = "mealy? ?bugs?",
		"whitefly"              = "white ?fl(y|ies)",
		"spider mite"           = "red ?spider",
		"mites"                 = "\\bmites?\\b",
		"aphid"                 = "(ground ?[nb]ut |bean |black bean )?(a|hy)p[hl]?u?ids?|alphini",
		"thrips"                = "\\bthrips?\\b",
		"scale insect"          = "\\bscales?\\b",
		"grasshopper"           = "(variegated )?grass ?hopp+ers?",
		"locust"                = "\\blocusts?\\b",
		"cricket"               = "\\bcrickets?\\b",
		"termites"              = "\\btermites?\\b",
		"weevil"                = "(ball)?we+v?[ei]ls?",
		"beetle"                = "lady ?bird( bea?tt?les?)?|coleoptera|be+tt?les?|beeter|betley",
		"caterpillar"           = "car?t[ae]r?pi[la]+r?s?|leaf ?(eaters?|feeder worms?)|grass ?worm|glow ?worms?|\\bworms?\\b",
		"millipede"             = "\\bmillipedes?\\b",
		"ant"                   = "\\b(black |blank )?h?ants?\\b",
		"nematode"              = "\\bee?ll? ?worms?\\b",
		"mole rat"              = "\\bmole ?rats?\\b|\\bmoules?\\b|\\bmoles?\\b",
		"rats"                  = "\\brats?\\b",
		"squirrel"              = "\\bsquirr?els?\\b",
		"rodents"               = "\\brodents?\\b",
		"birds"                 = "\\b(weaver |wild )?(birds?|doves?)\\b",
		"rabbit"                = "\\brabb?its?\\b",
		"monkey"                = "\\bmonkeys?\\b",
		"livestock"             = "\\b(fulani cattle|goats?|ram|tuckeys?|duck|stray animals|stretch animals|domestic animal|animals)\\b",
		"insect"                = "(chewing |suckling )?insects?|\\bflies\\b|blue bugs"
	)

	fix_pest <- function(x) {
		s <- gsub("([a-z])([A-Z])", "\\1 \\2", x)
		s <- tolower(s)
		s <- gsub("\\s+", " ", s)
		sapply(s, function(v) {
			if (is.na(v)) return(NA_character_)
			out <- character(0)
			for (i in seq_along(pest_pat)) {
				if (grepl(pest_pat[i], v, perl = TRUE)) {
					out <- c(out, names(pest_pat)[i])
					v <- gsub(pest_pat[i], " ", v, perl = TRUE)
				}
			}
			out <- unique(out)
			if (length(out) == 0) NA_character_ else paste(out, collapse = ";")
		}, USE.NAMES = FALSE)
	}

	d2$pest_species <- fix_pest(d2$pest_species)
	# Preserve root-knot nematodes recorded in raw type_of_disease
	d2$pest_species[has_rkn] <- ifelse(is.na(d2$pest_species[has_rkn]), "Meloidogyne",
																		paste(d2$pest_species[has_rkn], "Meloidogyne", sep = ";"))

### location
	i <- which(is.na(d2$district) | d2$district == "other")
	d2$district[i] <- trimws(r1$other_lga_district_woreda[i])
	d2$district <- carobiner::fix_name(d2$district, "title")
	d2$district <- carobiner::replace_values(d2$district,
		c("Zango Kataf", "Illu Gelan", "Tiroafeta", "Gobu Sayo", "Bungoma  Central", "Epdra Saboba", "Kubau Anchau",
			"Kura Local Government Damau District", "Iringa Municipal", "Iringa Rural", "Dodoma Municipal"),
		c("Zangon Kataf", "Ilu Gelan", "Tiro Afeta", "Gobu Seyo", "Bungoma Central", "Saboba", "Kubau",
			"Kubau", "Iringa", "Iringa", "Dodoma"), must_have = FALSE)
	# districts are GADM level 1 in Uganda, 3 in Ethiopia, and 2 in the other countries
	d2$adm1 <- ifelse(d2$country == "Uganda", d2$district, NA)
	d2$adm2 <- ifelse(d2$country %in% c("Uganda", "Ethiopia"), NA, d2$district)
	d2$adm3 <- ifelse(d2$country == "Ethiopia", d2$district, NA)

	# measured with the device, or else entered by hand
	dev <- !is.na(r1$gps_field_device_latitude_decimal_degrees)
	d2$latitude <- ifelse(dev, r1$gps_field_device_latitude_decimal_degrees, r1$gps_latitude_field_decimal_degrees)
	d2$longitude <- ifelse(dev, r1$gps_field_device_longitude_decimal_degrees, r1$gps_longitude_field_decimal_degrees)
	d2$elevation <- ifelse(dev, r1$gps_field_device_altitude_m, r1$gps_altitude_field_m)
	d2$elevation[which(d2$elevation <= 0 | d2$elevation > 3500)] <- NA

	south <- d2$country %in% c("Tanzania", "Mozambique", "Malawi") | d2$district %in% c("Kabale", "Kanungu", "Kisoro", "Rakai")
	d2$latitude <- ifelse(south, -1, 1) * abs(d2$latitude)
	# Kenya has farms on both sides of the equator
	i <- which(d2$district == "Bondo")
	d2$latitude[i] <- -abs(d2$latitude[i])
	d2$longitude <- abs(d2$longitude)
	i <- which(d2$country == "Ghana" & !(d2$district %in% c("Chereponi", "Saboba", "Yendi")))
	d2$longitude[i] <- -d2$longitude[i]

	xy <- aggregate(cbind(lat = latitude, lon = longitude) ~ country + district, d2, median)
	i <- match(paste(d2$country, d2$district), paste(xy$country, xy$district))
	replace <- is.na(d2$latitude) | is.na(d2$longitude) |
		(abs(d2$latitude - xy$lat[i]) > 0.7) | (abs(d2$longitude - xy$lon[i]) > 0.7)
	replace[is.na(replace)] <- FALSE
	d2$geo_from_source <- !replace
	# 0.1 degree is about 11 km
	d2$geo_uncertainty <- 8000
	d2$geo_source <- NA
	d2$latitude[replace] <- xy$lat[i][replace]
	d2$longitude[replace] <- xy$lon[i][replace]
	d2$geo_uncertainty[replace] <- 25000
	d2$geo_source[replace] <- "median of the other farms in the district"

	# districts without coordinates
	geo <- data.frame(matrix(c(
		"Bungoma Central", 0.564, 34.561, "GeoNames, Bungoma",
		"Matayos", 0.35, 34.17, "LLM memory",
		"Dedza", -14.378, 34.333, "GeoNames, Dedza",
		"Rapale", -15.0, 39.1, "LLM memory",
		"Dabat-Debark", 13.07, 37.83, "GeoNames, between Dabat and Debark",
		"Dembia", 12.45, 37.35, "LLM memory",
		"Gonder Zuria", 12.6, 37.467, "GeoNames, Gonder",
		"Saboba", 9.70, 0.32, "LLM memory",
		"Karaga", 9.92, -0.43, "LLM memory",
		"Kumbungu", 9.56, -0.95, "LLM memory",
		"Kwaya Bura", 10.5397, 12.1269, "GeoNames, Kwaya Bura",
		"Kwaya Kusar", 10.503, 11.843, "GeoNames, Kwaya Kusar",
		"Biu", 10.613, 12.195, "GeoNames, Biu",
		"Gaya", 11.861, 9.003, "GeoNames, Gaya",
		"Giwa", 11.316, 7.45, "GeoNames, Giwa",
		"Igabi", 10.806, 7.714, "GeoNames, Igabi",
		"Kauru", 10.576, 8.151, "GeoNames, Kauru",
		"Makarfi", 11.377, 7.881, "GeoNames, Makarfi",
		"Mariga", 10.834, 5.827, "GeoNames, Bangi",
		"Mokwa", 9.295, 5.054, "GeoNames, Mokwa",
		"Soba", 10.981, 8.057, "GeoNames, Soba",
		"Dodoma", -6.172, 35.739, "GeoNames, Dodoma",
		"Iringa", -7.767, 35.7, "GeoNames, Iringa",
		"Kilolo", -8.0, 35.85, "LLM memory",
		"Manyoni", -5.75, 34.833, "GeoNames, Manyoni",
		"Mbeya", -8.9, 33.45, "GeoNames, Mbeya",
		"Arua", 3.02, 30.911, "GeoNames, Arua",
		"Maracha", 3.27, 30.955, "GeoNames, Maracha"
	), ncol = 4, byrow = TRUE))
	names(geo) <- c("district", "latitude", "longitude", "geo_source")
	i <- match(d2$district, geo$district)
	j <- which(is.na(d2$latitude) & !is.na(i))
	d2$latitude[j] <- as.numeric(geo$latitude[i[j]])
	d2$longitude[j] <- as.numeric(geo$longitude[i[j]])
	d2$geo_source[j] <- geo$geo_source[i[j]]
	i <- is.na(d2$latitude)
	d2$geo_from_source[i] <- NA
	d2$geo_uncertainty[i] <- NA
	d2$geo_source[i] <- NA

### dates
	fix_date <- function(x) {
		x <- as.Date(carobiner::eng_months_to_nr(x), "%d-%m-%y")
		x[which(x < as.Date("2012-01-01") | x > as.Date("2019-12-31"))] <- NA
		x
	}
	add_year <- function(x, n) {
		as.Date(ifelse(is.na(x), NA, paste0(as.integer(format(x, "%Y")) + n, format(x, "-%m-%d"))))
	}
	plant <- fix_date(r1$date_of_planting_whole_n2africa_field_date)
	harv <- fix_date(r1$date_of_final_harvest_whole_n2a_field_date)
	w1 <- fix_date(r1$date_of_1st_weeding_whole_n2africa_field__date)
	w2 <- fix_date(r1$date_of_2nd_weeding_whole_n2africa_field_date)
	w3 <- fix_date(r1$date_of_3d_weeding_whole_n2africa_field_date)

	plant_ok <- !is.na(w1) & !is.na(plant) & (w1 - plant) >= 0 & (w1 - plant) <= 90
	harv_ok <- !is.na(w1) & !is.na(harv) & (harv - w1) >= 20 & (harv - w1) <= 210
	for (n in c(-1, 1)) {
		bad <- !is.na(plant) & !is.na(harv) & ((harv - plant) < 45 | (harv - plant) > 300)
		h <- add_year(harv, n)
		i <- which(bad & plant_ok & (h - plant) >= 60 & (h - plant) <= 240)
		harv[i] <- h[i]
		p <- add_year(plant, n)
		i <- which(bad & harv_ok & !plant_ok & (harv - p) >= 60 & (harv - p) <= 240 & (w1 - p) >= 0 & (w1 - p) <= 90)
		plant[i] <- p[i]
	}
	bad <- !is.na(plant) & !is.na(harv) & ((harv - plant) < 45 | (harv - plant) > 300)
	plant[bad & harv_ok & !plant_ok] <- NA
	harv[bad & !(harv_ok & !plant_ok)] <- NA
	d2$planting_date <- as.character(plant)
	d2$harvest_date <- as.character(harv)
	# a weeding date before planting or after harvest is an error
	w <- data.frame(w1, w2, w3)
	for (i in 1:3) {
		w[which(w[[i]] < plant | w[[i]] > harv | (w[[i]] - plant) > 200), i] <- NA
		w[[i]] <- as.character(w[[i]])
	}
	d2$weeding_dates <- apply(w, 1, \(x) paste(sort(unique(x[!is.na(x)])), collapse = ";"))
	d2$weeding_dates[d2$weeding_dates == ""] <- NA

### previous season
	prev <- paste(ifelse(is.na(r1$crop_1_previous_season), "", r1$crop_1_previous_season),
			ifelse(is.na(r1$other_crops_previous_season), "", r1$other_crops_previous_season))
	from <- c("pigeon_pea", "soyabean", "sweet_potato", "irish_potato", "bush_bean", "climbing_bean", "green_gram",
			"bambara_bean", "faba_bean", "vegetables", "fallow", "ensete")
	to <- c("pigeon pea", "soybean", "sweetpotato", "potato", "common bean", "common bean", "mung bean",
			"bambara groundnut", "faba bean", "vegetable", "none", "enset")
	d2$previous_crop <- sapply(strsplit(trimws(prev), " +"), \(x) {
		i <- match(x, from)
		x[!is.na(i)] <- to[i[!is.na(i)]]
		x <- unique(x[!(x %in% c("other", ""))])
		# fallow is only used if there was no crop
		if (length(x) > 1) x <- x[x != "none"]
		if (length(x) == 0) NA else paste(x, collapse = ";")
	})
	x <- gsub("None", "none", r1$type_of_mineral_fertilizer_previous_season)
	x <- gsub("other", "unknown", gsub("Urea", "urea", gsub(" none$", "", x)))
	d2$previous_fertilizer_type <- gsub(" ", ";", x)
	x <- gsub(" none$", "", r1$type_of_organic_fertilizer_previous_season)
	x <- gsub("other", "unknown", gsub("crop_residues", "crop residue", gsub("farmyard_manure", "farmyard manure", x)))
	d2$previous_OM_type <- gsub(";residue", " residue", gsub(";manure", " manure", gsub(" ", ";", x)))

	d2$failed <- grepl("destroy|affected|flood|damage|empty pods|removed|goats|no rains|root rot|drought|non responsive",
		r1$observations_during_after_harvest, ignore.case = TRUE)

	d <- merge(d1, d2, by = "trial_id", all.x = TRUE)
	# entered twice
	d <- d[!(d$trial_id %in% c("844", "1886", "2031", "2062", "2106")), ]
	d <- d[order(as.integer(d$trial_id), as.integer(d$plot_id)), ]

### treatments
	trt <- d$treatment
	# this is a soybean variety
	d$legume[grep("^Afayak", trt)] <- "soybean"
	d$crop <- d$legume
	d$crop[grep("^(maize|sole improved maize|TZE99EVDT|EVDT 99)", trt, ignore.case = TRUE)] <- "maize"
	d$crop[grep("^sorghum", trt, ignore.case = TRUE)] <- "sorghum"
	d$intercrops <- NA_character_
	d$intercrops[grep("^maize ?\\+|intercrop.*maize|\\+ EVDT 99|\\+ Improved Maize", trt)] <- "maize"
	d$intercrops[grep("^sorghum ?\\+", trt)] <- "sorghum"
	i <- !is.na(d$intercrops)
	d$crop[i] <- d$legume[i]
	d$intercropped <- i

	# variety: pattern, name
	vars <- matrix(c(
		"ACOS Dube", "ACOS Dube", "Afayak", "Afayak", "Apagba+la", "Apagbaala", "Arerti", "Arerti", "Att?awa", "Atawa",
		"Belesa", "Belesa-95", "Cheupe", "Cheupe", "Chinn?ese", "Chinese", "Clark 63K", "Clark 63K", "Degaga", "Degaga",
		"Dhidhessa", "Dhidhessa", "Flat white", "Flat white", "Habru", "Habru", "JESCA", "Jesca", "Jenguma", "Jenguma",
		"Kabwese", "Kabwesere", "Kasidi", "Kasidi", "Katuna", "Katuna", "Keta", "Keta", "Kibumbuli", "Kibumbuli",
		"Kabonge red", "Kabonge red", "Kirkhouse", "Kirkhouse", "LN 8E", "LN 8E", "Lyamung[ou] 90", "Lyamungo 90",
		"MAC 44", "MAC 44", "MakSoy ?2N", "Maksoy 2N", "MakSoy 3N", "Maksoy 3N", "MakSoy 4N", "Maksoy 4N", "MakSoy 5N", "Maksoy 5N",
		"Makwacha", "Makwacha", "Mkemwema", "Mkemwema", "Mnanje", "Mnanje", "Moti,", "Moti",
		"NARO Bean 1,", "NAROBEAN 1", "NARO Bean 15", "NAROBEAN 15", "NARO Bean 4,", "NAROBEAN 4",
		"NARO Bean 4C", "NAROBEAN 4C", "NARO Bean 5C", "NAROBEAN 5C",
		"Nabe 10", "NABE 10C", "Nabe 12 ?C", "NABE 12C", "Nabe 26 ?C", "NABE 26C", "Nambale", "Nambale", "Nasir", "Nasir",
		"Njano Uyole|Uyole njano", "Njano Uyole", "Iron enriched \\(Nyira|Nyiramuhondo", "Nyiramuhondo",
		"Padituya", "Padituya", "Pendo", "Pendo", "ROBA 1", "Roba-1", "RWR 2154", "RWR 2154", "RWR 2245", "RWR 2245",
		"Raha ?1", "Raha 1", "Red beauty", "Red beauty", "SAMNUT 22", "SAMNUT 22", "SAMNUT 23", "SAMNUT 23",
		"SAMNUT 24", "SAMNUT 24", "SAMNUT 25", "SAMNUT 25", "SC-Safari", "SC Safari", "SC-Samba", "SC Samba",
		"SC-Semeki", "SC Semeki", "SC-Spike", "SC Spike", "Squire", "SC Squire", "Selian 06", "Selian 06",
		"Serenut 11T", "Serenut 11T", "Serenut 14", "Serenut 14R", "Serenut 5", "Serenut 5R", "Shallo", "Shallo",
		"Songotura", "Songotra", "Soungp[ou]+ng|Sungpungu", "Suong-Pungun", "Tikolore", "Tikolore", "Tumaini", "Tumaini",
		"TGX ?1448-2E", "TGx 1448-2E", "TGX ?1835 ?- ?10E", "TGx 1835-10E", "TGX ?1904-6F", "TGx 1904-6F",
		"TGX ?1951 ?-3F", "TGx 1951-3F", "TGX ?1955-4F", "TGx 1955-4F",
		"UY Soya 2|Uyole soya 2", "Uyole Soya 2", "UY soya 3", "Uyole Soya 3", "UY soya 4", "Uyole Soya 4",
		"Vuli 2", "Vuli 2", "Vuli A?R1", "Vuli AR1", "Wang ?- ?Kae", "Wang-Kae", "Wolki", "Wolki", "Zaayera", "Zaayura",
		"IT89KD-288", "IT89KD-288", "IT98K-?D?-?288", "IT89KD-288", "IT99K 573-1-1|\\+IT573-1-1", "IT99K-573-1-1",
		"IT99K-573-2-1", "IT99K-573-2-1", "UAM 1046-6-1", "UAM 1046-6-1"
	), ncol = 2, byrow = TRUE)
	d$variety <- NA_character_
	for (i in seq_len(nrow(vars))) {
		d$variety[grep(vars[i, 1], trt, ignore.case = TRUE)] <- vars[i, 2]
	}
	# cereals
	j <- d$crop %in% c("maize", "sorghum")
	d$variety[j] <- NA
	for (v in c("DH 04", "DK 8031", "PAN 67", "SC 513", "SC 719")) {
		d$variety[j & grepl(v, trt)] <- v
	}
	d$variety[j & grepl("EVDT", trt)] <- "2009 TZE-EVDT STR"
	d$variety[j & grepl("99EVDT|EVDT 99", trt)] <- "TZE 99 EVDT-STR-W"

	d$variety_type <- NA_character_
	d$variety_type[grep("^local|farmer'?s'? (var|seed)|farmers'? var|farmer var|farmer_s|\\(local\\)|kabale", trt, ignore.case = TRUE)] <- "local"
	d$variety_type[grep("^(sole )?improved", trt, ignore.case = TRUE)] <- "improved"

	# inoculant
	inoc <- "inocul|biofix|legumefix|nodumax|kin[yi]+zobium|kinybium|\\+ ?LF|\\+ ?NM|\\+ ?I\\b|, ?I\\b|P ?\\+ ?I\\b|\\bI \\+ P"
	no <- "minus inocul|- ?LF|- ?NM|-I\\b|- ?P -I"
	d$inoculated <- grepl(inoc, trt, ignore.case = TRUE) & !grepl(no, trt, ignore.case = TRUE)
	any_inoc <- d$trial_id %in% d$trial_id[d$inoculated]
	# the form says that the field was inoculated, but not which plots
	i <- !any_inoc & (is.na(d$field_inoculated) | d$field_inoculated)
	d$inoculated[i] <- NA
	d$inoculated[is.na(trt)] <- NA
	d$inoculant <- NA_character_
	d$inoculant[grep("biofix *\\(mayer|^biofix|plu[sd] biofix|biofix and", trt, ignore.case = TRUE)] <- "Biofix"
	d$inoculant[grep("makb+iofix", trt, ignore.case = TRUE)] <- "MakBiofixer"
	d$inoculant[grep("legumefix|\\+ ?LF", trt, ignore.case = TRUE)] <- "Legumefix"
	d$inoculant[grep("nodumax|\\+ ?NM", trt, ignore.case = TRUE)] <- "Nodumax"
	d$inoculant[grep("kin[yi]+zobium|kinybium", trt, ignore.case = TRUE)] <- "Kinyzobium"

	# fertilizer
	fert <- matrix(c(
		"\\bTSP", "TSP", "\\bSSP", "SSP", "\\bDAP", "DAP", "NPK", "NPK", "\\bPK\\b|MKP", "PK", "sympa|symps", "sympal",
		"plus 2.0 sympal", "sympal", "Minjingu", "Minjingu", "Gypsum", "gypsum", "\\bLime", "lime", "\\bUREA", "urea",
		"\\+ ?N\\b(?!\\+P)(?! *\\+ ?P)(?!M)", "unknown",
		"\\+ ?P\\b(?! ?\\+ ?K)|, ?P\\b|\\bP only|\\+ ?P application|\\+ P,|I ?\\+ ?P\\b", "unknown",
		"blend|conventional rate|grain pulse", "unknown"
	), ncol = 2, byrow = TRUE)
	ftype <- rep("", nrow(d))
	for (i in seq_len(nrow(fert))) {
		j <- grepl(fert[i, 1], trt, ignore.case = TRUE, perl = TRUE) & !grepl(fert[i, 2], ftype)
		ftype[j] <- paste0(ftype[j], ifelse(ftype[j] == "", "", ";"), fert[i, 2])
	}
	ftype <- gsub("(DAP|NPK);unknown", "\\1", ftype)
	ftype[grep("MKP", trt)] <- "MKP"
	ftype[grep("\\+N\\+P\\+K", trt)] <- "NPK"
	ftype[grep("PK\\+ ?FYM", trt)] <- "PK"
	ftype[grep("\\+NPK ?\\+ ?N", trt)] <- paste0(ftype[grep("\\+NPK ?\\+ ?N", trt)], ";unknown")
	ftype <- gsub("^PK$", "unknown", gsub("NPK;PK", "NPK", ftype))
	# TSP or another fertilizer is named for other plots of the trial, or the fertilizer is explicitly absent
	none <- "control|no fert|no input|^check$|- ?P\\b|I only|I-P|biofix alone|^inoculated$|, I$|inoculant?$|manure *(,|$)|FYM$|aflasafe|insecticide$"
	none <- paste0(none, "|\\+ ?I$|inoculant *(\\(|, sole)|biofix and sc squire$|minus inoc|^(chinese|farmer's seed|samnut 2[23]|afayak|soungpoung)$|plus biofix$|makbiofixer$|kin[yi]+zobium$|kinybium$|biofix ?\\(mayer\\)$|\\+ ?(LF|NM) -P")
	ftype[ftype == "" & grepl(none, trt, ignore.case = TRUE)] <- "none"
	ftype[ftype == "" | is.na(trt)] <- NA
	ftype[grep("farmer'?s'? practice", trt, ignore.case = TRUE)] <- NA
	d$fertilizer_type <- ftype

	d$N_fertilizer <- d$P_fertilizer <- d$K_fertilizer <- NA_real_
	i <- grepl("^((none|TSP|SSP|sympal|gypsum|lime|Minjingu|MKP);?)+$", d$fertilizer_type)
	d$N_fertilizer[i] <- 0
	i <- grepl("^((none|gypsum|lime|urea);?)+$", d$fertilizer_type)
	d$P_fertilizer[i] <- 0
	i <- grepl("^((none|TSP|SSP|DAP|urea|gypsum|lime|Minjingu);?)+$", d$fertilizer_type)
	d$K_fertilizer[i] <- 0

	# lime and gypsum also have their own variable
	d$lime_used <- grepl("lime", d$fertilizer_type)
	d$lime <- ifelse(d$lime_used, NA, 0)
	d$gypsum <- ifelse(grepl("gypsum", d$fertilizer_type), NA, 0)

	d$OM_used <- grepl("manure|FYM", trt, ignore.case = TRUE)
	d$OM_type <- ifelse(d$OM_used, "farmyard manure", "none")
	d$OM_type[grep("organic manure", trt, ignore.case = TRUE)] <- "unknown"
	i <- is.na(trt) | grepl("farmer'?s'? practice", trt, ignore.case = TRUE) & !d$OM_used
	d[i, c("OM_used", "OM_type", "lime_used", "lime", "gypsum")] <- NA
	d$insecticide_used <- grepl("insecticide", trt, ignore.case = TRUE)
	# only known for the trials in which it was a treatment
	d$insecticide_used[!(d$trial_id %in% d$trial_id[d$insecticide_used])] <- NA
	d$herbicide_used <- grepl("herbicide", trt, ignore.case = TRUE)
	d$herbicide_used[!(d$trial_id %in% d$trial_id[d$herbicide_used])] <- NA
	d$seed_treatment <- ifelse(grepl("apron star", trt), "Apron Star", NA)

### yield
	i <- which(d$row_spacing < 30 & d$plant_spacing >= 40 & d$plant_spacing <= 100)
	d[i, c("row_spacing", "plant_spacing")] <- d[i, c("plant_spacing", "row_spacing")]
	d$row_spacing[which(d$row_spacing < 5 | d$row_spacing > 180)] <- NA
	d$plant_spacing[which(d$plant_spacing < 3 | d$plant_spacing > 100)] <- NA
	d$width[which(d$width < 2 | d$width > 130)] <- NA
	d$nrows[which(d$nrows < 5 | d$nrows > 125)] <- NA
	d$plot_area <- d$nrows * d$width * d$row_spacing / 100
	# number of plants that was aimed for
	i <- which(d$plants_hole %in% 1:5 & (d$row_spacing * d$plant_spacing / d$plants_hole) > 100)
	d$plant_density <- NA_real_
	d$plant_density[i] <- (10000 * d$plants_hole / (d$row_spacing * d$plant_spacing / 10000))[i]

	# to kg/ha
	perha <- function(x) {
		y <- 10000 * x / d$plot_area
		i <- which(d$country == "Ethiopia" & x >= 100)
		y[i] <- x[i]
		i <- which(d$trial_id == "1651")
		y[i] <- 10 * x[i] / d$plot_area[i]
		y
	}
	grain <- perha(d$grain)
	pod <- perha(d$pod)
	pod[which(pod == 0 & d$legume != "groundnut")] <- NA
	d$yield <- ifelse(is.na(grain), pod, grain)
	d$yield_part <- ifelse(is.na(grain) & !is.na(pod), "pod", "seed")
	d$yield_part[d$crop %in% c("maize", "sorghum") & d$yield_part == "seed"] <- "grain"
	d$yield[d$yield_part == "pod" & d$crop %in% c("maize", "sorghum")] <- NA
	d$yield[which(d$yield == 0 & !d$failed)] <- NA
	d$yield[which(d$yield_part == "seed" & d$yield > 6000)] <- NA
	d$yield[which(d$yield_part == "grain" & d$yield > 8000)] <- NA
	d$yield[which(d$yield_part == "pod" & d$yield > 8500)] <- NA
	d$yield_isfresh <- NA
	d$yield_moisture <- NA_real_

	d$fwy_residue <- perha(d$residue)
	d$fwy_residue[which(d$fwy_residue == 0 | d$fwy_residue > 40000 | d$fwy_residue < 0.1 * d$yield)] <- NA
	d$fwy_residue[d$country %in% c("Kenya", "Mozambique")] <- NA

	# rate per plot (Kenya)
	i <- which(d$country == "Kenya" & grepl("sympa|symps|0.5kg$", trt, ignore.case = TRUE))
	kg <- as.numeric(gsub(".*?(0\\.5|1\\.5|2\\.0|1\\.0|1|2) ?(kg|sympal).*", "\\1", trt[i], ignore.case = TRUE, perl = TRUE))
	d$fertilizer_type[i] <- "sympal"
	d$fertilizer_amount <- ifelse(d$fertilizer_type == "none", 0, NA)
	d$fertilizer_amount[i] <- 10000 * kg / d$plot_area[i]
	d$N_fertilizer[i] <- 0
	d$P_fertilizer[i] <- d$fertilizer_amount[i] * 0.23 / 2.29
	d$K_fertilizer[i] <- d$fertilizer_amount[i] * 0.15 / 1.2051

	d <- d[, !(names(d) %in% c("legume", "district", "failed", "field_inoculated", "plants_hole", "width", "nrows", "grain", "pod", "residue"))]
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- NA

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
