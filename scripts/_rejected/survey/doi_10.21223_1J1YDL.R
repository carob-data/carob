# R script for "carob"
# license: GPL (>=3)

## REJECTED
# A survey about the feeding of dairy cattle.
# There are no crop harvests or yields.

## NEW VARIABLES
# farming_experience_: years of farming experience of the respondent, years (checked age, occupation)
# fallow_area_: area of fallow land on the farm, ha (checked farmland, cropland, grassland)

carob_script <- function(path) {

"
Dataset for: Dataset for Determination of smallholder dairy farmers feeding practices and their perceptions on the use of sweetpotato vines silage (SPVS) as a feed resource in their production cycle.

Smallholder dairy farmers constitute up to 85% of dairy farmers in Uganda (Atuhaire, 2014). However, this category of farmers is challenged and faced by unstable feed quality and quantity supply year-round (Kiggundu et al., 2014). This therefore has led to unstable milk production and productivity which has dare effects on the milk prices and incomes of this category of dairy farmers. Studies have indicated that crop residues have a high potential to bridge the feed gap and provide a cheaper option to maintain a stable feed supply when well preserved (Dione et al., 2015). A study funded by International Potato Center (CIP) was conducted in three districts of Wakaiso, Masaka, and Kamuli to determine prevalent smallholder dairy farmers feeding practices and their perceptions on the use of sweetpotato vines silage (SPVS) as a feed resource in their production cycle. The local government structures were used to select potential farmer respondents. A list of smallholder dairy farmers in a district was obtained from the District Veterinary Officer (DVO), five sub-counties in Wakiso and two each from Masaka and Kamuli were selected based on the population density of the smallholder dairy farmers in these districts.  Systematically using an interval of five, farmers were selected and a structured questionnaire designed in the CSEntry data tool was administered to the selected farmers. A total of 147 farmers with the help of a local language translator were interviewed, on-farm observations were made, data were screened for any misrepresentations and follow-up questions were posed and saved. Preliminary findings during the study indicated that zero-grazing (58.59%) is most commonly practiced. Farmers reported contamination of sweetpotato vines with soil that hinders the use of the feed resource for feeding livestock. Significant amounts of vines are lost by some farmers after being brought to the farm for the luck of chopping and other forms of feed manipulations to facilitate intake. The majority of women (76.2%) and men (80.9%) agree to the statement 'I have a say over how household income from dairy products is spent' Data analysis is underway and a complete report will be produced documenting findings from the study.  Financial support from (CIP) is highly appreciated.
"

issues <- "
	Two Wakiso GPS altitude readings (0.11 m and 0.76 m) are invalid and recoded to NA.
	No crop yield or fertilizer rates are reported; this is a dairy feeding-practices survey.
	Five respondents reported silage sweetpotato plot costs (e14* columns); not normalized due to tiny subsample.
"

notes <- "
	146 smallholder dairy households in Wakiso, Kamuli, and Masaka districts, Uganda (Nov-Dec 2020); CIP sweetpotato vine silage survey.
	Coordinates and elevation are interview GPS readings (geo_from_source = TRUE); 7 Wakiso-border GPS points fall just inside Kampala in GADM v4.1.
	Land areas converted to ha (1 acre = 0.4046863 ha; 1 m2 = 1e-4 ha; 1 yd2 = 8.36127e-5 ha); cropland sums food, cash, and fodder crop areas.
	Livestock herd sizes (cattle, poultry, pig, goat, sheep) are stored in the auxiliary long table linked by hhid.
	Sweetpotato varieties, feeding_type, and feed_type combine multi-response columns with \"Other (specify)\" replaced by the free-text column.
	Duplicate qnid 1211191121 belongs to two distinct households (Lukoma and Buwasa); disambiguated with make.unique().
	Missing: Yield, yield_part, yield_moisture, planting_date, harvest_date, and fertilizer rates are not collected in this survey.
	Not processed: Milk production/prices (c1b-c4b), detailed feed-source matrices (d3-d8), silage/vine perception rankings (e4-e17), and gender decision scores (g11-g34).
	Not processed: Silage-making plot cost subsample (e14a-e14n, n = 5).
	Not processed: 02_dictionary.xlsx: codebook, not an observation table.
"

	uri <- "doi:10.21223/1J1YDL"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP; MAK",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "field_size",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 45
	)

	f1 <- ff[basename(ff) == "01_Sweetpotato_Vine_Silage_Dataset.csv"]

	# Household dairy and sweetpotato vine silage survey (146 households)
	r1 <- utils::read.csv(f1, check.names=FALSE, na.strings=c("", "NA"))

	to_ha <- function(qty, unit) {
		q <- as.numeric(qty)
		u <- trimws(as.character(unit))
		ha <- rep(NA_real_, length(q))
		ha[!is.na(q) & q == 0] <- 0
		ha[!is.na(u) & u == "Hectares"] <- q[!is.na(u) & u == "Hectares"]
		ha[!is.na(u) & u == "Square Meters"] <- q[!is.na(u) & u == "Square Meters"] / 10000
		ha[!is.na(u) & u == "Acres"] <- q[!is.na(u) & u == "Acres"] * 0.4046863
		ha[!is.na(u) & u == "Square Yards"] <- q[!is.na(u) & u == "Square Yards"] * 0.0000836127
		ha
	}

	combine_multi <- function(df, cols, lower=FALSE) {
		apply(df[, cols, drop=FALSE], 1, function(z) {
			z <- trimws(as.character(z))
			z <- z[!is.na(z) & nzchar(z) & !grepl("^others? \\(specify\\)$", z, ignore.case=TRUE)]
			if (lower) z <- tolower(z)
			if (length(z) == 0L) NA_character_ else paste(unique(z), collapse="; ")
		})
	}

	civil_map <- c(
		"Married" = "married",
		"Single- Never married" = "single",
		"Widow/widower" = "widowed",
		"Divorced/separated" = "divorced"
	)

	vil <- trimws(as.character(r1$village))
	other_vil <- vil == "Other (specify)" & !is.na(r1$villageo)
	vil[other_vil] <- trimws(as.character(r1$villageo[other_vil]))

	grow_sp <- trimws(as.character(r1$e2_grow_sp_yesno)) == "Yes"
	fodder_ha <- to_ha(r1$b4a_land_fodder_qty, r1$b4b_land_foddeer_unit)
	food_ha <- to_ha(r1$b5a_land_food_qty, r1$b5b_land_food_unit)
	cash_ha <- to_ha(r1$b6a_land_cash_qty, r1$b6b_land_cash_unit)

	hhid <- make.unique(as.character(r1$qnid), sep="_")

	d1 <- data.frame(
		trial_id = hhid,
		hhid = hhid,
		interview_date = as.character(as.Date(trimws(r1$interviewdate), format="%d-%b-%y")),
		survey_year = 2020L,
		country = trimws(as.character(r1$country_uganda)),
		# Uganda GADM adm1 is District (not region)
		adm1 = carobiner::fix_name(trimws(as.character(r1$district)), "title"),
		location = carobiner::fix_name(vil, "title"),
		latitude = as.numeric(r1$gps_lat),
		longitude = as.numeric(r1$gps_long),
		elevation = as.numeric(r1$gps_alt),
		geo_from_source = TRUE,
		sex = tolower(trimws(as.character(r1$resp_sex))),
		is_head = trimws(as.character(r1$resp_relationship)) == "Household head",
		age = as.numeric(r1$resp_age),
		education_years = as.numeric(r1$resp_educ),
		civil_status = unname(civil_map[trimws(as.character(r1$resp_marital))]),
		farming_experience_ = as.numeric(r1$a1_farm_exp),
		hh_size = as.numeric(r1$a3_household_size),
		hh_income_source = tolower(trimws(as.character(r1$a4_inceome_src))),
		farmland_owned = to_ha(r1$b1_land_owned_qty, r1$b1_land_owned_unit),
		land_tenure = tolower(trimws(as.character(r1$b2_land_tenure))),
		grassland = to_ha(r1$b3a_land_pasture_qty, r1$b3b_land_pasture_unit),
		cropland = fodder_ha + food_ha + cash_ha,
		fallow_area_ = to_ha(r1$b7a_land_fallow_qty, r1$b7b_land_fallow_unit),
		field_size = to_ha(r1$e2_sp_land_qty, r1$sp_land_unit),
		crop = ifelse(!is.na(grow_sp) & grow_sp, "sweetpotato", NA_character_),
		variety = combine_multi(r1, c("e3_sp_var01", "e3_sp_var02", "e3_sp_var03", "e3_sp_var04", "e3_sp_varo")),
		feeding_type = combine_multi(r1, c("d1_feeding_system01", "d1_feeding_system02", "d1_feeding_system03", "d1_feeding_systemo"), lower=TRUE),
		feed_type = combine_multi(r1, c("d2_feed_type01", "d2_feed_type02", "d2_feed_type03", "d2_feed_type04", "d2_feed_type05", "d2_feed_typeo"), lower=TRUE),
		cooperative_member = trimws(as.character(r1$f2a_belong_group_yesno)) == "Yes",
		on_farm = TRUE,
		is_survey = TRUE
	)

	# Two GPS altitudes in Wakiso are < 1 m (actual district elevation ~1100-1300 m)
	d1$elevation[!is.na(d1$elevation) & d1$elevation < 500] <- NA_real_
	d1$variety[d1$variety == "type not known"] <- "unknown"

	# Auxiliary long table: livestock herd sizes per household
	cattle_cols <- c(
		"c1a_lact_local_qty", "c2a_lact_cross_qty", "c3a_lact_exotic_qty",
		"c5_dry_cow_local_qty", "c6_dry_cow_cross_qty", "c7_dry_cow_exotic_qty",
		"c8_heifer_local_qty", "c9_heifer_cross_qty", "c10_heifer_exotic_qty",
		"c11_calves_local_qty", "c12_calves_cross_qty", "c13_calves_exotic_qty",
		"c14_bull_local_qty", "c15_bull_cross_qty", "c16_bull_exotic_qty",
		"c17_steer_local_qty", "c18_steer_cross_qty", "c19_steer_exotic_qty"
	)
	cattle_heads <- rowSums(r1[, cattle_cols, drop=FALSE], na.rm=TRUE)
	d1long <- rbind(
		data.frame(hhid=hhid, animal="cattle", heads=as.numeric(cattle_heads)),
		data.frame(hhid=hhid, animal="poultry", heads=as.numeric(r1$f3_poultry_qty)),
		data.frame(hhid=hhid, animal="pig", heads=as.numeric(r1$f4_pig_qty)),
		data.frame(hhid=hhid, animal="goat", heads=as.numeric(r1$f5_goat_qty)),
		data.frame(hhid=hhid, animal="sheep", heads=as.numeric(r1$f6_sheep_qty))
	)
	d1long <- d1long[!is.na(d1long$heads), ]

	d <- d1
	dlong <- d1long
	stopifnot(!anyDuplicated(d$hhid), !anyDuplicated(dlong[, c("hhid", "animal")]))

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
