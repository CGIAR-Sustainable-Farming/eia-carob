# R script for "carob"
# license: GPL (>=3)

## DRAFT written by an AI assistant (Claude Sonnet 5.5) from the raw xlsx only.
## Not run with carobiner::write_files(): the dataset URI is unknown and the 
## terminag vocabulary could not be loaded where this was written.
## Rename this file (doi_..._.R) and move it to scripts/_draft/agronomy/ once the uri is known.

## ISSUES
# 1. uri/DOI, title and abstract unknown (placeholders below). data_organization and 
#    project are taken from the file name only.
# 2. 99 rows are test submissions (household KLHHKE000000, enumerator KLENKE000000,
#    some with GPS coordinates in Bangladesh) and are excluded. To be confirmed.
# 3. Only 9 of the 117 households have harvest data; all other records have yield = NA.
#    Crop, variety and spacing exist for 58 households (planting form), location (adm1, adm2) 
#    for 84 and coordinates for 115.
# 4. Household KLHHKE000089: the first control sub-plot is entered as 20 x 15 m (probably the 
#    whole plot, 300 m2 is the usual plot size), which gives an implausibly low yield. 
#    Several sub-plot 2 cobs weights (22-36 kg on 9 m2) are implausibly high, and some 
#    sub-plot 1 and 2 weights are identical (copy/paste?). Values are kept as is.
# 5. Implausible values kept as is: row spacing 0.02-0.05 m (3 households), plant spacing 0.03 m
#    (4 households), plot area 0.03 and 0.003 m2 (several households).
# 6. Column labels of the form are inconsistent (e.g. npk17_amount_1_con is labelled as 
#    the AgWise plot). Columns were mapped by their names (con / AgWise / lime), assuming 
#    plot2 = AgWise (yellow) and plot3 = lime (green).
# 7. Fertilizer: N, P, K and fertilizer_type are the PLANNED treatments (sheet "treatments", 
#    kg of product/ha, unit not documented), not measured applications. The amounts recorded 
#    at application (kg per plot) cannot be used reliably: for 77 households the form records CAN as 
#    1st application whereas the planned first component is DAP (control) or NPK 17 17 17 (AgWise); 
#    62 of the 84 households with a first application have no second one. Applied amounts divided 
#    by plot area are close to the planned rates, which suggests that rates are in kg/ha. 
#    7 households have other planned products (control NPK 17 + urea; AgWise NPK 23 + NPK 26): 
#    N, P and K are NA for the AgWise plot of these. The regime of the lime plot is not documented,
#    so its fertilizer variables are NA.
# 8. lime_rate has no unit in the source (and terminag lime is kg/ha), so it is kept as lime_rate_. 
#    17 households answered that lime was not applied as in the protocol (lime_applied_). 
#    The other two plots are assumed to have had no lime (0).
# 9. The sub-plot area is the mean of the two lengths times the mean of the two widths 
#    (they are identical in the data); the weights and areas of sub-plots 1 and 2 are summed.
# 10. When a household has several rows for the same event, the last non-missing value is used.

## NEW
# yield_part: "cob"; fertilizer_type: "NPK 17 17 17", "npk23", "npk26"; lime_rate_, lime_applied_

## MISSING
# moisture/dry weights (sub-sample barcodes only, no lab results)

## NOT PROCESSED
# weeding, vigor and trial ratings, tillage, residue management, land clearing, 
# intercrops, planting technique, trial_type, farmer evaluation, decision makers, costs, 
# fertilizer dates, soil sample ids (second sheet), neighbor crops

carob_script <- function(path) {

"Raw data of on-farm validation trials (EiA - KALRO), Nandi County, Kenya, 2024. 
Replace this text with the title and abstract of the repository."

	uri <- "YLmGFwGDIdyJ4ntmISzDFsRI"
	group <- "eia"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "KALRO",
		publication = NA,
		project = "EiA",
		data_type = "on-farm experiment",
		treatment_vars = "fertilizer_type;N_fertilizer;P_fertilizer;K_fertilizer;lime_rate_",
		response_vars = "yield;fwy_residue",
		carob_completion = 80,
		carob_effort = 0,
		carob_contributor = "Cedric Ngakou", 
		usecase_name = 'Karlo Agwise kenya',
		activity = 'validation',
		carob_LLM = "Claude Sonnet 5.5",
		carob_date = "2026-11-28",
		notes = "yield is the fresh weight of cobs, no moisture or dry weight data",
		design = NA
	)

	f <- ff[basename(ff) == "EiA_KALRO_Validation_raw_2024.xlsx"]
	f <- "~/Carob doc/EiA_KALRO_Validation_raw_2024.xlsx"
	r <- carobiner::read.excel(f, sheet="data", col_types="text")
	# the first row contains the labels of the questions
	r <- r[-1, ]
	# test submissions
	#r <- r[r[["intro/household_id"]] != "KLHHKE000000", ]
	r <- r[order(r[["intro/household_id"]], as.numeric(r[["_submission_time"]])), ]

## each household has several rows (one per event), and some events are repeated.
## One row per household: for each column the last non-missing value.
	last_valid <- function(x, id) {
		sapply(split(x, id), function(i) {
			i <- i[!is.na(i)]
			if (length(i) > 0) i[length(i)] else NA_character_
		})
	}
	h <- data.frame(lapply(r, last_valid, id=r[["intro/household_id"]]), check.names=FALSE)

## every household has up to three plots: control (blanket, "con"), AgWise and lime
	one_plot <- function(h, sfx, reg, layout_col, pdate_col, treatment, dim_dir, dat_dir, cnt_sfx, is_lime) {
		num <- function(x) as.numeric(h[[x]])
		n <- nrow(h)
		area <- num(layout_col)

		## fertilizer: the planned treatments (event0) have two components, in kg of product/ha.
		## The amounts recorded at application are not used: for most households the form 
		## records CAN as the 1st application, whereas the planned first component is 
		## DAP (control) or NPK 17 17 17 (AgWise). See ISSUES.
		## nutrient fractions from the terminag fertilizer_type table (P and K as elements,
		## NPK 17 17 17: P = P2O5 / 2.29, K = K2O / 1.2051)
		fert <- data.frame(
			N = c(0.18, 0.26, 0.46, 0.17), 
			P = c(0.201, 0, 0, 0.17 / 2.29), 
			K = c(0, 0, 0, 0.17 / 1.2051),
			row.names = c("DAP", "CAN", "urea", "NPK 17 17 17")
		)
		ftype <- rep(NA_character_, n)
		N <- P <- K <- rep(NA_real_, n)
		if (!is.na(reg)) {
			t1 <- carobiner::replace_values(h[[paste0("treatments/fert_type_", reg, "_comp1")]], "npk17", "NPK 17 17 17", must_have=FALSE)
			t2 <- h[[paste0("treatments/fert_type_", reg, "_comp2")]]
			r1 <- num(paste0("treatments/", reg, "_rate_comp1"))
			r2 <- num(paste0("treatments/", reg, "_rate_comp2"))
			ftype <- ifelse(is.na(t1) | is.na(t2), NA, paste(t1, t2, sep=";"))
			# unknown products (npk23, npk26) give NA
			N <- r1 * fert[t1, "N"] + r2 * fert[t2, "N"]
			P <- r1 * fert[t1, "P"] + r2 * fert[t2, "P"]
			K <- r1 * fert[t1, "K"] + r2 * fert[t2, "K"]
		}

		## harvest: kg per ha from two sub-plots
		sub_area <- function(k) {
			l <- cbind(num(paste0(dim_dir, "plot", k, "_lenght_1_m_", sfx)), num(paste0(dim_dir, "plot", k, "_lenght_2_m_", sfx)))
			w <- cbind(num(paste0(dim_dir, "plot", k, "_width_1_m_", sfx)), num(paste0(dim_dir, "plot", k, "_width_2_m_", sfx)))
			a <- rowMeans(l, na.rm=TRUE) * rowMeans(w, na.rm=TRUE)
			a[is.nan(a)] <- NA
			a
		}
		ar <- cbind(sub_area(1), sub_area(2))
		per_ha <- function(var, s) {
			# suffixes of sub-plots 1 and 2 (the names are not consistent for the AgWise plant counts)
			s <- rep(s, length.out=2)
			wt <- cbind(num(paste0(dat_dir, "plot1_", var, "_", s[1])), num(paste0(dat_dir, "plot2_", var, "_", s[2])))
			ok <- !is.na(ar) & !is.na(wt)
			a <- rowSums(ifelse(ok, ar, 0))
			w <- rowSums(ifelse(ok, wt, 0))
			ifelse(a > 0, 10000 * w / a, NA)
		}
		wc <- cbind(num(paste0(dat_dir, "plot1_cobs_fweight_", sfx)), num(paste0(dat_dir, "plot2_cobs_fweight_", sfx)))
		sampled <- rowSums(ifelse(!is.na(ar) & !is.na(wc), ar, 0))
		sampled[sampled == 0] <- NA

		## planting date (Excel serial numbers)
		pd <- ifelse(h[["planting/planting_1/planting_date_same"]] %in% "no", num(pdate_col), num("planting/planting_1/planting_date"))

		## lime was only part of the lime plot
		if (is_lime) {
			lime_rate <- num("treatments/lime_rate")
			lime_applied <- h[["land_preparation/lime_applied"]] == "yes"
		} else {
			lime_rate <- rep(0, n)
			lime_applied <- rep(FALSE, n)
		}
		variety <- h[["planting/planting_1/variety"]]
		variety <- ifelse(variety %in% "other", h[["planting/planting_1/variety_other"]], variety)
		prev <- gsub("_", " ", h[["land_preparation/previous_crop"]])
		prev <- ifelse(prev %in% "other", h[["land_preparation/previous_crop_other"]], prev)
		prev <- carobiner::replace_values(prev, "bush bean", "common bean", must_have=FALSE)

		data.frame(
			country = ifelse(h[["location/country_ID"]] %in% "KE", "Kenya", NA),
			adm1 = carobiner::fix_name(h[["location/admin_1"]], "title"),
			adm2 = carobiner::fix_name(h[["location/admin_2"]], "title"),
			latitude = num("location/latitude"),
			longitude = num("location/longitude"),
			elevation = num("location/altitude"),
			hhid = h[["intro/household_id"]],
			plot_id = paste0(h[["intro/household_id"]], "-", sfx),
			treatment = treatment,
			crop = gsub("_", " ", h[["planting/planting_1/crop_cultivated"]]),
			variety = variety,
			previous_crop = prev,
		    land_prep_method = 	h[["land_preparation/land_preparation"]],
			planting_date = as.character(as.Date(pd, origin="1899-12-30")),
			harvest_date = as.character(as.Date(num("harvest_section/harvest_date"), origin="1899-12-30")),
			row_spacing = num("planting/planting_1/row_spacing") * 100,
			plant_spacing = num("planting/planting_1/plant_spacing") * 100,
			plot_area = area,
			fertilizer_type = ftype,
			N_fertilizer = N,
			P_fertilizer = P,
			K_fertilizer = K,
			lime_rate_ = lime_rate,
			lime_applied_ = lime_applied,
			sampled_plot_area = sampled,
			plant_density = per_ha("plant_count", cnt_sfx),
			yield = per_ha("cobs_fweight", sfx),
			fwy_residue = per_ha("stover_fweight", sfx),
			irrigated = ifelse(h[["land_preparation/irrigation_technique"]] %in% NA, NA, h[["land_preparation/irrigation_technique"]] != "rainfed")
		)
	}

	hv <- "harvest_section/"
	d <- rbind(
		one_plot(h, "con", "blanket", "layout/plot_layout_con/plot_area_con", "planting/planting_1/planting_date_1", "blue (control)",
			paste0(hv, "harvest_con/plot_dim_con/"), paste0(hv, "harvest_con/harvest_data_Con/"), "con", FALSE),
		one_plot(h, "AgWise", "AgWise", "layout/plot_layout_plot2/plot_area_p2", "planting/planting_1/planting_date_2", "yellow (AgWise)",
			paste0(hv, "harvest_AgWise/plot_dim_AgWise/"), paste0(hv, "harvest_AgWise/harvest_data_agwise/"), c("Agwise", "AgWise"), FALSE),
		one_plot(h, "lime", NA_character_, "layout/plot_layout_plot3/plot_area_p3", "planting/planting_1/planting_date_3", "green (lime)",
			paste0(hv, "harvest_lime/plot_dim_lime/"), paste0(hv, "harvest_lime/harvest_data_Lime/"), "lime", TRUE)
	)

## each household (farm) is a trial; the plots are the treatments
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$geo_from_source <- TRUE
	d$yield_part <- "cob"
	d$yield_isfresh <- TRUE
	
	d <- d[!is.na(d$crop),]
	d$usecase_names = "KALRO AgWise Kenya"
	
	
	carobiner::write_files(path, meta, d)
}
