# Add pacea_area class to all area objects in pacea
#
# This script adds the 'pacea_area' class as the first class element to all
# spatial area objects in the pacea package. This allows for custom methods
# and improved functionality while maintaining compatibility with sf objects
# (since 'pacea_area' is simply prepended to the existing class vector).
#
# The main spatial polygon data are created in
# data-raw/spatial-polygons/polyset-to-sf_PBSdata.R, but that script cannot
# be re-run due to dependencies on specific versions of PBSmapping/PBSdata.
# Therefore, this script loads the already-created .rda files from data/
# and adds the pacea_area class retroactively, and also for other areas.
#
# Objects updated:
# - PMFC Major: pmfc_major, pmfc_major_1, pmfc_major_3, pmfc_major_4,
#               pmfc_major_5, pmfc_major_6, pmfc_major_7, pmfc_major_8,
#               pmfc_major_9
# - PMFC Minor: pmfc_minor, pmfc_minor_1, pmfc_minor_2, ... pmfc_minor_35
# - Other areas: bc_eez, bccm_eez_poly, bccm_hotssea_poly, hotssea_poly,
#                inshore_poly, offshore_poly, pfma_area_126_temp
#
# NOTE: Aliases (pmfc_major_4b, pmfc_major_3c, etc.) are created dynamically
# via makeActiveBinding() in R/zzz.R and automatically inherit the class
# from their target objects, so they don't need separate processing.
#

library(usethis)

# Helper function to add pacea_area class

add_pacea_area_class <- function(obj_name) {
  # Load the object from data/
  load(file.path(here::here(),
                 "data",
                 paste0(obj_name, ".rda")))

  # Get the object from the calling environment
  obj <- get(obj_name,
             envir = parent.frame())

  # Add pacea_area as the first class element
  class(obj) <- c("pacea_area",
                  class(obj))

  # Assign back to the calling environment
  assign(obj_name,
         obj,
         envir = parent.frame())

  # Save using usethis::use_data
  eval(
    substitute(
      usethis::use_data(
        OBJ,
        overwrite = TRUE,
        compress = "xz"
      ),
      list(OBJ = as.name(obj_name))
    ),
    envir = parent.frame()
  )
}

# 1. Add class to PMFC Major areas

pmfc_major_objects <- c(
  "pmfc_major",
  "pmfc_major_1",
  "pmfc_major_3",
  "pmfc_major_4",
  "pmfc_major_5",
  "pmfc_major_6",
  "pmfc_major_7",
  "pmfc_major_8",
  "pmfc_major_9"
)

for(obj_name in pmfc_major_objects) {
  load(file.path(here::here(),
                 "data",
                 paste0(obj_name,
                        ".rda")))
  obj <- get(obj_name)

  # Check if pacea_area is already the first class element
  if(length(class(obj)) > 0 && class(obj)[1] == "pacea_area") {
    message(paste0(obj_name, " already has pacea_area as first class. Skipping."))
    next
  }

  class(obj) <- c("pacea_area",
                  class(obj))
  assign(obj_name,
         obj)

  eval(
    substitute(
      usethis::use_data(
        OBJ,
        overwrite = TRUE,
        compress = "xz"
      ),
      list(OBJ = as.name(obj_name))
    )
  )
}

# 2. Add class to PMFC Minor areas

pmfc_minor_objects <- c(
  "pmfc_minor",
  paste0("pmfc_minor_", c(1, 2, 3, 4, 5, 6, 7, 8, 9, 11, 12, 13, 14, 15,
                           16, 17, 18, 19, 20, 21, 23, 24, 25, 26, 27, 28,
                           29, 31, 34, 35))
)

for(obj_name in pmfc_minor_objects) {
  load(file.path(here::here(),
                 "data",
                 paste0(obj_name,
                        ".rda")))
  obj <- get(obj_name)

  # Check if pacea_area is already the first class element
  if(length(class(obj)) > 0 && class(obj)[1] == "pacea_area") {
    message(paste0(obj_name, " already has pacea_area as first class. Skipping."))
    next
  }

  class(obj) <- c("pacea_area",
                  class(obj))
  assign(obj_name,
         obj)

  eval(
    substitute(
      usethis::use_data(
        OBJ,
        overwrite = TRUE,
        compress = "xz"
      ),
      list(OBJ = as.name(obj_name))
    )
  )
}

# 3. Add class to other area objects

other_area_objects <- c(
  "bc_eez",
  "bccm_eez_poly",
  "bccm_hotssea_poly",
  "hotssea_poly",
  "inshore_poly",
  "offshore_poly",
  "pfma_area_126_temp",
  "sasquatch"
)

for(obj_name in other_area_objects) {
  load(file.path(here::here(),
                 "data",
                 paste0(obj_name,
                        ".rda")))
  obj <- get(obj_name)

  # Check if pacea_area is already the first class element
  if(length(class(obj)) > 0 && class(obj)[1] == "pacea_area") {
    message(paste0(obj_name, " already has pacea_area as first class. Skipping."))
    next
  }

  class(obj) <- c("pacea_area",
                  class(obj))
  assign(obj_name, obj)

  eval(
    substitute(
      usethis::use_data(
        OBJ,
        overwrite = TRUE,
        compress = "xz"
      ),
      list(OBJ = as.name(obj_name))
    )
  )
}

# 4. Verification (run interactively if needed)

# After running the above, verify that all objects have pacea_area class:
#
# library(pacea)
#
# # Check PMFC major
# class(pmfc_major)      # Should have "pacea_area" as first element
# class(pmfc_major_1)
#
# # Check PMFC minor
# class(pmfc_minor)
# class(pmfc_minor_1)
#
# # Check other areas
# class(bc_eez)
# class(hotssea_poly)
#
# # Verify they're still sf objects
# inherits(pmfc_major, "sf")      # Should be TRUE
# inherits(pmfc_minor_5, "sf")    # Should be TRUE
#
# # Verify aliases inherit the class
# class(pmfc_major_4b)  # Should have "pacea_area" as first element
# class(pmfc_major_3c)
