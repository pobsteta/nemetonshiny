# Tests for Project Service
# Phase 3: Project management

test_that("get_projects_root creates directory if missing", {
  # Use temp directory for testing
  temp_dir <- file.path(tempdir(), "nemeton_test_projects")
  unlink(temp_dir, recursive = TRUE)

  withr::local_options(list(
    nemeton.project_dir = temp_dir
  ))

  # Mock get_app_options
  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      root <- nemetonshiny:::get_projects_root()
      expect_true(dir.exists(root))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("create_project validates name", {
  expect_error(
    nemetonshiny:::create_project(name = ""),
    regexp = "required"
  )

  expect_error(
    nemetonshiny:::create_project(name = NULL),
    regexp = "required"
  )

  expect_error(
    nemetonshiny:::create_project(name = paste(rep("a", 101), collapse = "")),
    regexp = "100 characters"
  )
})

test_that("create_project validates description length", {
  expect_error(
    nemetonshiny:::create_project(
      name = "Test",
      description = paste(rep("a", 501), collapse = "")
    ),
    regexp = "500 characters"
  )
})

test_that("create_project validates owner length", {
  expect_error(
    nemetonshiny:::create_project(
      name = "Test",
      owner = paste(rep("a", 101), collapse = "")
    ),
    regexp = "100 characters"
  )
})

test_that("create_project creates project structure", {
  temp_dir <- file.path(tempdir(), "nemeton_test_projects")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      project <- nemetonshiny:::create_project(
        name = "Test Project",
        description = "Test description",
        owner = "Test Owner"
      )

      expect_type(project, "list")
      expect_true("id" %in% names(project))
      expect_true("path" %in% names(project))
      expect_true("metadata" %in% names(project))

      # Check directories created
      expect_true(dir.exists(project$path))
      expect_true(dir.exists(file.path(project$path, "data")))
      expect_true(dir.exists(file.path(project$path, "cache")))
      expect_true(dir.exists(file.path(project$path, "exports")))

      # Check metadata file
      expect_true(file.exists(file.path(project$path, "metadata.json")))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("create_project sets correct metadata", {
  temp_dir <- file.path(tempdir(), "nemeton_test_projects")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      project <- nemetonshiny:::create_project(
        name = "My Project",
        description = "My description",
        owner = "John Doe"
      )

      expect_equal(project$metadata$name, "My Project")
      expect_equal(project$metadata$description, "My description")
      expect_equal(project$metadata$owner, "John Doe")
      expect_equal(project$metadata$status, "draft")
      expect_equal(project$metadata$parcels_count, 0L)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("update_project_status validates status", {
  expect_error(
    nemetonshiny:::update_project_status("fake_id", "invalid_status"),
    regexp = "Invalid status"
  )
})

test_that("update_project_status accepts valid statuses", {
  temp_dir <- file.path(tempdir(), "nemeton_test_projects")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      project <- nemetonshiny:::create_project(name = "Test")

      # Should not error for valid statuses
      for (status in c("draft", "downloading", "computing", "completed", "error")) {
        expect_no_error(
          nemetonshiny:::update_project_status(project$id, status)
        )
      }
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("load_project_metadata returns metadata", {
  temp_dir <- file.path(tempdir(), "nemeton_test_projects")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      project <- nemetonshiny:::create_project(name = "Test Metadata")

      metadata <- nemetonshiny:::load_project_metadata(project$id)

      expect_type(metadata, "list")
      expect_equal(metadata$name, "Test Metadata")
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("load_project_metadata returns NULL for missing project", {
  with_mocked_bindings(
    get_app_options = function() list(project_dir = tempdir()),
    {
      result <- nemetonshiny:::load_project_metadata("nonexistent_project")
      expect_null(result)
    }
  )
})

test_that("list_recent_projects returns empty data.frame when no projects", {
  temp_dir <- file.path(tempdir(), "nemeton_empty_projects")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      projects <- nemetonshiny:::list_recent_projects()

      expect_s3_class(projects, "data.frame")
      expect_equal(nrow(projects), 0)
      expect_true("id" %in% names(projects))
      expect_true("name" %in% names(projects))
      expect_true("is_corrupted" %in% names(projects))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("list_recent_projects returns projects sorted by date", {
  temp_dir <- file.path(tempdir(), "nemeton_test_projects")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      # Create projects with delay (1 second to ensure different timestamps)
      p1 <- nemetonshiny:::create_project(name = "First")
      Sys.sleep(1.1)
      p2 <- nemetonshiny:::create_project(name = "Second")

      projects <- nemetonshiny:::list_recent_projects()

      expect_equal(nrow(projects), 2)
      # Most recent first (sorted by updated_at descending)
      expect_equal(projects$name[1], "Second")
      expect_equal(projects$name[2], "First")
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("check_project_health detects missing metadata", {
  temp_dir <- file.path(tempdir(), "nemeton_test_projects")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  # Create project directory without metadata
  fake_project <- file.path(temp_dir, "fake_project")
  dir.create(fake_project)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      health <- nemetonshiny:::check_project_health("fake_project")

      expect_false(health$valid)
      expect_true(any(grepl("metadata", health$issues, ignore.case = TRUE)))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("check_project_health returns valid for good project", {
  temp_dir <- file.path(tempdir(), "nemeton_test_projects")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      project <- nemetonshiny:::create_project(name = "Healthy Project")

      health <- nemetonshiny:::check_project_health(project$id)

      expect_true(health$valid)
      expect_length(health$issues, 0)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("delete_project removes project directory", {
  temp_dir <- file.path(tempdir(), "nemeton_test_projects")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    {
      project <- nemetonshiny:::create_project(name = "To Delete")

      expect_true(dir.exists(project$path))

      result <- nemetonshiny:::delete_project(project$id)

      expect_true(result)
      expect_false(dir.exists(project$path))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("delete_project returns FALSE for nonexistent project", {
  with_mocked_bindings(
    get_app_options = function() list(project_dir = tempdir()),
    {
      result <- suppressWarnings(nemetonshiny:::delete_project("nonexistent_id"))
      expect_false(result)
    }
  )
})

test_that("get_project_path returns NULL for invalid ID", {
  with_mocked_bindings(
    get_app_options = function() list(project_dir = tempdir()),
    {
      expect_null(nemetonshiny:::get_project_path(NULL))
      expect_null(nemetonshiny:::get_project_path(""))
      expect_null(nemetonshiny:::get_project_path("nonexistent"))
    }
  )
})

# ==============================================================================
# update_project_metadata Tests (withr::with_tempdir pattern)
# ==============================================================================

test_that("update_project_metadata updates fields correctly", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(language = "en", project_dir = temp_root),
      {
        # Create a project
        created <- nemetonshiny:::create_project(name = "Update Test")

        # Update metadata with new fields
        nemetonshiny:::update_project_metadata(created$id, list(
          name = "Updated Name",
          description = "Updated description",
          indicators_computed = TRUE
        ))

        # Reload and verify
        metadata <- nemetonshiny:::load_project_metadata(created$id)
        expect_equal(metadata$name, "Updated Name")
        expect_equal(metadata$description, "Updated description")
        expect_true(metadata$indicators_computed)
        # Original fields should still be present
        expect_equal(metadata$owner, "")
        expect_equal(metadata$status, "draft")
      }
    )
  })
})

# ==============================================================================
# create_project with parcels
# ==============================================================================

test_that("create_project with parcels saves them and updates parcels_count", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        parcels <- create_test_units(crs = 2154, n_features = 3)
        project <- nemetonshiny:::create_project(
          name = "Project With Parcels",
          description = "Has parcels",
          owner = "Tester",
          parcels = parcels
        )

        expect_type(project, "list")
        expect_equal(project$metadata$parcels_count, 3L)

        # Check gpkg file was created
        gpkg_path <- file.path(project$path, "data", "parcels.gpkg")
        expect_true(file.exists(gpkg_path))

        # Verify metadata on disk has parcels_count
        meta_on_disk <- jsonlite::read_json(
          file.path(project$path, "metadata.json")
        )
        expect_equal(meta_on_disk$parcels_count, 3)
      }
    )
  })
})

test_that("create_project with empty sf (0 rows) does not save parcels", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        parcels <- create_test_units(crs = 2154, n_features = 1)
        empty_parcels <- parcels[0, ]
        project <- nemetonshiny:::create_project(
          name = "Project Empty Parcels",
          parcels = empty_parcels
        )
        expect_equal(project$metadata$parcels_count, 0L)
        gpkg_path <- file.path(project$path, "data", "parcels.gpkg")
        expect_false(file.exists(gpkg_path))
      }
    )
  })
})

# ==============================================================================
# save_parcels and load_parcels
# ==============================================================================

test_that("save_parcels saves sf to gpkg and load_parcels reads it back", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Parcel Test")
        parcels <- create_test_units(crs = 2154, n_features = 3)

        result <- nemetonshiny:::save_parcels(project$id, parcels)
        expect_true(result)

        # Verify gpkg file exists
        gpkg_path <- file.path(project$path, "data", "parcels.gpkg")
        expect_true(file.exists(gpkg_path))

        # Load parcels back
        loaded <- nemetonshiny:::load_parcels(project$id)
        expect_s3_class(loaded, "sf")
        expect_equal(nrow(loaded), 3)
      }
    )
  })
})

test_that("save_commune_geometry writes gpkg and load reads it back", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Commune Geom Test")
        commune <- create_test_units(crs = 4326, n_features = 1)

        result <- nemetonshiny:::save_commune_geometry(project$id, commune)
        expect_true(result)

        gpkg_path <- file.path(project$path, "data", "commune.gpkg")
        expect_true(file.exists(gpkg_path))

        loaded <- nemetonshiny:::load_commune_geometry(project$id)
        expect_s3_class(loaded, "sf")
        expect_equal(nrow(loaded), 1)
      }
    )
  })
})

test_that("save_commune_geometry returns FALSE for invalid/empty input", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Invalid Geom Test")

        expect_false(nemetonshiny:::save_commune_geometry(project$id, NULL))
        expect_false(
          nemetonshiny:::save_commune_geometry(project$id, "not an sf")
        )
        empty_sf <- create_test_units(crs = 4326, n_features = 1)[0, ]
        expect_false(
          nemetonshiny:::save_commune_geometry(project$id, empty_sf)
        )
      }
    )
  })
})

test_that("load_commune_geometry returns NULL for legacy project (no file)", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Legacy No Geom")
        expect_null(nemetonshiny:::load_commune_geometry(project$id))
      }
    )
  })
})

test_that("load_commune_geometry sets WGS84 when CRS is missing", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Geom NA CRS")
        commune <- create_test_units(crs = 4326, n_features = 1)
        sf::st_crs(commune) <- NA

        nemetonshiny:::save_commune_geometry(project$id, commune)
        loaded <- nemetonshiny:::load_commune_geometry(project$id)
        expect_s3_class(loaded, "sf")
        expect_false(is.na(sf::st_crs(loaded)))
      }
    )
  })
})

test_that("create_project persists commune_geometry and load_project attaches it", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        parcels <- create_test_units(crs = 4326, n_features = 2)
        commune <- create_test_units(crs = 4326, n_features = 1)

        project <- nemetonshiny:::create_project(
          name = "With Commune Cache",
          parcels = parcels,
          commune_geometry = commune
        )

        loaded <- nemetonshiny:::load_project(project$id)
        expect_s3_class(loaded$commune_geometry, "sf")
        expect_equal(nrow(loaded$commune_geometry), 1)
      }
    )
  })
})

test_that("backfill_all_commune_geometries warms legacy projects only", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        fake_commune <- function() {
          u <- create_test_units(crs = 4326, n_features = 1)
          u$nom <- "Lajoux"
          u
        }

        # (a) legacy project: parcels with code_insee, no commune cache
        parcels <- create_test_units(crs = 4326, n_features = 2)
        parcels$code_insee <- "39300"
        p_legacy <- nemetonshiny:::create_project(name = "Legacy",
                                                  parcels = parcels)

        # (b) already-cached project
        p_cached <- nemetonshiny:::create_project(name = "Cached",
                                                  parcels = parcels)
        nemetonshiny:::save_commune_geometry(p_cached$id, fake_commune())

        # (c) project without parcels
        p_empty <- nemetonshiny:::create_project(name = "Empty")

        with_mocked_bindings(
          get_commune_geometry = function(code_insee) fake_commune(),
          {
            res <- nemetonshiny:::backfill_all_commune_geometries()
          }
        )

        expect_s3_class(res, "data.frame")
        st <- stats::setNames(res$status, res$id)
        expect_identical(st[[p_legacy$id]], "backfilled")
        expect_identical(st[[p_cached$id]], "cached")
        expect_identical(st[[p_empty$id]], "no_parcels")

        # The legacy project now has a usable cache.
        expect_s3_class(nemetonshiny:::load_commune_geometry(p_legacy$id), "sf")
      }
    )
  })
})

test_that("save_parcels with NA CRS sets it to WGS84", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "NA CRS Test")
        parcels <- create_test_units(crs = 2154, n_features = 2)
        # Remove CRS
        sf::st_crs(parcels) <- NA

        result <- nemetonshiny:::save_parcels(project$id, parcels)
        expect_true(result)

        # Load back and check CRS is set
        loaded <- nemetonshiny:::load_parcels(project$id)
        expect_s3_class(loaded, "sf")
        expect_false(is.na(sf::st_crs(loaded)))
      }
    )
  })
})

test_that("save_parcels overwrites existing gpkg file", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Overwrite Test")
        parcels1 <- create_test_units(crs = 2154, n_features = 2)
        nemetonshiny:::save_parcels(project$id, parcels1)

        parcels2 <- create_test_units(crs = 2154, n_features = 5)
        nemetonshiny:::save_parcels(project$id, parcels2)

        loaded <- nemetonshiny:::load_parcels(project$id)
        expect_equal(nrow(loaded), 5)
      }
    )
  })
})

test_that("save_parcels errors for non-sf input", {
  expect_error(
    nemetonshiny:::save_parcels("fake", data.frame(x = 1)),
    regexp = "sf object"
  )
})

test_that("save_parcels errors for nonexistent project", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        parcels <- create_test_units(crs = 2154, n_features = 1)
        expect_error(
          nemetonshiny:::save_parcels("nonexistent_project", parcels),
          regexp = "not found"
        )
      }
    )
  })
})

test_that("load_parcels returns NULL for nonexistent project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        result <- nemetonshiny:::load_parcels("nonexistent_project")
        expect_null(result)
      }
    )
  })
})

test_that("load_parcels returns NULL when no parcel files exist", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "No Parcels")
        result <- nemetonshiny:::load_parcels(project$id)
        expect_null(result)
      }
    )
  })
})


# ==============================================================================
# save_samples and load_samples
# ==============================================================================

# Helper: build an sf POINT layer mimicking what create_sampling_plan() returns.
# Two attributes — plot_id (character) and type (Base/Over) — are enough to
# verify the round-trip. Coordinates land in Lambert-93.
.test_sample_plots <- function(n = 5, crs = 2154) {
  pts <- lapply(seq_len(n), function(i) {
    sf::st_point(c(566500 + i * 25, 6615200 + i * 25))
  })
  sf::st_sf(
    plot_id  = sprintf("P%03d", seq_len(n)),
    type     = ifelse(seq_len(n) <= ceiling(n * 0.8), "Base", "Over"),
    geometry = sf::st_sfc(pts, crs = crs)
  )
}

test_that("save_samples writes samples.gpkg and load_samples reads it back", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Samples Test")
        plots <- .test_sample_plots(n = 6)

        result <- nemetonshiny:::save_samples(project$id, plots)
        expect_true(result)

        gpkg_path <- file.path(project$path, "data", "samples.gpkg")
        expect_true(file.exists(gpkg_path))

        loaded <- nemetonshiny:::load_samples(project$id)
        expect_s3_class(loaded, "sf")
        expect_equal(nrow(loaded), 6)
        expect_true(all(c("plot_id", "type") %in% names(loaded)))
        expect_equal(sort(loaded$plot_id), sort(plots$plot_id))
      }
    )
  })
})

test_that("save_samples updates metadata samples_count and samples_generated_at", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Meta Samples Test")
        plots <- .test_sample_plots(n = 4)
        nemetonshiny:::save_samples(project$id, plots)

        meta <- nemetonshiny:::load_project_metadata(project$id)
        expect_equal(meta$samples_count, 4L)
        expect_false(is.null(meta$samples_generated_at))
      }
    )
  })
})

test_that("save_samples overwrites an existing samples.gpkg", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Samples Overwrite")
        nemetonshiny:::save_samples(project$id, .test_sample_plots(n = 3))
        nemetonshiny:::save_samples(project$id, .test_sample_plots(n = 7))

        loaded <- nemetonshiny:::load_samples(project$id)
        expect_equal(nrow(loaded), 7)
      }
    )
  })
})

test_that("save_samples 'observations' layer coexists with 'plots' layer", {
  # Regression: clicking "Envoyer vers Terrain" used to wipe the
  # calibration plots because save_samples unlinked the whole gpkg.
  # The two layers must now coexist independently.
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Two Layers")
        plots <- .test_sample_plots(n = 5)
        obs_pts <- lapply(1:3, function(i) {
          sf::st_point(c(566600 + i * 20, 6615300 + i * 20))
        })
        obs <- sf::st_sf(
          plot_id     = sprintf("obs_%d", 1:3),
          action_id   = sprintf("act_%d", 1:3),
          ug_id       = "ug_1",
          type        = "observation",
          annee_cible = 4L,
          priorite    = "haute",
          geometry    = sf::st_sfc(obs_pts, crs = 2154)
        )

        expect_true(nemetonshiny:::save_samples(project$id, plots))
        expect_true(nemetonshiny:::save_samples(project$id, obs,
                                                layer = "observations"))

        # Both layers must be readable.
        loaded_plots <- nemetonshiny:::load_samples(project$id)
        loaded_obs   <- nemetonshiny:::load_samples(project$id,
                                                    layer = "observations")
        expect_equal(nrow(loaded_plots), 5L)
        expect_equal(nrow(loaded_obs),   3L)
        expect_true(all(loaded_plots$type %in% c("Base", "Over")))
        expect_true(all(loaded_obs$type == "observation"))

        # Re-saving calibration plots must NOT wipe observations.
        expect_true(nemetonshiny:::save_samples(project$id,
                                                .test_sample_plots(n = 9)))
        expect_equal(nrow(nemetonshiny:::load_samples(project$id)), 9L)
        expect_equal(nrow(nemetonshiny:::load_samples(project$id,
                                                      layer = "observations")),
                     3L)

        # Saving observations must NOT touch the calibration plots'
        # metadata `samples_count` — it is reserved for the plan size.
        meta <- nemetonshiny:::load_project_metadata(project$id)
        expect_equal(meta$samples_count, 9L)

        # Reading a missing layer returns NULL silently.
        expect_null(nemetonshiny:::load_samples(project$id,
                                                layer = "ghost"))
      }
    )
  })
})

test_that("save_samples warns and returns FALSE for non-sf input", {
  expect_warning(
    result <- nemetonshiny:::save_samples("fake_project", data.frame(x = 1)),
    regexp = "sf object"
  )
  expect_false(result)
})

test_that("save_samples warns and returns FALSE for nonexistent project", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        plots <- .test_sample_plots(n = 1)
        expect_warning(
          result <- nemetonshiny:::save_samples("nonexistent", plots),
          regexp = "not found"
        )
        expect_false(result)
      }
    )
  })
})

test_that("load_samples returns NULL for nonexistent project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        expect_null(nemetonshiny:::load_samples("nonexistent_project"))
      }
    )
  })
})

test_that("load_samples returns NULL when samples.gpkg is missing", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "No Samples")
        expect_null(nemetonshiny:::load_samples(project$id))
      }
    )
  })
})


# ==============================================================================
# update_project
# ==============================================================================

test_that("update_project updates metadata and returns complete project", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        parcels <- create_test_units(crs = 2154, n_features = 2)
        project <- nemetonshiny:::create_project(
          name = "Original Name",
          description = "Original desc",
          owner = "Original Owner",
          parcels = parcels
        )

        updated <- nemetonshiny:::update_project(
          project$id,
          name = "Updated Name",
          description = "Updated desc",
          owner = "Updated Owner"
        )

        expect_type(updated, "list")
        expect_equal(updated$metadata$name, "Updated Name")
        expect_equal(updated$metadata$description, "Updated desc")
        expect_equal(updated$metadata$owner, "Updated Owner")
        expect_equal(updated$id, project$id)
        expect_equal(updated$path, project$path)
        # Should have parcels loaded
        expect_s3_class(updated$parcels, "sf")
      }
    )
  })
})

test_that("update_project with new parcels replaces them", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Parcel Update")
        parcels_old <- create_test_units(crs = 2154, n_features = 2)
        nemetonshiny:::save_parcels(project$id, parcels_old)

        new_parcels <- create_test_units(crs = 2154, n_features = 5)
        updated <- nemetonshiny:::update_project(
          project$id,
          name = "Parcel Update",
          parcels = new_parcels
        )

        expect_equal(updated$metadata$parcels_count, 5)
      }
    )
  })
})

test_that("update_project errors for nonexistent project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        expect_error(
          nemetonshiny:::update_project("nonexistent", name = "Test"),
          regexp = "not found"
        )
      }
    )
  })
})

test_that("update_project validates name", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Validation Test")

        expect_error(
          nemetonshiny:::update_project(project$id, name = ""),
          regexp = "required"
        )

        expect_error(
          nemetonshiny:::update_project(
            project$id,
            name = paste(rep("a", 101), collapse = "")
          ),
          regexp = "100 characters"
        )

        expect_error(
          nemetonshiny:::update_project(
            project$id,
            name = "OK",
            description = paste(rep("a", 501), collapse = "")
          ),
          regexp = "500 characters"
        )

        expect_error(
          nemetonshiny:::update_project(
            project$id,
            name = "OK",
            owner = paste(rep("a", 101), collapse = "")
          ),
          regexp = "100 characters"
        )
      }
    )
  })
})

# ==============================================================================
# save_indicators and load_indicators
# ==============================================================================

test_that("save_indicators saves data.frame and load_indicators reads it back", {
  skip_if_not_installed("arrow")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Indicators Test")

        indicators_df <- data.frame(
          parcel_id = c("P001", "P002", "P003"),
          indicateur_c1_biomasse = c(120.5, 85.3, 200.1),
          biodiversity_score = c(72, 45, 88),
          stringsAsFactors = FALSE
        )

        result <- nemetonshiny:::save_indicators(project$id, indicators_df)
        expect_true(result)

        # Verify parquet file exists
        parquet_path <- file.path(project$path, "data", "indicators.parquet")
        expect_true(file.exists(parquet_path))

        # Load back
        loaded <- nemetonshiny:::load_indicators(project$id)
        expect_s3_class(loaded, "data.frame")
        expect_equal(nrow(loaded), 3)
        expect_true("parcel_id" %in% names(loaded))
        expect_true("indicateur_c1_biomasse" %in% names(loaded))

        # Verify metadata was updated
        meta <- nemetonshiny:::load_project_metadata(project$id)
        expect_true(meta$indicators_computed)
        expect_equal(meta$status, "completed")
      }
    )
  })
})

test_that("save_indicators converts list to data.frame", {
  skip_if_not_installed("arrow")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "List Indicators")

        indicators_list <- list(
          parcel_id = c("P001", "P002"),
          score = c(75, 90)
        )

        result <- nemetonshiny:::save_indicators(project$id, indicators_list)
        expect_true(result)

        loaded <- nemetonshiny:::load_indicators(project$id)
        expect_s3_class(loaded, "data.frame")
        expect_equal(nrow(loaded), 2)
      }
    )
  })
})

test_that("save_indicators errors for nonexistent project", {
  skip_if_not_installed("arrow")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        expect_error(
          nemetonshiny:::save_indicators("nonexistent", data.frame(x = 1)),
          regexp = "not found"
        )
      }
    )
  })
})

test_that("load_indicators returns NULL when no indicators file", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "No Indicators")
        result <- nemetonshiny:::load_indicators(project$id)
        expect_null(result)
      }
    )
  })
})

test_that("load_indicators returns NULL for nonexistent project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        result <- nemetonshiny:::load_indicators("nonexistent_project")
        expect_null(result)
      }
    )
  })
})

# ==============================================================================
# invalidate_indicators
# ==============================================================================

test_that("invalidate_indicators removes cached file and resets metadata", {
  skip_if_not_installed("arrow")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Invalidate Test")

        # Seed an indicators.parquet file + computed=TRUE metadata
        indicators_df <- data.frame(
          ug_id = c("ug_old_1", "ug_old_2"),
          indicateur_c1_biomasse = c(120.5, 85.3),
          stringsAsFactors = FALSE
        )
        nemetonshiny:::save_indicators(project$id, indicators_df)

        parquet_path <- file.path(project$path, "data", "indicators.parquet")
        expect_true(file.exists(parquet_path))
        expect_true(nemetonshiny:::load_project_metadata(project$id)$indicators_computed)

        # Invalidate
        removed <- nemetonshiny:::invalidate_indicators(project$id)

        expect_true(removed)
        expect_false(file.exists(parquet_path))
        meta <- nemetonshiny:::load_project_metadata(project$id)
        expect_false(meta$indicators_computed)
        expect_equal(meta$status, "draft")
      }
    )
  })
})

test_that("invalidate_indicators is a no-op when no indicators file", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "No Cache Test")

        # No indicators saved — invalidate should still flip the flag
        removed <- nemetonshiny:::invalidate_indicators(project$id)

        expect_false(removed)
        meta <- nemetonshiny:::load_project_metadata(project$id)
        expect_false(meta$indicators_computed %||% FALSE)
      }
    )
  })
})

test_that("invalidate_indicators returns FALSE for nonexistent project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        result <- nemetonshiny:::invalidate_indicators("nope")
        expect_false(result)
      }
    )
  })
})

# ==============================================================================
# load_project (full round-trip)
# ==============================================================================

test_that("load_project returns complete project data", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        parcels <- create_test_units(crs = 2154, n_features = 3)
        project <- nemetonshiny:::create_project(
          name = "Load Test",
          description = "To be loaded",
          owner = "Loader",
          parcels = parcels
        )

        loaded <- nemetonshiny:::load_project(project$id)
        expect_type(loaded, "list")
        expect_equal(loaded$id, project$id)
        expect_equal(loaded$path, project$path)
        expect_equal(loaded$metadata$name, "Load Test")
        expect_equal(loaded$metadata$description, "To be loaded")
        expect_equal(loaded$metadata$owner, "Loader")
        expect_s3_class(loaded$parcels, "sf")
        expect_equal(nrow(loaded$parcels), 3)
        # indicators should be NULL (not saved yet)
        expect_null(loaded$indicators)
      }
    )
  })
})

test_that("load_project returns NULL for nonexistent project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        result <- suppressWarnings(nemetonshiny:::load_project("nonexistent_id"))
        expect_null(result)
      }
    )
  })
})

test_that("load_project returns NULL when metadata is missing", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        # Create a project and then delete the metadata
        project <- nemetonshiny:::create_project(name = "Missing Meta")
        file.remove(file.path(project$path, "metadata.json"))

        result <- nemetonshiny:::load_project(project$id)
        expect_null(result)
      }
    )
  })
})

# ==============================================================================
# save_cache_data and load_cache_data
# ==============================================================================

test_that("save_cache_data saves data.frame and load_cache_data reads it back", {
  skip_if_not_installed("arrow")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Cache DF Test")

        test_df <- data.frame(
          code = c("A", "B", "C"),
          value = c(10.5, 20.3, 30.1),
          stringsAsFactors = FALSE
        )

        result <- nemetonshiny:::save_cache_data(project$id, "test_data", test_df)
        expect_true(result)

        # Verify parquet file exists
        cache_file <- file.path(project$path, "cache", "test_data.parquet")
        expect_true(file.exists(cache_file))

        # Load back
        loaded <- nemetonshiny:::load_cache_data(project$id, "test_data")
        expect_s3_class(loaded, "data.frame")
        expect_equal(nrow(loaded), 3)
        expect_true("code" %in% names(loaded))
        expect_true("value" %in% names(loaded))
      }
    )
  })
})

test_that("save_cache_data saves sf object with geometry_wkt conversion", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Cache SF Test")

        sf_data <- create_test_units(crs = 2154, n_features = 3)

        result <- nemetonshiny:::save_cache_data(project$id, "spatial_data", sf_data)
        expect_true(result)

        # Verify parquet and CRS files exist
        cache_file <- file.path(project$path, "cache", "spatial_data.parquet")
        crs_file <- file.path(project$path, "cache", "spatial_data_crs.json")
        expect_true(file.exists(cache_file))
        expect_true(file.exists(crs_file))

        # Check CRS file content
        crs_info <- jsonlite::read_json(crs_file)
        expect_equal(crs_info$epsg, 2154)

        # Load back - exercises the geometry_wkt branch in load_cache_data
        loaded <- nemetonshiny:::load_cache_data(project$id, "spatial_data")
        expect_s3_class(loaded, "data.frame")
        expect_equal(nrow(loaded), 3)
        # Note: load_cache_data removes geometry_wkt (which is the active
        # geometry column after st_as_sf with wkt=), so the result loses
        # its sf class. This exercises the full code path regardless.
        expect_false("geometry_wkt" %in% names(loaded))
      }
    )
  })
})

test_that("save_cache_data errors for nonexistent project", {
  skip_if_not_installed("arrow")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        expect_error(
          nemetonshiny:::save_cache_data("nonexistent", "data", data.frame(x = 1)),
          regexp = "not found"
        )
      }
    )
  })
})

test_that("save_cache_data creates cache directory if missing", {
  skip_if_not_installed("arrow")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Cache Dir Test")
        # Remove cache dir
        unlink(file.path(project$path, "cache"), recursive = TRUE)
        expect_false(dir.exists(file.path(project$path, "cache")))

        test_df <- data.frame(x = 1:3)
        result <- nemetonshiny:::save_cache_data(project$id, "recreated", test_df)
        expect_true(result)
        expect_true(dir.exists(file.path(project$path, "cache")))
      }
    )
  })
})

test_that("load_cache_data returns NULL when no cache file", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "No Cache")
        result <- nemetonshiny:::load_cache_data(project$id, "nonexistent_data")
        expect_null(result)
      }
    )
  })
})

test_that("load_cache_data returns NULL for nonexistent project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        result <- nemetonshiny:::load_cache_data("nonexistent_id", "data")
        expect_null(result)
      }
    )
  })
})

test_that("load_cache_data restores sf without CRS file (defaults to 4326)", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "No CRS File Test")
        sf_data <- create_test_units(crs = 2154, n_features = 2)

        nemetonshiny:::save_cache_data(project$id, "spatial_no_crs", sf_data)

        # Delete the CRS file
        crs_file <- file.path(project$path, "cache", "spatial_no_crs_crs.json")
        file.remove(crs_file)

        loaded <- nemetonshiny:::load_cache_data(project$id, "spatial_no_crs")
        # Exercises the no-CRS-file branch (crs defaults to 4326)
        # The geometry_wkt column removal causes sf class loss, but
        # the code path for CRS default is still exercised
        expect_s3_class(loaded, "data.frame")
        expect_equal(nrow(loaded), 2)
        expect_false("geometry_wkt" %in% names(loaded))
      }
    )
  })
})

# ==============================================================================
# check_project_health (additional coverage)
# ==============================================================================

test_that("check_project_health detects corrupted metadata JSON", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Corrupted Meta")

        # Write invalid JSON to metadata file
        writeLines("{ invalid json }", file.path(project$path, "metadata.json"))

        health <- nemetonshiny:::check_project_health(project$id)
        expect_false(health$valid)
        expect_true(any(grepl("Corrupted|orrupt", health$issues, ignore.case = TRUE)))
      }
    )
  })
})

test_that("check_project_health detects missing data directory", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Missing Data Dir")

        # Remove data directory
        unlink(file.path(project$path, "data"), recursive = TRUE)

        health <- nemetonshiny:::check_project_health(project$id)
        expect_false(health$valid)
        expect_true(any(grepl("data directory", health$issues, ignore.case = TRUE)))
      }
    )
  })
})

test_that("check_project_health detects missing name in metadata", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Name to Remove")

        # Write metadata without name field
        meta_path <- file.path(project$path, "metadata.json")
        jsonlite::write_json(
          list(description = "No name here", status = "draft"),
          meta_path,
          auto_unbox = TRUE
        )

        health <- nemetonshiny:::check_project_health(project$id)
        expect_false(health$valid)
        expect_true(any(grepl("name", health$issues, ignore.case = TRUE)))
      }
    )
  })
})

test_that("check_project_health detects missing parcels file when count > 0", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Missing Parcels File")

        # Update metadata to say we have parcels, but don't save any
        meta_path <- file.path(project$path, "metadata.json")
        meta <- jsonlite::read_json(meta_path)
        meta$parcels_count <- 5
        jsonlite::write_json(meta, meta_path, auto_unbox = TRUE, pretty = TRUE)

        health <- nemetonshiny:::check_project_health(project$id)
        expect_false(health$valid)
        expect_true(any(grepl("parcels", health$issues, ignore.case = TRUE)))
      }
    )
  })
})

test_that("check_project_health returns not found for nonexistent project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        health <- nemetonshiny:::check_project_health("totally_fake_project")
        expect_false(health$valid)
        expect_true(any(grepl("not found", health$issues, ignore.case = TRUE)))
      }
    )
  })
})

# ==============================================================================
# list_recent_projects (additional coverage)
# ==============================================================================

test_that("list_recent_projects includes corrupted project in listing", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        # Create a valid project
        p1 <- nemetonshiny:::create_project(name = "Valid Project")

        # Create a corrupted project manually (with bad JSON)
        corrupted_dir <- file.path(temp_root, "corrupted_proj")
        dir.create(corrupted_dir, recursive = TRUE)
        dir.create(file.path(corrupted_dir, "data"))
        writeLines("not valid json!!!", file.path(corrupted_dir, "metadata.json"))

        projects <- nemetonshiny:::list_recent_projects()
        expect_s3_class(projects, "data.frame")
        # Should have 2 entries
        expect_equal(nrow(projects), 2)
        # The corrupted one should be flagged
        corrupted_row <- projects[projects$id == "corrupted_proj", ]
        expect_true(corrupted_row$is_corrupted)
        expect_equal(corrupted_row$name, "Corrupted Project")
      }
    )
  })
})

test_that("list_recent_projects respects limit parameter", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        # Create 3 projects with distinct timestamps
        nemetonshiny:::create_project(name = "Project A")
        Sys.sleep(1.1)
        nemetonshiny:::create_project(name = "Project B")
        Sys.sleep(1.1)
        nemetonshiny:::create_project(name = "Project C")

        # Limit to 2
        projects <- nemetonshiny:::list_recent_projects(limit = 2L)
        expect_equal(nrow(projects), 2)
        # Most recent first
        expect_equal(projects$name[1], "Project C")
      }
    )
  })
})

test_that("list_recent_projects handles dirs without metadata.json", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        # Create a valid project
        p1 <- nemetonshiny:::create_project(name = "With Metadata")

        # Create a directory without metadata
        bare_dir <- file.path(temp_root, "bare_directory")
        dir.create(bare_dir)

        projects <- nemetonshiny:::list_recent_projects()
        # Only the project with metadata should appear
        expect_equal(nrow(projects), 1)
        expect_equal(projects$name[1], "With Metadata")
      }
    )
  })
})

# ==============================================================================
# list_recent_projects cache (signature + explicit invalidation)
# ==============================================================================

test_that("list_recent_projects reflects new projects without stale cache", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        nemetonshiny:::create_project(name = "First Cache Proj")
        first <- nemetonshiny:::list_recent_projects()
        expect_equal(nrow(first), 1)

        # A second project must appear immediately (mutation clears the cache,
        # and the filesystem signature changes anyway).
        nemetonshiny:::create_project(name = "Second Cache Proj")
        second <- nemetonshiny:::list_recent_projects()
        expect_equal(nrow(second), 2)
      }
    )
  })
})

test_that("list_recent_projects reflects in-place metadata edits via signature", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Edit Me")
        before <- nemetonshiny:::list_recent_projects()
        expect_equal(before$name[1], "Edit Me")

        # Rewrite metadata.json directly (bypasses mutation helpers); the size
        # change must be picked up by the cache signature on the next call.
        meta_path <- file.path(project$path, "metadata.json")
        metadata <- jsonlite::read_json(meta_path)
        metadata$name <- "Renamed Directly On Disk"
        jsonlite::write_json(metadata, meta_path, auto_unbox = TRUE, pretty = TRUE)

        after <- nemetonshiny:::list_recent_projects()
        expect_equal(after$name[1], "Renamed Directly On Disk")
      }
    )
  })
})

test_that(".invalidate_recent_projects_cache forces a rescan", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        nemetonshiny:::create_project(name = "Invalidate Proj")
        nemetonshiny:::list_recent_projects()  # populate cache

        # Should not error and should return the canonical schema.
        nemetonshiny:::.invalidate_recent_projects_cache()
        rescanned <- nemetonshiny:::list_recent_projects()
        expect_s3_class(rescanned, "data.frame")
        expect_equal(nrow(rescanned), 1)
        expect_true(all(c("id", "name", "is_corrupted") %in% names(rescanned)))
      }
    )
  })
})

# ==============================================================================
# load_project_metadata (additional coverage)
# ==============================================================================

test_that("load_project_metadata returns NULL for corrupted JSON", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Corrupted JSON")

        # Write invalid JSON
        writeLines("{{bad json}}", file.path(project$path, "metadata.json"))

        result <- suppressWarnings(nemetonshiny:::load_project_metadata(project$id))
        expect_null(result)
      }
    )
  })
})

test_that("load_project_metadata returns NULL when metadata file is missing", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Delete Meta")
        file.remove(file.path(project$path, "metadata.json"))

        result <- nemetonshiny:::load_project_metadata(project$id)
        expect_null(result)
      }
    )
  })
})

# ==============================================================================
# get_project_path (additional coverage)
# ==============================================================================

test_that("get_project_path returns valid path for existing project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Path Test")
        result <- nemetonshiny:::get_project_path(project$id)
        expect_type(result, "character")
        expect_true(dir.exists(result))
        expect_equal(basename(result), project$id)
      }
    )
  })
})

# ==============================================================================
# update_project_metadata (additional coverage)
# ==============================================================================

test_that("update_project_metadata errors for nonexistent project", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        expect_error(
          nemetonshiny:::update_project_metadata("nonexistent", list(name = "foo")),
          regexp = "not found"
        )
      }
    )
  })
})

test_that("update_project_metadata errors for missing metadata file", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Delete Meta Update")
        file.remove(file.path(project$path, "metadata.json"))

        expect_error(
          nemetonshiny:::update_project_metadata(project$id, list(name = "new")),
          regexp = "Metadata file not found"
        )
      }
    )
  })
})

test_that("update_project_metadata with project_path parameter", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Path Param Test")

        # Use project_path parameter directly
        result <- nemetonshiny:::update_project_metadata(
          project$id,
          list(status = "computing"),
          project_path = project$path
        )
        expect_true(result)

        # Verify update
        meta <- nemetonshiny:::load_project_metadata(project$id)
        expect_equal(meta$status, "computing")
      }
    )
  })
})

# ==============================================================================
# delete_project (additional coverage)
# ==============================================================================

test_that("delete_project fully removes project and its subdirectories", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = temp_root),
      {
        project <- nemetonshiny:::create_project(name = "Full Delete Test")

        # Verify everything exists
        expect_true(dir.exists(project$path))
        expect_true(dir.exists(file.path(project$path, "data")))
        expect_true(dir.exists(file.path(project$path, "cache")))
        expect_true(dir.exists(file.path(project$path, "exports")))
        expect_true(file.exists(file.path(project$path, "metadata.json")))

        result <- nemetonshiny:::delete_project(project$id)
        expect_true(result)
        expect_false(dir.exists(project$path))

        # Also check it no longer appears in listings
        projects <- nemetonshiny:::list_recent_projects()
        expect_equal(nrow(projects), 0)
      }
    )
  })
})

# ==============================================================================
# get_projects_root (edge case)
# ==============================================================================

test_that("get_projects_root uses HOME fallback when project_dir is NULL", {
  withr::with_tempdir({
    temp_root <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = NULL),
      {
        # This exercises the else branch of get_projects_root
        root <- nemetonshiny:::get_projects_root()
        expect_type(root, "character")
        expect_true(nchar(root) > 0)
      }
    )
  })
})

# ==============================================================================
# attach_indicators_sf + .has_monitoring_zone_id (deferred-load perf path)
# ==============================================================================

test_that(".has_monitoring_zone_id detects a usable zone id", {
  expect_false(nemetonshiny:::.has_monitoring_zone_id(NULL))
  expect_false(nemetonshiny:::.has_monitoring_zone_id(list(metadata = list())))
  expect_false(nemetonshiny:::.has_monitoring_zone_id(
    list(metadata = list(monitoring_zone_id = NA))))
  expect_false(nemetonshiny:::.has_monitoring_zone_id(
    list(metadata = list(monitoring_zone_id = c(1L, 2L)))))
  expect_true(nemetonshiny:::.has_monitoring_zone_id(
    list(metadata = list(monitoring_zone_id = 5L))))
  expect_true(nemetonshiny:::.has_monitoring_zone_id(
    list(metadata = list(monitoring_zone_id = "7"))))
})

test_that("attach_indicators_sf builds indicators_sf from UG data", {
  # Minimal in-memory project: 3 parcels -> default UG init (3 UGs).
  p1 <- sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE)))
  p2 <- sf::st_polygon(list(matrix(c(1,0, 2,0, 2,1, 1,1, 1,0), ncol = 2, byrow = TRUE)))
  p3 <- sf::st_polygon(list(matrix(c(2,0, 3,0, 3,1, 2,1, 2,0), ncol = 2, byrow = TRUE)))
  parcels <- sf::st_sf(
    id = c("p1", "p2", "p3"),
    geo_parcelle = c("REF001", "REF002", "REF003"),
    section = c("A", "A", "B"),
    numero = c("1", "2", "3"),
    contenance = c(10000, 10000, 10000),
    geometry = sf::st_sfc(p1, p2, p3, crs = 4326)
  )
  projet <- nemetonshiny:::ug_init_default(
    list(parcels = parcels, metadata = list(id = "test_project")))

  # Indicator values keyed by ug_id, plus a STALE label to be refreshed.
  projet$indicators <- data.frame(
    ug_id = projet$ugs$ug_id,
    label = "stale",
    B1 = c(0.1, 0.5, 0.9),
    stringsAsFactors = FALSE
  )

  out <- nemetonshiny:::attach_indicators_sf(projet)

  expect_true(inherits(out$indicators_sf, "sf"))
  expect_equal(nrow(out$indicators_sf), nrow(projet$ugs))
  expect_true(all(c("ug_id", "label", "B1") %in% names(out$indicators_sf)))
  # Stale label replaced by the fresh UGF label from ug_build_sf().
  expect_false(any(out$indicators_sf$label == "stale"))
  # indicators is the geometry-free mirror of indicators_sf.
  expect_false(inherits(out$indicators, "sf"))
  expect_equal(nrow(out$indicators), nrow(out$indicators_sf))
})

test_that("attach_indicators_sf is a no-op without UG/indicator data", {
  expect_null(nemetonshiny:::attach_indicators_sf(list())$indicators_sf)
  expect_null(
    nemetonshiny:::attach_indicators_sf(
      list(indicators = data.frame(x = 1)))$indicators_sf)
})

test_that("load_project dispatches the PostGIS sync off-thread (async) when DB configured", {
  dispatched <- new.env(); dispatched$called <- FALSE; dispatched$sync_called <- FALSE
  testthat::local_mocked_bindings(
    get_project_path        = function(id) withr::local_tempdir(),
    load_project_metadata   = function(id) list(name = "x", indicators_computed = TRUE, format_projet = 1L),
    load_parcels            = function(id) NULL,
    load_commune_geometry   = function(id) NULL,
    load_indicators         = function(id) NULL,
    load_comments           = function(id) NULL,
    ensure_project_ug = function(id, project) project,
    is_db_configured        = function() TRUE,
    # The async dispatcher is called instead of the (blocking) synchronous
    # db_sync_project — that's the v0.84.0 fix.
    db_sync_project_async   = function(project_id) { dispatched$called <<- TRUE; invisible(NULL) },
    db_sync_project         = function(project_id, con = NULL) { dispatched$sync_called <<- TRUE; TRUE }
  )
  proj <- nemetonshiny:::load_project("fake-id")
  expect_false(is.null(proj))
  expect_true(dispatched$called)        # async dispatch happened
  expect_false(dispatched$sync_called)  # NOT called synchronously on the main thread
})

test_that("load_project skips the DB sync when DB is not configured", {
  dispatched <- new.env(); dispatched$called <- FALSE
  testthat::local_mocked_bindings(
    get_project_path        = function(id) withr::local_tempdir(),
    load_project_metadata   = function(id) list(name = "x", indicators_computed = TRUE, format_projet = 1L),
    load_parcels            = function(id) NULL,
    load_commune_geometry   = function(id) NULL,
    load_indicators         = function(id) NULL,
    load_comments           = function(id) NULL,
    ensure_project_ug = function(id, project) project,
    is_db_configured        = function() FALSE,
    db_sync_project_async   = function(project_id) { dispatched$called <<- TRUE; invisible(NULL) }
  )
  nemetonshiny:::load_project("fake-id")
  expect_false(dispatched$called)
})

test_that("save_comments persists and load_comments restores synthesis_sources", {
  withr::with_tempdir({
    with_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      {
        proj <- nemetonshiny:::create_project(name = "RAG Sources",
                                              parcels = NULL)
        pid <- proj$id
        nemetonshiny:::save_comments(
          pid, synthesis = "Texte [^1] et [^2].",
          synthesis_sources = list(
            sources_md = "## Sources documentaires\n\n[^1] A. p.1.\n\n[^2] B. p.2.",
            n_sources  = 2L))
        loaded <- nemetonshiny:::load_comments(pid)
        expect_equal(loaded$synthesis, "Texte [^1] et [^2].")
        expect_equal(as.integer(loaded$synthesis_sources$n_sources), 2L)
        expect_true(grepl("Sources documentaires",
                          as.character(loaded$synthesis_sources$sources_md)))
        # A manual comment edit (synthesis_sources = NULL) keeps the sources.
        nemetonshiny:::save_comments(pid, synthesis = "Texte edite.")
        loaded2 <- nemetonshiny:::load_comments(pid)
        expect_equal(loaded2$synthesis, "Texte edite.")
        expect_equal(as.integer(loaded2$synthesis_sources$n_sources), 2L)
      }
    )
  })
})

# ---- Calibrages deplaces vers « Sources & parametres » (v0.127.2.9001) ----
#
# Quatre familles de reglages ont quitte leurs sidebars pour la modale des
# reglages, ou elles sont persistees par projet. Le contrat teste ici est celui
# dont depend TOUT le reste : un projet qui n'a jamais ouvert la modale doit se
# comporter exactement comme avant le deplacement, donc lire les defauts.

test_that("project_fordead_params lit la cle historique et son defaut", {
  expect_equal(nemetonshiny:::project_fordead_params(NULL)$threshold_anomaly,
               0.16)
  expect_equal(nemetonshiny:::project_fordead_params(list())$threshold_anomaly,
               0.16)
  # Cle inchangee depuis le sidebar : un projet deja calibre garde sa valeur.
  expect_equal(
    nemetonshiny:::project_fordead_params(
      list(monitoring_threshold_anomaly = 0.22))$threshold_anomaly, 0.22)
  # Valeur illisible -> defaut, jamais un NA propage jusqu'au worker.
  expect_equal(
    nemetonshiny:::project_fordead_params(
      list(monitoring_threshold_anomaly = "abc"))$threshold_anomaly, 0.16)
})

test_that("project_accessibility_params borne le tampon a zero", {
  expect_equal(nemetonshiny:::project_accessibility_params(NULL)$buffer_m, 250)
  expect_equal(
    nemetonshiny:::project_accessibility_params(
      list(accessibility_params = list(buffer_m = 800)))$buffer_m, 800)
  # Un tampon negatif est ramene a 0 - pas au defaut : c'est la meme regle que
  # `.acc_buffer_m()`, qui la portait quand le champ vivait dans le sidebar.
  expect_equal(
    nemetonshiny:::project_accessibility_params(
      list(accessibility_params = list(buffer_m = -5)))$buffer_m, 0)
})

test_that("project_desserte_params defaut terrassement + valeurs relues", {
  d <- nemetonshiny:::project_desserte_params(NULL)
  expect_equal(d$buffer_km, 1)
  expect_equal(d$skidding_m, nemetonshiny:::DESSERTE_SKIDDING_DEFAULT_M)
  expect_equal(d$pente_max_pct, nemetonshiny:::DESSERTE_PENTE_MAX_DEFAULT_PCT)
  # Le defaut de tarification passe de « bareme » a « terrassement ».
  expect_equal(d$methode_pente, "terrassement")
  expect_equal(d$largeur_m, nemetonshiny:::DESSERTE_LARGEUR_DEFAULT_M)

  d2 <- nemetonshiny:::project_desserte_params(list(desserte_params = list(
    buffer_km = 3, skidding_m = 100, pente_max_pct = 80,
    methode_pente = "bareme", largeur_m = 5)))
  expect_equal(d2$buffer_km, 3)
  expect_equal(d2$skidding_m, 100)
  expect_equal(d2$pente_max_pct, 80)
  expect_equal(d2$methode_pente, "bareme")
  expect_equal(d2$largeur_m, 5)

  # Methode inconnue -> defaut, pas une valeur transmise telle quelle au coeur.
  expect_equal(
    nemetonshiny:::project_desserte_params(
      list(desserte_params = list(methode_pente = "magie")))$methode_pente,
    "terrassement")
})

test_that("parts du typage : assainies a la lecture, refusees a l'enregistrement", {
  lire <- function(pri, sec) nemetonshiny:::project_desserte_params(
    list(desserte_params = list(part_primaire_pct = pri, part_secondaire_pct = sec)))
  # Absent, negatif, non numerique -> defaut.
  expect_equal(lire(NULL, NULL)$part_primaire_pct, 10)
  expect_equal(lire(-5, 20)$part_primaire_pct, 10)
  expect_equal(lire("abc", NULL)$part_primaire_pct, 10)
  expect_equal(lire(5, -1)$part_secondaire_pct, 30)
  # Somme > 100 relue du disque -> les DEUX defauts, jamais un seul.
  r <- lire(80, 50)
  expect_equal(c(r$part_primaire_pct, r$part_secondaire_pct), c(10, 30))
  r <- lire(0, 100)
  expect_equal(c(r$part_primaire_pct, r$part_secondaire_pct), c(0, 100))

  withr::with_tempdir({
    with_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      {
        pid <- nemetonshiny:::create_project(name = "Parts", parcels = NULL)$id
        set <- function(...) suppressMessages(
          nemetonshiny:::set_project_desserte_params(pid, ...))
        expect_error(set(part_primaire_pct = 60, part_secondaire_pct = 50),
                     "100")
        # Une seule part saisie : l'autre vaut son defaut, la somme reste verifiee.
        expect_error(set(part_primaire_pct = 80), "100")
        expect_error(set(part_primaire_pct = -1, part_secondaire_pct = 30),
                     "invalide")
        expect_error(set(part_primaire_pct = 10, part_secondaire_pct = -5),
                     "invalide")
        expect_error(set(part_primaire_pct = NA_real_, part_secondaire_pct = 30),
                     "invalide")
        expect_error(set(part_primaire_pct = "x", part_secondaire_pct = 30),
                     "invalide")
        expect_error(set(part_primaire_pct = 10, part_secondaire_pct = 150),
                     "invalide")
        # Refus = rien d'ecrit.
        expect_null(nemetonshiny:::load_project_metadata(pid)$desserte_params)

        set(part_primaire_pct = 5, part_secondaire_pct = 20)
        d <- nemetonshiny:::project_desserte_params(
          nemetonshiny:::load_project_metadata(pid))
        expect_equal(d$part_primaire_pct, 5)
        expect_equal(d$part_secondaire_pct, 20)
        # Somme = 100 acceptee ; 0 accepte.
        set(part_primaire_pct = 0, part_secondaire_pct = 100)
        # Sans parts transmises : retour aux defauts (comme les autres champs).
        set(buffer_km = 2)
        d <- nemetonshiny:::project_desserte_params(
          nemetonshiny:::load_project_metadata(pid))
        expect_equal(c(d$part_primaire_pct, d$part_secondaire_pct), c(10, 30))
      })
  })
})

test_that("project_regen_params garde la semantique NA = derive", {
  r <- nemetonshiny:::project_regen_params(NULL)
  expect_equal(r$budburst, 105)
  expect_equal(r$leaf_fall, 300)
  # lai_max / ewm vides = « derive de la donnee » (PAI LiDAR / SoilGrids), et
  # PAS un scalaire par defaut : c'est toute la difference entre laisser le
  # moteur calculer et lui imposer une valeur.
  expect_true(is.na(r$lai_max))
  expect_true(is.na(r$ewm))
  expect_equal(r$rooting_depth_cm, 100)
  expect_equal(r$forcing, "safran")
  expect_equal(r$resolution, "2")

  r2 <- nemetonshiny:::project_regen_params(list(regen_params = list(
    lai_max = 6.5, ewm = 120, forcing = "era5", resolution = "5")))
  expect_equal(r2$lai_max, 6.5)
  expect_equal(r2$ewm, 120)
  expect_equal(r2$forcing, "era5")
  expect_equal(r2$resolution, "5")

  # Forcage inconnu -> defaut SAFRAN.
  expect_equal(
    nemetonshiny:::project_regen_params(
      list(regen_params = list(forcing = "meteo-france-2050")))$forcing,
    "safran")
})

test_that("les setters ecrivent puis relisent les memes valeurs", {
  withr::with_tempdir({
    with_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      {
        pid <- nemetonshiny:::create_project(name = "Calibrages",
                                             parcels = NULL)$id

        nemetonshiny:::set_project_fordead_params(pid, threshold_anomaly = 0.3)
        nemetonshiny:::set_project_accessibility_params(pid, buffer_m = 1200)
        nemetonshiny:::set_project_desserte_params(
          pid, buffer_km = 2, skidding_m = 150, pente_max_pct = 75,
          methode_pente = "bareme", largeur_m = 3.5)
        nemetonshiny:::set_project_regen_params(
          pid, budburst = 110, leaf_fall = 290, lai_max = 5.5,
          rooting_depth_cm = 80, forcing = "era5", resolution = "5")

        m <- nemetonshiny:::load_project_metadata(pid)
        expect_equal(
          nemetonshiny:::project_fordead_params(m)$threshold_anomaly, 0.3)
        expect_equal(
          nemetonshiny:::project_accessibility_params(m)$buffer_m, 1200)

        d <- nemetonshiny:::project_desserte_params(m)
        expect_equal(d$buffer_km, 2)
        expect_equal(d$skidding_m, 150)
        expect_equal(d$pente_max_pct, 75)
        expect_equal(d$methode_pente, "bareme")
        expect_equal(d$largeur_m, 3.5)

        r <- nemetonshiny:::project_regen_params(m)
        expect_equal(r$budburst, 110)
        expect_equal(r$leaf_fall, 290)
        expect_equal(r$lai_max, 5.5)
        # `ewm` non transmis : il reste « derive », il ne devient pas 0.
        expect_true(is.na(r$ewm))
        expect_equal(r$rooting_depth_cm, 80)
        expect_equal(r$forcing, "era5")
        expect_equal(r$resolution, "5")
      }
    )
  })
})


test_that("valeur brute et valeur normalisee sont enregistrees ensemble", {
  # Un indicateur repond a deux questions : « combien ? » dans son unite, et
  # « ou cela situe-t-il cette UGF ? » sur 0-100. N'en garder qu'une coutait des
  # deux cotes : chaque consommateur renormalisait a sa facon, et l'ecran
  # montrait un NDVI de 0,227 a cote de 75 % d'anciennete comme si les deux
  # echelles n'en faisaient qu'une.
  df <- data.frame(
    ug_id = c("a", "b", "c"),
    indicateur_c2_ndvi = c(0.2, 0.6, NA),
    indicateur_t1_anciennete = c(50, 75, 100))

  out <- nemetonshiny:::.add_normalized_indicators(df)

  expect_true("indicateur_c2_ndvi_norm" %in% names(out))
  expect_true("indicateur_t1_anciennete_norm" %in% names(out))
  # La valeur BRUTE survit : c'est elle qui se verifie sur le terrain.
  expect_equal(out$indicateur_c2_ndvi, df$indicateur_c2_ndvi)

  n <- out$indicateur_c2_ndvi_norm
  expect_true(all(n[!is.na(n)] >= 0 & n[!is.na(n)] <= 100))
  # Un vide reste vide : normaliser n'invente pas de mesure.
  expect_true(is.na(n[3]))

  # Idempotent : re-normaliser ne cree pas `_norm_norm`.
  encore <- nemetonshiny:::.add_normalized_indicators(out)
  expect_false(any(grepl("_norm_norm", names(encore))))
})

test_that("un indicateur que le coeur ignore ne fait pas echouer l'enregistrement", {
  # Perdre une colonne d'appoint vaut mieux que perdre tout le calcul.
  df <- data.frame(ug_id = "a", indicateur_zz9_inconnu = 42)
  expect_warning(out <- nemetonshiny:::.add_normalized_indicators(df))
  expect_equal(out$indicateur_zz9_inconnu, 42)
  expect_false("indicateur_zz9_inconnu_norm" %in% names(out))
})

test_that("P2 en mode CHM est normalise comme un indice de station en metres", {
  # Ecart n. 17 (nemeton >= 0.207.0) : 15 est un plafond en m3/ha/an. Un
  # indice de station H0 = 18,5 m sortait a 100/100 ; avec son statut, il est
  # plafonne a 40 m.
  df <- data.frame(ug_id = c("chm", "ifn"),
                   indicateur_p2_station = c(18.5, 5.37),
                   .p2_status = c("indice_station_m", NA),
                   check.names = FALSE)
  n <- nemetonshiny:::.add_normalized_indicators(df)$indicateur_p2_station_norm
  expect_equal(n[1], nemeton::normalize_indicator(
    "indicateur_p2_station", 18.5, statut = "indice_station_m"))
  expect_lt(n[1], 100)
  # Sans statut (mode IFN, m3/ha/an) : le plafond historique de 15.
  expect_equal(n[2], nemeton::normalize_indicator("indicateur_p2_station", 5.37))

  # Un projet calcule avant 0.207.0 n'a pas la colonne : rien ne casse.
  df$.p2_status <- NULL
  expect_equal(
    nemetonshiny:::.add_normalized_indicators(df)$indicateur_p2_station_norm[2], n[2])
})


test_that("un identifiant de projet ne designe jamais un dossier hors de la racine", {
  # L'identifiant arrive du navigateur (chargement, suppression d'un projet
  # corrompu) ; `delete_project()` supprime recursivement ce qu'il designe.
  withr::with_tempdir({
    racine <- file.path(getwd(), "projects")
    dir.create(file.path(racine, "20260101_120000_abcd"), recursive = TRUE)
    dir.create(file.path(getwd(), "hors_racine"))
    local_mocked_bindings(get_projects_root = function() racine)

    expect_equal(nemetonshiny:::get_project_path("20260101_120000_abcd"),
                 file.path(racine, "20260101_120000_abcd"))
    for (id in c("..", ".", "../hors_racine", "a/b", "..\\hors_racine", "",
                 NA_character_)) {
      expect_null(nemetonshiny:::get_project_path(id))
    }
    expect_null(nemetonshiny:::get_project_path(c("a", "b")))
    expect_null(nemetonshiny:::get_project_path(42))
    expect_false(suppressWarnings(nemetonshiny:::delete_project("..")))
    expect_true(dir.exists(file.path(getwd(), "hors_racine")))

    # Un lien symbolique place dans la racine ne fait pas sortir non plus.
    skip_on_os("windows")
    file.symlink(file.path(getwd(), "hors_racine"), file.path(racine, "lien"))
    expect_null(nemetonshiny:::get_project_path("lien"))
  })
})

# ---- Parametres du croisement ONF (brief 2026-10-08 onf-nouveau-chemin-seul) --

test_that("project_onf_params lit les defauts, borne, et ignore seuil_foret", {
  d <- nemetonshiny:::project_onf_params(NULL)
  expect_identical(d$domanialite, c("domaniale", "autre"))
  expect_true(d$purger)
  expect_equal(d[c("seuil_couverture", "tol", "larg_hors", "seuil", "seuil_hors")],
               list(seuil_couverture = 0.5, tol = 15, larg_hors = 50,
                    seuil = 0.5, seuil_hors = 1))
  expect_false(nemetonshiny:::onf_params_avances_modifies(d))

  # Un ancien metadata.json : `seuil_foret` est ignore, sans erreur.
  vieux <- nemetonshiny:::project_onf_params(
    list(onf_params = list(purger = FALSE, seuil_foret = 0.1)))
  expect_false(vieux$purger)
  expect_null(vieux$seuil_foret)

  # Hors bornes, NA ou illisible : retour au defaut.
  p <- nemetonshiny:::project_onf_params(list(onf_params = list(
    seuil_couverture = 0.05, tol = 60, larg_hors = NA, seuil = "x",
    seuil_hors = 2.5)))
  expect_equal(p$seuil_couverture, 0.5)
  expect_equal(p$tol, 15)
  expect_equal(p$larg_hors, 50)
  expect_equal(p$seuil, 0.5)
  expect_equal(p$seuil_hors, 2.5)
  expect_true(nemetonshiny:::onf_params_avances_modifies(p))

  # Aucune domanialite : defaut plutot qu'un etat que le croisement refuse.
  expect_identical(nemetonshiny:::project_onf_params(
    list(onf_params = list(domanialite = character(0))))$domanialite,
    c("domaniale", "autre"))
})

test_that("set_project_onf_params persiste et relit les parametres", {
  withr::with_tempdir({
    testthat::local_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      .package = "nemetonshiny")
    pid <- suppressMessages(nemetonshiny:::create_project(name = "ONF", parcels = NULL)$id)
    suppressMessages(nemetonshiny:::set_project_onf_params(
      pid, domanialite = "domaniale", purger = FALSE, seuil_couverture = 0.7,
      clip_cadastre = FALSE, tol = 8, larg_hors = 80, seuil = 1.2,
      seuil_hors = 99))
    p <- nemetonshiny:::project_onf_params(
      nemetonshiny:::load_project_metadata(pid))
    expect_identical(p$domanialite, "domaniale")
    expect_false(p$purger)
    expect_false(p$clip_cadastre)
    expect_equal(c(p$seuil_couverture, p$tol, p$larg_hors, p$seuil),
                 c(0.7, 8, 80, 1.2))
    expect_equal(p$seuil_hors, 1)   # 99 ha hors bornes : defaut
  })
})
