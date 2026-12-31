
test_that("the VRT file is created only from the files that end with the extension", {

  dir_tifs = tempfile("tifs")
  dir.create(dir_tifs)
  on.exit(unlink(dir_tifs, recursive = TRUE))

  write_small_tif(file.path(dir_tifs, "tile_a.tif"), xll = 0, yll = 0)
  write_small_tif(file.path(dir_tifs, "tile_b.TIF"), xll = 1, yll = 0)
  writeLines("<PAMDataset/>", file.path(dir_tifs, "tile_a.tif.aux.xml"))
  writeLines("not finished", file.path(dir_tifs, "tile_c.tif.part"))
  writeLines("notes", file.path(dir_tifs, "motif_notes.txt"))

  vrt = file.path(dir_tifs, "mosaic.vrt")
  expect_no_warning(res <- create_VRT_from_dir(dir_tifs = dir_tifs, output_path_VRT = vrt))
  expect_null(res)
  expect_true(file.exists(vrt))

  txt = paste(readLines(vrt), collapse = "\n")
  expect_match(txt, "tile_a.tif", fixed = TRUE)
  expect_match(txt, "tile_b.TIF", fixed = TRUE)
  expect_false(grepl("aux.xml|tif.part|motif_notes", txt))
  expect_match(txt, 'rasterXSize="8"', fixed = TRUE)                    # 2 tiles of 4 columns side by side
})


test_that("the VRT function gives an error if there are no files or if a directory is missing", {

  dir_tifs = tempfile("tifs")
  dir.create(dir_tifs)
  on.exit(unlink(dir_tifs, recursive = TRUE))
  writeLines("notes", file.path(dir_tifs, "motif_notes.txt"))

  expect_error(create_VRT_from_dir(dir_tifs = dir_tifs, output_path_VRT = file.path(dir_tifs, "x.vrt")), "does not include any files of extension")
  expect_error(create_VRT_from_dir(dir_tifs = file.path(dir_tifs, "missing"), output_path_VRT = file.path(dir_tifs, "x.vrt")), "does not exist")

  write_small_tif(file.path(dir_tifs, "tile_a.tif"))
  expect_error(create_VRT_from_dir(dir_tifs = dir_tifs, output_path_VRT = file.path(dir_tifs, "missing", "x.vrt")), "does not exist")
})
