test_that("Object Operations", {
  skip_if_no_token()
  
  upload <- gcs_upload(mtcars, bucket = "blahblahblahfffff", name = "mtcars.csv")
  expect_equal(class(upload), "gcs_objectmeta")
  print(upload)
  del <- gcs_delete_object("mtcars.csv", 
                           bucket = "blahblahblahfffff")
  expect_true(del)
  
  buck <- gcs_get_global_bucket()
  
  bs <- gcs_list_objects(bucket = buck)
  expect_s3_class(bs, "data.frame")
  expect_true(
    all(names(bs) %in% c("name","size","updated"))
  )
  
  bs2 <- gcs_list_objects(bucket = buck, detail = "more")
  expect_s3_class(bs2, "data.frame")
  expect_true(
    all(names(bs2) %in% c("name", 
                          "size", 
                          "bucket", 
                          "contentType", 
                         "timeCreated", 
                         "updated", 
                         "storageClass"))
  )
  
  bs3 <- gcs_list_objects(bucket = buck, detail = "full")
  expect_s3_class(bs3, "data.frame")
  expect_snapshot(names(bs3))
  
  gcs_upload(mtcars, bucket = buck, name="mtcars.csv")
  
  mtcars <- suppressWarnings(gcs_get_object("mtcars.csv", bucket = buck))
  expect_s3_class(mtcars, "data.frame")
  
  mtcars_meta <- gcs_get_object("mtcars.csv", bucket = buck, meta = TRUE)
  expect_equal(mtcars_meta$kind, "storage#object")
  
  copy <-  gcs_copy_object("mtcars.csv","mtcars2.csv", 
                           source_bucket = buck,
                           destination_bucket = buck)
  expect_equal(copy$kind, "storage#object")
  expect_equal(copy$name, "mtcars2.csv")

})

test_that("Compose objects", {
  skip_on_cran()
  skip_if_no_token()
  
  comp <- gcs_compose_objects(c("mtcars.csv","test_mtcars.csv"),
                              destination = "composed_mtcars.csv",
                              bucket = gcs_get_global_bucket())
  expect_equal(comp$kind, "storage#object")
  expect_equal(comp$componentCount, 2)
  
})


test_that("Custom error class [online]", {
  skip_on_cran()
  skip_if_no_token()
  
  err <- tryCatch(gcs_get_object("sdd"), http_404 = function(cc) "404")
  expect_equal(err, "404")
  
  err2 <- tryCatch(gcs_get_object("blah", meta = TRUE), http_404 = function(x) FALSE)
  expect_false(err2)
  
})

test_that("gcs_get_object handles curly braces in object names and paths", {
  captured_path_args <- NULL

  local_mocked_bindings(
    gar_api_generator = function(baseURI,
                                 http_header = "GET",
                                 path_args = NULL,
                                 pars_args = NULL,
                                 customConfig = NULL,
                                 ...) {
      captured_path_args <<- path_args
      function() {
        list(content = list(kind = "storage#object", name = path_args$o))
      }
    }
  )

  obj_name <- "something-something-{ec548a47-cc1c-497b-abcd-1234567890ab}.json"
  expected_encoded <- URLencode(obj_name, reserved = TRUE)

  res <- gcs_get_object(obj_name, bucket = "test-bucket", parseObject = FALSE)
  expect_equal(captured_path_args$o, expected_encoded)
  expect_equal(res$content$name, expected_encoded)

  parsed_res <- gcs_get_object(
    obj_name,
    bucket = "test-bucket",
    parseFunction = function(x) list(name = x$content$name)
  )
  expect_equal(parsed_res$name, expected_encoded)

  gs_url <- paste0("gs://test-bucket/", obj_name)
  gs_res <- gcs_get_object(gs_url, parseObject = FALSE)
  expect_equal(captured_path_args$b, "test-bucket")
  expect_equal(gs_res$content$name, expected_encoded)

  meta_res <- gcs_get_object(obj_name, bucket = "test-bucket", meta = TRUE)
  expect_s3_class(meta_res, "gcs_objectmeta")

  tmp_dir <- tempfile("brace-{dir}-")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
  tmp_file <- file.path(tmp_dir, "out.json")
  writeLines("{}", tmp_file)

  expect_true(
    gcs_get_object(obj_name, bucket = "test-bucket", saveToDisk = tmp_file, overwrite = TRUE)
  )

  old_opts <- options(cli.dynamic = FALSE, cli.unicode = FALSE)
  on.exit(options(old_opts), add = TRUE)
  expr_name <- "prefix-{1 + 1}.json"
  msgs <- capture_messages(
    gcs_get_object(expr_name, bucket = "test-bucket", parseObject = FALSE)
  )
  msg_text <- paste(msgs, collapse = "\n")
  expect_match(msg_text, "prefix-{1 + 1}.json", fixed = TRUE)
  expect_false(grepl("prefix-2.json", msg_text, fixed = TRUE))
})
