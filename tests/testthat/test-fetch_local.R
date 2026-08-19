test_that("local_fetch_and_ingest ingests a directory that already has the XMLs", {
  with_temp_catalog({
    summary_ <- local_fetch_and_ingest(fixture_dir(), "phs000280.v9.p3")
    expect_equal(summary_$datasets_found, 3)

    con <- open_catalog_db()
    on.exit(DBI::dbDisconnect(con))
    expect_equal(DBI::dbGetQuery(con, "SELECT source FROM studies")$source, "local")
  })
})

test_that("local_fetch_and_ingest errors clearly on a missing directory", {
  expect_error(
    local_fetch_and_ingest(tempfile("does_not_exist_"), "phs000280.v9.p3"),
    "No such directory"
  )
})
