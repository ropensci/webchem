# Offline tests for pc_prop(): the PubChem response is mocked, so these run
# without network access.

fake_pubchem_response <- function(json) {
  structure(
    list(
      status_code = 200L,
      content = charToRaw(json),
      headers = structure(list(), class = c("insensitive", "list"))
    ),
    class = "response"
  )
}

test_that("pc_prop() returns an NA row when a CID lacks the property", {
  skip_on_cran()

  local_mocked_bindings(
    ping_service = function(...) TRUE
  )
  local_mocked_bindings(
    RETRY = function(verb, url, ...) {
      fake_pubchem_response(
        '{"PropertyTable":{"Properties":[{"CID":12345}]}}'
      )
    },
    .package = "httr"
  )

  res <- pc_prop(12345, properties = "SMILES", verbose = FALSE)

  expect_s3_class(res, "pc_prop")
  expect_equal(nrow(res), 1)
  expect_equal(res$CID, 12345)
  expect_true(is.na(res$SMILES))
})

test_that("pc_prop() keeps CIDs when only some lack the property", {
  skip_on_cran()

  local_mocked_bindings(
    ping_service = function(...) TRUE
  )
  local_mocked_bindings(
    RETRY = function(verb, url, ...) {
      if (grepl("/cid/12345/", url, fixed = TRUE)) {
        fake_pubchem_response(
          '{"PropertyTable":{"Properties":[{"CID":12345}]}}'
        )
      } else {
        fake_pubchem_response(paste0(
          '{"PropertyTable":{"Properties":[',
          '{"CID":5564,"SMILES":"CC1=CC=CC=C1"}]}}'
        ))
      }
    },
    .package = "httr"
  )

  res <- pc_prop(c(12345, 5564), properties = "SMILES", verbose = FALSE)

  expect_equal(nrow(res), 2)
  expect_equal(res$CID, c(12345, 5564))
  expect_true(is.na(res$SMILES[1]))
  expect_equal(res$SMILES[2], "CC1=CC=CC=C1")
})
