test_that("changing the writer or default method keeps an unchanged request", {
  for (x in list(NULL, 2026L, 2000:2026, data.frame(year = 2026L))) {
    portable <- stamp::st_hash_obj(x, "obj-v2")
    expect_identical(aux_value_hash(x, NULL), portable)
    expect_identical(aux_value_hash(x, hash_code(portable)), portable)
    for (legacy in stamp:::.st_legacy_hashes(x)) {
      expect_identical(aux_value_hash(x, hash_code(legacy)), legacy)
      expect_identical(
        aux_value_hash(2027L, hash_code(legacy)),
        stamp::st_hash_obj(2027L, "obj-v2")
      )
    }
  }
})
