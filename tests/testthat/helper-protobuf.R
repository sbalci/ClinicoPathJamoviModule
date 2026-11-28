# jmvcore calls RProtoBuf_new/_serialize/_read, aliases the jamovi engine fills
# in; outside the engine they are NULL, so asProtoBuf(), .save() and .load()
# fail ("could not find function"). Bind them to the real RProtoBuf functions
# for the calling test only - serialization itself is not mocked.
local_jamovi_protobuf <- function(env = parent.frame()) {
  testthat::skip_if_not_installed("RProtoBuf")
  if (is.null(getFromNamespace("RProtoBuf_new", "jmvcore"))) {
    testthat::local_mocked_bindings(RProtoBuf_new = RProtoBuf::new,
      RProtoBuf_serialize = RProtoBuf::serialize, RProtoBuf_read = RProtoBuf::read,
      .package = "jmvcore", .env = env)
  }
  getFromNamespace("initProtoBuf", "jmvcore")()
}
