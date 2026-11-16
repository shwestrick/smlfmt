fun checkPrefix (a, b, expected) =
  let
    val actual = FilePath.isPrefix
      ( FilePath.normalize (FilePath.fromUnixPath a)
      , FilePath.normalize (FilePath.fromUnixPath b)
      )
  in
    if actual = expected then ()
    else raise Fail ("Unexpected prefix result for " ^ a ^ " and " ^ b)
  end

val _ = List.app checkPrefix
  [ ("/tmp/..", "/tmp/project/file.sml", true)
  , ("/", "/", true)
  , ("/", "project/file.sml", false)
  , ("test/..", "test/project.mlb", true)
  , (".", ".", true)
  , (".", "project/file.sml", true)
  , (".", "../file.sml", false)
  , (".", "..", false)
  , (".", "/project/file.sml", false)
  , ("project", "project/file.sml", true)
  , ("project", "project", true)
  , ("project", "project-other/file.sml", false)
  , ("project", "other/project/file.sml", false)
  ]
