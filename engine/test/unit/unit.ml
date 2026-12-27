let () =
  Alcotest.run "Ocaml_engine"
    [
      Test_hierarchy.tests;
      Test_image.tests;
      Test_io.tests;
      Test_math.tests;
      Test_render.tests;
      Test_assets.tests;
      Test_scene.tests;
    ]
