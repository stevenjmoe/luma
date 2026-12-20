let () =
  Alcotest.run "Physics"
    [ Sync_tests.tests; Storage_tests.tests; Broad_phase_tests.tests; Collision_tests.tests ]
