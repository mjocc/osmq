let () =
  QCheck_base_runner.run_tests_main
    [
      Test_parser.xml_round_trip;
      Test_parser.timestamp_round_trip;
      Test_parser.tags_permutations;
    ]
