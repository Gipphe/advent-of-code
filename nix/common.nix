{
  github = "Gipphe/advent-of-code";
  license = "BSD3";
  author = "Victor Nascimento Bakke";
  maintainer = "gipphe@gmail.com";
  copyright = "2021 Victor Nascimento Bakke";

  description = "Please see the README on GitHub at <https://github.com/Gipphe/advent-of-code#readme>";

  dependencies = [
    "base >= 4.6 && < 5"
    "containers"
    "deepseq"
    "extra"
    "hashable"
    "megaparsec"
    "parser-combinators"
    "text"
    "time"
    "vector"
  ];

  language = "GHC2021";

  default-extensions = [
    "BlockArguments"
    "DataKinds"
    "DeriveAnyClass"
    "DerivingStrategies"
    "DerivingVia"
    "DuplicateRecordFields"
    "FlexibleContexts"
    "GADTs"
    "LambdaCase"
    "MultiWayIf"
    "OverloadedLabels"
    "OverloadedRecordDot"
    "OverloadedStrings"
    "StrictData"
    "TemplateHaskell"
    "TypeFamilies"
    "ViewPatterns"
  ];

  ghc-options = [
    "-Weverything"
    "-Wno-unused-packages"
    "-Wno-all-missed-specializations"
    "-Wno-unsafe"
    "-Wno-implicit-prelude"
    "-Wno-missing-safe-haskell-mode"
    "-Wno-missing-kind-signatures"
    "-Wno-missing-local-signatures"
    "-Wno-missing-role-annotations"
    "-Wno-missing-import-lists"
    "-Wno-monomorphism-restriction"
    "-Wno-missed-specialisations"
  ];

  test-suite = {
    main = "Spec.hs";
    source-dirs = "test";
    ghc-options = [
      "-threaded"
      "-rtsopts"
      "-with-rtsopts=-N"
    ];
    dependencies = [
      "hspec"
      "tasty"
      "tasty-hunit"
      "tasty-discover"
      "tasty-hspec"
    ];
  };
}
