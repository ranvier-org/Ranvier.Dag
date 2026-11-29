module Ranvier.Dag.Tests.Main

open Expecto

[<Tests>]
let allTests =
    testList
        "Ranvier.Dag"
        [
            ArgumentTests.tests
            SnapshotTests.tests
            RetentionTests.tests
            ProductionTests.tests
            ParallelAndPropertyTests.tests
        ]

[<EntryPoint>]
let main argv =
    runTestsWithCLIArgs [] argv allTests
