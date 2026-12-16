namespace DependentTypes.Tests

open DependentTypes
open Expecto

module SomeDependentType =

    let config10k = { FsCheckConfig.defaultConfig with maxTest = 10000 }
    let configReplay = { FsCheckConfig.defaultConfig with maxTest = 10000 ; replay = Some <| (1940624926, 296296394) } // ; arbitrary = [typeof<DomainGenerators>] }  //see Tips & Tricks for FsCheck

    module OptionType =
        let validate normalize fn v =
            if fn (normalize v) then Some (normalize v) else None

        let validateLen len s = 
            validate id (fun (s:string) -> s.Length <= len) s

        type LenValidator(config) = 
            inherit Pi<int, string, string option>(config, validateLen)

        type PairLenValidator(config) = 
            inherit Sigma<int, string, string option>(config, validateLen)

        type Size5 () = inherit LenValidator(5) 

        type Size5Pair () = inherit PairLenValidator(5)

    type String5 = SomeDependentType<OptionType.Size5, int, string, string>
    
    let reflexivity x =
        Expect.equal x x "reflexivity"

    [<Tests>]
    let someDependentType =
        testList "Option DependentTypes.Equality and Comparison" [

            testCase "Equality" <| fun () ->
                let s100_1 = String5.Create "100"
                let s100_2 = String5.Create "100"

                Expect.equal s100_1 s100_2 "Expected equal"
                reflexivity s100_1
                reflexivity s100_2

            testCase "Equality option" <| fun () ->
                let s100_1 = String5.TryCreate "100"
                let s100_2 = String5.TryCreate "100"

                Expect.equal s100_1 s100_2 "Expected equal"
                reflexivity s100_1
                reflexivity s100_2

            testCase "Inequality" <| fun () ->
                let s100 = String5.Create "100"
                let s200 = String5.Create "200"

                Expect.notEqual s100 s200 "Expected not equal"
                reflexivity s100
                reflexivity s200

            testCase "Inequality option" <| fun () ->
                let s100 = String5.TryCreate "100"
                let s200 = String5.TryCreate "200"

                Expect.notEqual s100 s200 "Expected not equal"
                reflexivity s100
                reflexivity s200

            testCase "Comparison" <| fun () ->
                let n1 = String5.Create "100"
                let n2 = String5.Create "200"
                let n3 = String5.Create "300"
                let n4 = String5.Create "400"
                let n5 = String5.Create "500"

                let l1 = [n1; n2; n3; n4; n5]
                let l2 = [n5; n4; n1; n2; n3]

                Expect.equal l1 (l2 |> List.sort) "Expected equal"
                reflexivity n1
                reflexivity n2
                reflexivity n3
                reflexivity n4
                reflexivity n5

            testCase "Comparison option" <| fun () ->
                let n1 = String5.TryCreate "100"
                let n2 = String5.TryCreate "200"
                let n3 = String5.TryCreate "300"
                let n4 = String5.TryCreate "400"
                let n5 = String5.TryCreate "500"

                let l1 = [n1; n2; n3; n4; n5]
                let l2 = [n5; n4; n1; n2; n3]

                Expect.equal l1 (l2 |> List.sort) "Expected equal"
                reflexivity n1
                reflexivity n2
                reflexivity n3
                reflexivity n4
                reflexivity n5
        ]

    [<Tests>]
    let constructors =
        testList "SomeDependentType Constructors" [

            testCase "Constructor with valid value" <| fun () ->
                let s100 = new String5("100")

                Expect.equal s100.Value "100" "Expected 100"
                Expect.equal s100 (String5.Create "100") "Expected equal to Create"
                reflexivity s100

            testCase "Constructor with invalid value throws ArgumentException" <| fun () ->
                let mutable threwArgumentException = false

                try
                    new String5("100000") |> ignore
                with
                | :? System.ArgumentException -> threwArgumentException <- true

                Expect.isTrue threwArgumentException "Expected ArgumentException"

            testCase "Constructor supports comparison" <| fun () ->
                let l1 = [new String5("100"); new String5("200"); new String5("300")]
                let l2 = [new String5("300"); new String5("100"); new String5("200")]

                Expect.equal l1 (l2 |> List.sort) "Expected equal"
        ]
