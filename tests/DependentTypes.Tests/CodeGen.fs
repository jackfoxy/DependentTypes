namespace DependentTypes.Tests

open DependentTypes
open Expecto
open System
open System.Collections.Generic

module CodeGenerationTests =

    type SampleBase(name : string, count : int) =
        member _.Name = name
        member _.Count = count
        member _.Doubled() = count * 2
        member _.AddTo(n : int) = count + n
        member _.Pair(n : int, suffix : string) = sprintf "%d-%s" (count + n) suffix
        member _.Generic<'T>(v : 'T) = v
        member _.Overloaded() = 1
        member _.Overloaded(n : int) = n

    module SampleOps =
        let Describe (s : string) = "got:" + s
        let Shout (s : string) suffix = s + suffix
        let unrelated (n : int) = n + 1
        let genericDescribe<'T> (x : 'T) = sprintf "%A" x

    // Compiled F# modules are static types; typeof<SampleOps> is not valid
    // F#, so look the module type up by name in the test assembly.
    let sampleOpsType : Type =
        System.Reflection.Assembly.GetExecutingAssembly().GetTypes()
        |> Array.find (fun t -> t.Name = "SampleOps")

    let contains (needle : string) (haystack : string) = haystack.Contains needle

    let countOccurrences (needle : string) (haystack : string) =
        let rec loop (fromIndex : int) count =
            let idx = haystack.IndexOf(needle, fromIndex)
            if idx < 0 then count
            else loop (idx + needle.Length) (count + 1)

        loop 0 0

    let expectContains needle haystack =
        Expect.isTrue (contains needle haystack)
            (sprintf "expected generated code to contain:\n%s\n--- generated ---\n%s" needle haystack)

    let expectNotContains needle haystack =
        Expect.isFalse (contains needle haystack)
            (sprintf "expected generated code NOT to contain:\n%s\n--- generated ---\n%s" needle haystack)

    [<Tests>]
    let fsharpTypeNames =
        testList "CodeGen.fsharpTypeName" [
            testCase "primitives and common types" <| fun () ->
                Expect.equal (CodeGen.fsharpTypeName typeof<string>) "string" "string"
                Expect.equal (CodeGen.fsharpTypeName typeof<int>) "int" "int"
                Expect.equal (CodeGen.fsharpTypeName typeof<bool>) "bool" "bool"
                Expect.equal (CodeGen.fsharpTypeName typeof<float>) "float" "float"
                Expect.equal (CodeGen.fsharpTypeName typeof<unit>) "unit" "unit"
                Expect.equal (CodeGen.fsharpTypeName typeof<DateTime>) "System.DateTime" "DateTime"

            testCase "option, list, tuple, function" <| fun () ->
                Expect.equal (CodeGen.fsharpTypeName typeof<string option>) "string option" "option"
                Expect.equal (CodeGen.fsharpTypeName typeof<int list>) "int list" "list"
                Expect.equal (CodeGen.fsharpTypeName typeof<int * string>) "(int * string)" "tuple"
                Expect.equal (CodeGen.fsharpTypeName typeof<int -> string>) "int -> string" "function"
                Expect.equal (CodeGen.fsharpTypeName typeof<string option option>) "(string option) option" "nested option"

            testCase "collections and arrays" <| fun () ->
                Expect.equal (CodeGen.fsharpTypeName typeof<Set<int>>) "Set<int>" "Set"
                Expect.equal (CodeGen.fsharpTypeName typeof<Map<string, int>>) "Map<string, int>" "Map"
                Expect.equal (CodeGen.fsharpTypeName typeof<string[]>) "string[]" "array"
                Expect.equal (CodeGen.fsharpTypeName typeof<List<int>>)
                    "System.Collections.Generic.List<int>" "List"
        ]

    [<Tests>]
    let generation =
        testList "CodeGen generation" [
            testCase "properties and methods of a custom base type" <| fun () ->
                let generated = CodeGen.generate "MySample" typeof<SampleBase>

                expectContains "let Name (x : MySample) = x.Value.Name" generated
                expectContains "let Count (x : MySample) = x.Value.Count" generated
                expectContains "let Doubled (x : MySample) = x.Value.Doubled()" generated
                expectContains "let AddTo (x : MySample) (n : int) = x.Value.AddTo(n)" generated
                expectContains "let Pair (x : MySample) (n : int) (suffix : string) = x.Value.Pair(n, suffix)" generated

            testCase "generic methods and extra overloads are listed as skipped" <| fun () ->
                let generated = CodeGen.generate "MySample" typeof<SampleBase>

                expectContains "Generic('T) : 'T -- generic method" generated
                expectContains "Overloaded(int) : int -- overload not generated" generated
                Expect.equal (countOccurrences "let Overloaded" generated) 1
                    "only one Overloaded wrapper is generated"

            testCase "string members generated, System.Object members omitted" <| fun () ->
                let generated = CodeGen.generate "MyString" typeof<string>

                expectContains "let Length (x : MyString) = x.Value.Length" generated
                expectContains "let Trim (x : MyString) = x.Value.Trim()" generated
                expectNotContains "let GetType (" generated

            testCase "DateTime members" <| fun () ->
                let generated = CodeGen.generate "UtcDateTimeValue" typeof<DateTime>

                expectContains "let Year (x : UtcDateTimeValue) = x.Value.Year" generated
                expectContains "let AddDays (x : UtcDateTimeValue) (value : float) = x.Value.AddDays(value)" generated

            testCase "indexed property is listed as skipped" <| fun () ->
                let generated = CodeGen.generate "MyList" typeof<List<int>>

                expectContains "let Count (x : MyList) = x.Value.Count" generated
                expectContains "indexed property Item" generated

            testCase "custom value expression unwraps an option base type" <| fun () ->
                let generated =
                    CodeGen.generateWithValueExpression "MyString" "x.Value.Value" typeof<string>

                expectContains "let Length (x : MyString) = x.Value.Value.Length" generated

            testCase "module functions wrap only functions taking the base type first" <| fun () ->
                let generated =
                    CodeGen.generateModuleFunctions "MyString" "x.Value" typeof<string> sampleOpsType

                expectContains ".SampleOps.Describe x.Value" generated
                expectContains ".SampleOps.Shout x.Value suffix" generated
                expectNotContains "let unrelated" generated
                expectNotContains "genericDescribe" generated

            testCase "generateAll combines base members and module functions" <| fun () ->
                let generated =
                    CodeGen.generateAll "MyString" "x.Value" typeof<string> (Some sampleOpsType)

                expectContains "let Length (x : MyString) = x.Value.Length" generated
                expectContains ".SampleOps.Describe x.Value" generated

            testCase "generateForDependentType unwraps DependentType option base" <| fun () ->
                // DependentType.String5 : DependentType<..., string option>,
                // so its Value is an option that must be unwrapped.
                let generated =
                    CodeGen.generateForDependentType "String5" typeof<DependentType.String5>

                expectContains "let Length (x : String5) = x.Value.Value.Length" generated

            testCase "generateForDependentType does not double-unwrap SomeDependentType" <| fun () ->
                // SomeDependentType.String5 : SomeDependentType<..., string>,
                // so its Value is already the string.
                let generated =
                    CodeGen.generateForDependentType "String5" typeof<SomeDependentType.String5>

                expectContains "let Length (x : String5) = x.Value.Length" generated
                expectNotContains "x.Value.Value.Length" generated

            testCase "generateForDependentType rejects types without Value" <| fun () ->
                let threw =
                    try
                        CodeGen.generateForDependentType "Nope" typeof<int> |> ignore
                        false
                    with
                    | :? ArgumentException -> true

                Expect.isTrue threw "expected ArgumentException for a type with no Value property"
        ]
