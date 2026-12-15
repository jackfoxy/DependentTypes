namespace DependentTypes

open System
open System.Reflection

/// <summary>
/// One-time source generation that surfaces the members of a dependent
/// type's underlying (base) type as plain module functions operating on
/// <c>DependentType.Value</c>, so user code does not have to reach through
/// <c>.Value</c> for every property or method call.
/// </summary>
/// <remarks>
/// This is a design-time style helper: it returns generated F# source as a
/// string. Print the string, paste the result into the module defining the
/// dependent type (for example inside a recursive module, as in the issue
/// example), then edit by hand as needed. Nothing is generated at runtime
/// and no generated code ships in this library.
/// </remarks>
module CodeGen =

    let private keywords =
        set [ "abstract"; "and"; "as"; "assert"; "base"; "begin"; "class"
              "default"; "delegate"; "do"; "done"; "downcast"; "downto"
              "elif"; "else"; "end"; "exception"; "extern"; "false"
              "finally"; "fixed"; "for"; "fun"; "function"; "global"; "if"
              "in"; "inherit"; "inline"; "interface"; "internal"; "lazy"
              "let"; "match"; "member"; "module"; "mutable"; "namespace"
              "new"; "not"; "null"; "obj"; "of"; "open"; "or"; "override"
              "private"; "public"; "rec"; "return"; "sig"; "static"
              "struct"; "then"; "to"; "true"; "try"; "type"; "up"; "use"
              "val"; "void"; "when"; "while"; "with"; "yield" ]

    let private escapeIdent (name : string) =
        if keywords.Contains name then sprintf "``%s``" name else name

    let private stripArity (name : string) =
        System.Text.RegularExpressions.Regex.Replace(name, "`[0-9]+", "")

    let private wrapComplex (rendered : string) =
        if rendered.Contains(" ") && not (rendered.StartsWith("(")) then
            sprintf "(%s)" rendered
        else
            rendered

    /// <summary>Render a .NET <c>System.Type</c> as an F# type name.</summary>
    /// <example><c>CodeGen.fsharpTypeName typeof&lt;int option&gt;</c> is <c>"int option"</c>.</example>
    let rec fsharpTypeName (t : Type) : string =
        if isNull (box t) then
            "obj"
        elif t.IsByRef then
            sprintf "byref<%s>" (fsharpTypeName (t.GetElementType()))
        elif t.IsPointer then
            sprintf "nativeptr<%s>" (fsharpTypeName (t.GetElementType()))
        elif t.IsGenericParameter then
            "'" + stripArity t.Name
        elif t.IsArray then
            sprintf "%s[]" (wrapComplex (fsharpTypeName (t.GetElementType())))
        else
            let primitive =
                match t.FullName with
                | "System.Boolean" -> Some "bool"
                | "System.Byte" -> Some "byte"
                | "System.SByte" -> Some "sbyte"
                | "System.Int16" -> Some "int16"
                | "System.UInt16" -> Some "uint16"
                | "System.Int32" -> Some "int"
                | "System.UInt32" -> Some "uint32"
                | "System.Int64" -> Some "int64"
                | "System.UInt64" -> Some "uint64"
                | "System.Single" -> Some "float32"
                | "System.Double" -> Some "float"
                | "System.Decimal" -> Some "decimal"
                | "System.String" -> Some "string"
                | "System.Char" -> Some "char"
                | "System.Object" -> Some "obj"
                | "System.Void" -> Some "unit"
                | "Microsoft.FSharp.Core.Unit" -> Some "unit"
                | _ -> None

            match primitive with
            | Some name -> name
            | None when t.IsGenericType ->
                let def = t.GetGenericTypeDefinition()
                let args = t.GetGenericArguments() |> Array.map fsharpTypeName

                match def.Name with
                | "FSharpOption`1" ->
                    sprintf "%s option" (wrapComplex args.[0])
                | "FSharpList`1" ->
                    sprintf "%s list" (wrapComplex args.[0])
                | "FSharpSet`1" ->
                    sprintf "Set<%s>" args.[0]
                | "FSharpMap`2" ->
                    sprintf "Map<%s, %s>" args.[0] args.[1]
                | "FSharpFunc`2" ->
                    sprintf "%s -> %s" (wrapComplex args.[0]) args.[1]
                | "IEnumerable`1" when def.Namespace = "System.Collections.Generic" ->
                    sprintf "seq<%s>" args.[0]
                | _
                    when def.Name.StartsWith("Tuple`")
                         || def.Name.StartsWith("ValueTuple`") ->
                    "(" + String.Join(" * ", args) + ")"
                | _ ->
                    let fullName =
                        (if isNull (box def.FullName) then def.Name
                         else def.FullName.Replace('+', '.'))
                        |> stripArity

                    let shortName =
                        match fullName.LastIndexOf('.') with
                        | -1 -> fullName
                        | idx -> fullName.Substring(idx + 1)

                    // Qualify with the namespace unless the short name is
                    // the usual unqualified F# collection type.
                    let qualified =
                        if def.Namespace = "Microsoft.FSharp.Collections" then
                            shortName
                        else
                            fullName

                    sprintf "%s<%s>" qualified (String.Join(", ", args))
            | None ->
                if isNull (box t.FullName) then stripArity t.Name
                else stripArity (t.FullName.Replace('+', '.'))

    let private sanitizeParam (index : int) (name : string) : string =
        let cleaned =
            if String.IsNullOrWhiteSpace name then ""
            else name.Trim().TrimStart('@')

        if cleaned = "" || not (Char.IsLetter cleaned.[0] || cleaned.[0] = '_') then
            sprintf "arg%d" index
        else
            escapeIdent cleaned

    let private paramList (parameters : ParameterInfo[]) : (string * Type) list =
        let used = Collections.Generic.HashSet<string>()
        parameters
        |> Array.toList
        |> List.mapi (fun i p ->
            let mutable name = sanitizeParam i p.Name
            let mutable suffix = i

            while used.Contains name do
                suffix <- suffix + 1
                name <- sprintf "arg%d" suffix

            used.Add name |> ignore
            name, p.ParameterType)

    let private instanceNameOf (valueExpression : string) =
        let trimmed = valueExpression.Trim()

        if trimmed = "" then "x"
        else
            match trimmed.IndexOf('.') with
            | -1 -> trimmed
            | idx -> trimmed.Substring(0, idx)

    let private signature (name : string) parameters returnType =
        let paramsText =
            parameters
            |> Array.map (fun (p : ParameterInfo) -> fsharpTypeName p.ParameterType)
            |> String.concat ", "

        sprintf "%s(%s) : %s" name paramsText (fsharpTypeName returnType)

    let rec private containsPointer (t : Type) =
        if isNull (box t) then false
        elif t.IsPointer then true
        elif t.IsArray then containsPointer (t.GetElementType())
        elif t.IsGenericType then
            t.GetGenericArguments() |> Array.exists containsPointer
        else
            false

    let private unusableReason (method : MethodInfo) : string option =
        let parameters = method.GetParameters()

        if method.IsGenericMethodDefinition || method.ContainsGenericParameters then
            Some "generic method (type arguments cannot be inferred in generated code)"
        elif parameters |> Array.exists (fun p -> p.ParameterType.IsByRef || p.IsOut || p.IsIn) then
            Some "byref/out/in parameter"
        elif method.ReturnType.IsByRef then
            Some "byref return value"
        elif containsPointer method.ReturnType
             || (parameters |> Array.exists (fun p -> containsPointer p.ParameterType)) then
            Some "pointer parameter or return value (unsafe code)"
        elif parameters |> Array.exists (fun p -> p.ParameterType.ContainsGenericParameters) then
            Some "parameter type contains an unresolved generic parameter"
        else
            None

    let private overloadKey (name : string) (method : MethodInfo) =
        let objParameters =
            method.GetParameters()
            |> Array.filter (fun p -> p.ParameterType = typeof<obj>)
            |> Array.length

        (method.GetParameters().Length, objParameters,
         signature name (method.GetParameters()) method.ReturnType)

    let private declaredOnObject (memberInfo : MemberInfo) =
        not (isNull (box memberInfo.DeclaringType))
        && memberInfo.DeclaringType = typeof<obj>

    let private renderHeader dependentTypeName baseType =
        [ "// Generated by DependentTypes.CodeGen. Paste into the module defining"
          "// the dependent type, then delete or edit members by hand as needed."
          sprintf "// Base type: %s" (fsharpTypeName baseType)
          sprintf "// Dependent type: %s" dependentTypeName ]
        |> String.concat "\n"

    let private renderSkipped (skipped : string list) =
        if List.isEmpty skipped then ""
        else
            "\n\n// Members not generated (add by hand if needed):\n"
            + (skipped |> List.map (fun s -> "//   " + s) |> String.concat "\n")

    let private instanceBindings dependentTypeName valueExpression (baseType : Type) =
        let instanceName = instanceNameOf valueExpression
        let flags = BindingFlags.Public ||| BindingFlags.Instance

        // Properties -----------------------------------------------------
        let allProperties = baseType.GetProperties(flags) |> Array.toList

        let usableProperties =
            allProperties
            |> List.filter (fun p ->
                p.GetIndexParameters().Length = 0
                && p.CanRead
                && not (isNull (box (p.GetGetMethod())))
                && not (declaredOnObject p))
            |> List.sortBy (fun p -> p.Name)
            |> List.fold (fun acc p ->
                if acc |> List.exists (fun (q : PropertyInfo) -> q.Name = p.Name) then acc
                else acc @ [ p ]) []

        let propertySkipped =
            allProperties
            |> List.filter (fun p ->
                not (usableProperties |> List.exists (fun u -> u.Name = p.Name)))
            |> List.distinctBy (fun p -> p.Name)
            |> List.map (fun p ->
                if p.GetIndexParameters().Length > 0 then
                    sprintf "indexed property %s" p.Name
                elif not p.CanRead then
                    sprintf "write-only property %s" p.Name
                else
                    sprintf "property %s" p.Name)

        let propertyLines =
            usableProperties
            |> List.map (fun p ->
                sprintf "let %s (%s : %s) = %s.%s"
                    (escapeIdent p.Name) instanceName dependentTypeName
                    valueExpression (escapeIdent p.Name))

        let propertyNames = usableProperties |> List.map (fun p -> p.Name) |> set

        // Instance methods ----------------------------------------------
        let allMethods =
            baseType.GetMethods(flags)
            |> Array.toList
            |> List.filter (fun m -> not m.IsSpecialName && not (declaredOnObject m))

        let (methodBindings, methodSkipped) =
            allMethods
            |> List.groupBy (fun m -> m.Name)
            |> List.sortBy fst
            |> List.fold (fun (lines, skipped) (name, overloads) ->
                let usable, unusable =
                    overloads
                    |> List.partition (fun m -> unusableReason m |> Option.isNone)

                let unusableSkipped =
                    unusable
                    |> List.map (fun m ->
                        let reason =
                            unusableReason m
                            |> Option.defaultValue "unusable signature"

                        sprintf "%s -- %s"
                            (signature name (m.GetParameters()) m.ReturnType) reason)

                if propertyNames.Contains name then
                    (lines,
                     skipped
                     @ unusableSkipped
                      @ [ sprintf "%s -- name collides with generated property %s"
                              (signature name ((List.head overloads).GetParameters())
                                  ((List.head overloads).ReturnType)) name ])
                else
                    match usable with
                    | [] -> (lines, skipped @ unusableSkipped)
                    | _ ->
                        let ordered =
                            usable
                            |> List.sortBy (overloadKey name)

                        let chosen = List.head ordered

                        let overloadSkipped =
                            ordered
                            |> List.tail
                            |> List.map (fun m ->
                                sprintf "%s -- overload not generated"
                                    (signature name (m.GetParameters()) m.ReturnType))

                        let parameters = paramList (chosen.GetParameters())

                        let paramText =
                            parameters
                            |> List.map (fun (n, t) -> sprintf "(%s : %s)" n (fsharpTypeName t))
                            |> String.concat " "

                        // Instance methods are .NET methods, so multiple
                        // arguments use F# tupled method-call syntax.
                        let argText =
                            parameters
                            |> List.map fst
                            |> String.concat ", "

                        let call =
                            sprintf "%s.%s(%s)" valueExpression (escapeIdent name) argText

                        let line =
                            if String.IsNullOrWhiteSpace paramText then
                                sprintf "let %s (%s : %s) = %s"
                                    (escapeIdent name) instanceName dependentTypeName call
                            else
                                sprintf "let %s (%s : %s) %s = %s"
                                    (escapeIdent name) instanceName dependentTypeName paramText call

                        (lines @ [ line ], skipped @ unusableSkipped @ overloadSkipped)) ([], [])

        let generatedNames =
            usableProperties
            |> List.map (fun p -> p.Name) |> set

        let generatedNames =
            methodBindings
            |> List.fold (fun acc line ->
                // Recover the generated name from "let <name> ..."
                let rest = line.Substring(4)
                let name =
                    (match rest.IndexOf(' ') with
                     | -1 -> rest
                     | idx -> rest.Substring(0, idx))
                        .Trim('`')

                Set.add name acc) generatedNames

        (propertyLines @ methodBindings,
         propertySkipped @ methodSkipped,
         generatedNames)

    let private moduleBindings dependentTypeName valueExpression
            (baseType : Type) (moduleType : Type) (excludeNames : Set<string>) =
        let instanceName = instanceNameOf valueExpression

        // Qualify relative to the module's namespace, for example
        // "Outer.Inner" for a module nested in namespace "Ns". A leading
        // namespace segment would not resolve when the generated code is
        // pasted inside that same namespace, which is the common case.
        let qualifier =
            let fullName =
                (if isNull (box moduleType.FullName) then moduleType.Name
                 else moduleType.FullName.Replace('+', '.'))
                |> stripArity

            match moduleType.Namespace with
            | null -> fullName
            | ns when fullName.StartsWith(ns + ".") ->
                fullName.Substring(ns.Length + 1)
            | _ -> fullName

        let allMethods =
            moduleType.GetMethods(BindingFlags.Public ||| BindingFlags.Static)
            |> Array.toList
            |> List.filter (fun m ->
                not m.IsSpecialName
                && m.GetParameters().Length > 0
                && m.GetParameters().[0].ParameterType = baseType)

        let (lines, skipped) =
            allMethods
            |> List.groupBy (fun m -> m.Name)
            |> List.sortBy fst
            |> List.fold (fun (lines, skipped) (name, overloads) ->
                let usable, unusable =
                    overloads
                    |> List.partition (fun m -> unusableReason m |> Option.isNone)

                let unusableSkipped =
                    unusable
                    |> List.map (fun m ->
                        let reason =
                            unusableReason m
                            |> Option.defaultValue "unusable signature"

                        sprintf "%s -- %s"
                            (signature name (m.GetParameters()) m.ReturnType) reason)

                if excludeNames.Contains name then
                    (lines,
                     skipped
                     @ unusableSkipped
                     @ [ sprintf "%s -- name collides with a generated base-type member"
                             (signature name ((List.head overloads).GetParameters())
                                 ((List.head overloads).ReturnType)) ])
                else
                    match usable with
                    | [] -> (lines, skipped @ unusableSkipped)
                    | _ ->
                        let ordered =
                            usable
                            |> List.sortBy (overloadKey name)

                        let chosen = List.head ordered

                        let overloadSkipped =
                            ordered
                            |> List.tail
                            |> List.map (fun m ->
                                sprintf "%s -- overload not generated"
                                    (signature name (m.GetParameters()) m.ReturnType))

                        let rest = (chosen.GetParameters() |> Array.tail)
                        let parameters = paramList rest

                        let paramText =
                            parameters
                            |> List.map (fun (n, t) -> sprintf "(%s : %s)" n (fsharpTypeName t))
                            |> String.concat " "

                        let argText =
                            parameters
                            |> List.map fst
                            |> String.concat " "

                        let call =
                            if String.IsNullOrWhiteSpace argText then
                                sprintf "%s.%s %s" qualifier (escapeIdent name) valueExpression
                            else
                                sprintf "%s.%s %s %s" qualifier (escapeIdent name) valueExpression argText

                        let line =
                            if String.IsNullOrWhiteSpace paramText then
                                sprintf "let %s (%s : %s) = %s"
                                    (escapeIdent name) instanceName dependentTypeName call
                            else
                                sprintf "let %s (%s : %s) %s = %s"
                                    (escapeIdent name) instanceName dependentTypeName paramText call

                        (lines @ [ line ], skipped @ unusableSkipped @ overloadSkipped)) ([], [])

        (lines, skipped)

    /// <summary>
    /// Generate wrappers for all public instance properties and methods of
    /// <paramref name="baseType"/>, as functions taking a
    /// <paramref name="dependentTypeName"/> value. The wrappers reach the
    /// base value through <paramref name="valueExpression"/> (for example
    /// <c>"x.Value"</c> for <c>SomeDependentType</c>, or <c>"x.Value.Value"</c>
    /// for a <c>DependentType</c> whose base type is an option).
    ///
    /// Members that cannot be generated faithfully (generic methods,
    /// byref/out parameters, indexed properties, extra overloads) are
    /// listed as comments at the end of the generated text.
    /// </summary>
    let generateWithValueExpression (dependentTypeName : string)
            (valueExpression : string) (baseType : Type) : string =
        if isNull (box baseType) then nullArg "baseType"

        let (lines, skipped, _) =
            instanceBindings dependentTypeName valueExpression baseType

        renderHeader dependentTypeName baseType
        + "\n\n"
        + String.Join("\n", lines)
        + renderSkipped skipped
        + "\n"

    /// <summary>
    /// Generate wrappers assuming the dependent type's <c>Value</c> is the
    /// base value (the <c>SomeDependentType</c> shape, or a
    /// <c>DependentType</c> whose base type is not an option).
    /// </summary>
    let generate (dependentTypeName : string) (baseType : Type) : string =
        generateWithValueExpression dependentTypeName "x.Value" baseType

    /// <summary>
    /// Generate wrappers for the public static functions of
    /// <paramref name="moduleType"/> (a compiled F# module, or any static
    /// class) whose first parameter is the base type. Each wrapper takes
    /// the dependent type in that first position and forwards the
    /// remaining arguments unchanged. Module functions are called with
    /// F# function application, matching how compiled F# module
    /// functions are normally called.
    /// </summary>
    let generateModuleFunctions (dependentTypeName : string)
            (valueExpression : string) (baseType : Type) (moduleType : Type) : string =
        if isNull (box baseType) then nullArg "baseType"
        if isNull (box moduleType) then nullArg "moduleType"

        let (lines, skipped) =
            moduleBindings dependentTypeName valueExpression baseType moduleType Set.empty

        renderHeader dependentTypeName baseType
        + "\n\n"
        + String.Join("\n", lines)
        + renderSkipped skipped
        + "\n"

    /// <summary>
    /// Generate base-type wrappers and, when <paramref name="moduleType"/>
    /// is <c>Some</c>, module-function wrappers in one string. Module
    /// functions whose name collides with a generated base-type member are
    /// listed as skipped comments instead of being emitted twice.
    /// </summary>
    let generateAll (dependentTypeName : string) (valueExpression : string)
            (baseType : Type) (moduleType : Type option) : string =
        if isNull (box baseType) then nullArg "baseType"

        let (lines, skipped, generatedNames) =
            instanceBindings dependentTypeName valueExpression baseType

        let (moduleLines, moduleSkipped) =
            match moduleType with
            | None -> [], []
            | Some moduleType ->
                moduleBindings dependentTypeName valueExpression baseType
                    moduleType generatedNames

        renderHeader dependentTypeName baseType
        + "\n\n"
        + String.Join("\n", lines @ moduleLines)
        + renderSkipped (skipped @ moduleSkipped)
        + "\n"

    let private splitDependentValue (dependentType : Type) : Type * string =
        if isNull (box dependentType) then nullArg "dependentType"

        let valueProperty =
            dependentType.GetProperty(
                "Value", BindingFlags.Public ||| BindingFlags.Instance)

        if isNull (box valueProperty) then
            raise (
                ArgumentException(
                    sprintf
                        "Type %s has no public Value property; use generateWithValueExpression instead."
                        dependentType.FullName,
                    "dependentType"))

        let valueType = valueProperty.PropertyType

        let dependentDefName =
            if dependentType.IsGenericType then
                dependentType.GetGenericTypeDefinition().Name
            else
                ""

        let isSomeDependentType = dependentDefName.StartsWith("SomeDependentType")

        let isOption =
            valueType.IsGenericType
            && valueType.GetGenericTypeDefinition().Name = "FSharpOption`1"

        // SomeDependentType.Value is already the unwrapped base type;
        // DependentType.Value may itself be an option.
        if not isSomeDependentType && isOption then
            valueType.GetGenericArguments().[0], "x.Value.Value"
        else
            valueType, "x.Value"

    /// <summary>
    /// Generate wrappers for a concrete dependent type given its runtime
    /// <c>System.Type</c> (for example <c>typeof&lt;MyType&gt;</c>). The
    /// base type and the <c>Value</c> unwrapping are read from the type's
    /// <c>Value</c> property, so a <c>DependentType&lt;..., T option&gt;</c>
    /// generates <c>x.Value.Value</c> accessors while a
    /// <c>SomeDependentType&lt;..., T&gt;</c> generates <c>x.Value</c>.
    /// </summary>
    /// <param name="dependentTypeName">
    /// The F# name to use in generated type annotations. It is passed as a
    /// string because the alias is often not yet defined where the
    /// generated code will be pasted (recursive-module pattern).
    /// </param>
    let generateForDependentType (dependentTypeName : string)
            (dependentType : Type) : string =
        let (baseType, valueExpression) = splitDependentValue dependentType
        generateWithValueExpression dependentTypeName valueExpression baseType

    /// <summary>
    /// <see cref="generateForDependentType"/> plus module functions from
    /// <paramref name="moduleType"/> when it is <c>Some</c>.
    /// </summary>
    let generateAllForDependentType (dependentTypeName : string)
            (dependentType : Type) (moduleType : Type option) : string =
        let (baseType, valueExpression) = splitDependentValue dependentType
        generateAll dependentTypeName valueExpression baseType moduleType
