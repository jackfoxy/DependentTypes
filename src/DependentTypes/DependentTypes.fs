namespace DependentTypes

open System

/// Inline helper functions for dependent types.
module Helpers =
    /// Create instance of dependent type.
    let inline mkDependentType (x: ^S) : ^T = 
        (^T: (static member Create: ^S -> ^T) x)

    ///// Create instance of dependent type.
    //let inline mkSomeDependentType (x: ^S) : ^T option = 
    //    (^T: (static member Create: ^S -> ^T option) x)

    /// Retrieves 'T2 (base type) element value.
    let inline extract (x:^S) = 
        (^S: (static member Extract: ^S -> ^T) x)

    /// Create instance of compatible dependent type from 'T2 (base type) element value.
    let inline convertTo (x: ^S) : ^T = 
        (^T: (static member ConvertTo: ^S -> ^T) x)

    /// <summary>
    /// DEPRECATED, use SomeDependentType. Retrieves the 'T2 (base type) element value from a DependentType option.
    /// </summary>
    /// <exception cref="System.NullReferenceException">Thrown when None.</exception>
    let inline someValue (x : ^S option) =
        (x |> Option.map (fun x' ->
            (^S: (static member Extract: ^S -> ^T option ) x') )
            |> Option.flatten).Value

    /// <summary>
    /// DEPRECATED, use SomeDependentType. Retrieves the 'T2 (base type) element value from a DependentType when 'T2 is option.
    /// </summary>
    /// <exception cref="System.NullReferenceException">Thrown when None.</exception>
    let inline forceValue (x : ^S) =
        (^S  : (member Value: ^T option) x).Value

    /// DEPRECATED, use SomeDependentType. Queries the 'T2 (base type) element for IsSome from a DependentType when 'T2 is option.
    let inline isSome (x : ^S) =
        (^S  : (member Value: ^T option) x).IsSome

    /// Flatten a type with Value which in turn has Value
    let inline flatten (x : ^S) =
        (^T'  : (member Value: ^U) (^S  : (member Value: ^T') x))

open Helpers

[<Class>]
/// Construction / validation type for DependentType 
type Pi<'Config, 'T, 'T2> (config: 'Config, pi: 'Config -> 'T -> 'T2) =
    member __.Create x  = pi config x


[<Class>]
/// Construction / validation type for DependentPair 'T -> 'T * 'T2
type Sigma<'Config, 'T, 'T2> (config: 'Config, pi: 'Config -> 'T -> 'T2) =
    member __.Create(x:'T) : 'T * 'T2 = x, (pi config x)

/// 'T -> 'T2 dependent type.
/// Instances are created with the public constructor, which runs the
/// 'Pi validation/transformation function, or with the static
/// <c>Create</c> / <c>TryCreate</c> methods. The constructor that takes
/// an already validated 'T2 value is private, so an instance cannot be
/// created without going through validation. The unit argument on the
/// private constructor distinguishes it from the public constructor
/// when 'T = 'T2.
/// Equality and comparison delegate to the 'T2 value, as they did when
/// this was a discriminated union.
type DependentType<'Pi, 'Config, 'T, 'T2 when 'Pi :> Pi<'Config, 'T, 'T2>
                                         and  'Pi : (new: unit -> 'Pi)>
    private (t2: 'T2, _validatedMarker: unit) =

    /// Create instance of dependent type from a 'T element value.
    /// Runs the 'Pi validation/transformation function on the input.
    new(x: 'T) = DependentType((new 'Pi()).Create x, ())

    /// 'T2 (base type) element value.
    member __.Value = t2

    /// 'T2 (base type) ToString().
    override __.ToString() =
        match box t2 with
        | null -> String.Empty
        | v -> v.ToString()

    override __.Equals(yobj) =
        match yobj with
        | :? DependentType<'Pi, 'Config, 'T, 'T2> as y ->
            not (isNull (box y)) && obj.Equals(box t2, box y.Value)
        | _ -> false

    override __.GetHashCode() =
        match box t2 with
        | null -> 0
        | v -> v.GetHashCode()

    interface IComparable with
        member __.CompareTo(yobj) =
            match yobj with
            | :? DependentType<'Pi, 'Config, 'T, 'T2> as y ->
                match box t2, box y.Value with
                | null, null -> 0
                | null, _ -> -1
                | _, null -> 1
                | a, b -> (a :?> IComparable).CompareTo(b)
            | _ -> invalidArg "yobj" "cannot compare values of different types"

    interface IEquatable<DependentType<'Pi, 'Config, 'T, 'T2>> with
        member __.Equals(y) =
            not (isNull (box y)) && obj.Equals(box t2, box y.Value)

    /// Retrieve 'T2 (base type) element value.
    static member Extract(x: DependentType<'Pi, 'Config, 'T, 'T2>) =
        x.Value

    /// Create instance of dependent type.
    static member Create x : DependentType<'Pi, 'Config, 'T, 'T2> =
        new DependentType<'Pi, 'Config, 'T, 'T2>(x)

    /// Create instance of DependentType option.
    /// If the 'T2 (base type) is option, lifts Some/None of base type element to DependentType option.
    static member TryCreate x : DependentType<'Pi, 'Config, 'T, 'T2> option =
        let piResult = (new 'Pi()).Create x

        if typedefof<'T2> = typedefof<_ option> then
            if isNull (piResult :> obj) then
                None
            else
                Some (DependentType(piResult, ()))
        else
            Some (DependentType(piResult, ()))

    /// Create instance of DependentType option.
    /// If the 'T2 (base type) is option, lifts Some/None of base type element to DependentType option.
    static member TryCreate (x: 'T Option) : DependentType<'Pi, 'Config, 'T, 'T2> option =
        match x with
        | Some t ->
            DependentType.TryCreate t

        | None ->
            None

    /// Create compatible dependent type from 'T2 (base type) element value.
    static member inline ConvertTo(x: DependentType<'x, 'y, 'q, 'r>) : DependentType<'a, 'b, 'r, 's> =
        mkDependentType x.Value

/// 'T -> 'T2 option dependent type.
/// Instances are created with the public constructor, which runs the
/// 'Pi validation/transformation function, or with the static
/// <c>Create</c> / <c>TryCreate</c> methods. The constructor that takes
/// an already validated 'T2 value is private, so an instance cannot be
/// created without going through validation. The unit argument on the
/// private constructor distinguishes it from the public constructor
/// when 'T = 'T2.
/// Equality and comparison delegate to the 'T2 value, as they did when
/// this was a discriminated union.
type SomeDependentType<'Pi, 'Config, 'T, 'T2 when 'Pi :> Pi<'Config, 'T, 'T2 option>
                                             and  'Pi : (new: unit -> 'Pi)>
    private (t2: 'T2, _validatedMarker: unit) =

    static member private validatedValue(x: 'T) : 'T2 =
        match (new 'Pi()).Create x with
        | Some value -> value
        | None -> invalidArg "x" "The value does not satisfy the dependent type validation."

    /// <summary>
    /// Create instance of dependent type from a 'T element value.
    /// Runs the 'Pi validation/transformation function on the input.
    /// </summary>
    /// <exception cref="System.ArgumentException">Thrown when the validation function returns None.</exception>
    new(x: 'T) = SomeDependentType(SomeDependentType<'Pi, 'Config, 'T, 'T2>.validatedValue x, ())

    /// 'T2 (base type) element value.
    member __.Value = t2

    /// 'T2 (base type) ToString().
    override __.ToString() =
        match box t2 with
        | null -> String.Empty
        | v -> v.ToString()

    override __.Equals(yobj) =
        match yobj with
        | :? SomeDependentType<'Pi, 'Config, 'T, 'T2> as y ->
            not (isNull (box y)) && obj.Equals(box t2, box y.Value)
        | _ -> false

    override __.GetHashCode() =
        match box t2 with
        | null -> 0
        | v -> v.GetHashCode()

    interface IComparable with
        member __.CompareTo(yobj) =
            match yobj with
            | :? SomeDependentType<'Pi, 'Config, 'T, 'T2> as y ->
                match box t2, box y.Value with
                | null, null -> 0
                | null, _ -> -1
                | _, null -> 1
                | a, b -> (a :?> IComparable).CompareTo(b)
            | _ -> invalidArg "yobj" "cannot compare values of different types"

    interface IEquatable<SomeDependentType<'Pi, 'Config, 'T, 'T2>> with
        member __.Equals(y) =
            not (isNull (box y)) && obj.Equals(box t2, box y.Value)

    /// Retrieve 'T2 (base type) element value.
    static member Extract(x: SomeDependentType<'Pi, 'Config, 'T, 'T2>) =
        x.Value

    /// <summary>
    /// Create instance of dependent type.
    /// </summary>
    /// <exception cref="System.NullReferenceException">Thrown when None.</exception>
    static member Create x : SomeDependentType<'Pi, 'Config, 'T, 'T2> =
        SomeDependentType(((new 'Pi()).Create x).Value, ())

    /// Create instance of SomeDependentType option.
    /// If the 'T2 (base type) is option, lifts Some/None of base type element to DependentType option.
    static member TryCreate x : SomeDependentType<'Pi, 'Config, 'T, 'T2> option =
        match (new 'Pi()).Create x with
        | Some value ->
            Some (SomeDependentType(value, ()))
        | None ->
             None

    /// Create compatible dependent type from 'T2 (base type) element value.
    static member inline ConvertTo(x: SomeDependentType<'x, 'y, 'q, 'r>) : SomeDependentType<'a, 'b, 'r, 's> =
        mkDependentType x.Value

/// 'T -> 'T * 'T2 dependent pair.
/// Instances are created with the public constructor, which runs the
/// 'Sigma validation/transformation function, or with the static
/// <c>Create</c> method. The constructor that takes an already
/// validated pair is private, so an instance cannot be created
/// without going through validation. The unit argument on the
/// private constructor distinguishes it from the public constructor.
/// Equality and comparison delegate to the 'T * 'T2 pair, as they did
/// when this was a discriminated union.
type DependentPair<'Sigma, 'Config, 'T, 'T2 when 'Sigma :> Sigma<'Config, 'T, 'T2>
                                            and 'Sigma : (new: unit -> 'Sigma)>
    private (pair: 'T * 'T2, _validatedMarker: unit) =

    /// Create instance of dependent pair type from a 'T element value.
    /// Runs the 'Sigma validation/transformation function on the input.
    new(x: 'T) = DependentPair((new 'Sigma()).Create x, ())

    /// Pair of 'T1 element and 'T2 (base type) element value.
    member __.Value = pair

    override __.ToString() = sprintf "DependentPair %A" pair

    override __.Equals(yobj) =
        match yobj with
        | :? DependentPair<'Sigma, 'Config, 'T, 'T2> as y ->
            not (isNull (box y)) && obj.Equals(box pair, box y.Value)
        | _ -> false

    override __.GetHashCode() =
        match box pair with
        | null -> 0
        | v -> v.GetHashCode()

    interface IComparable with
        member __.CompareTo(yobj) =
            match yobj with
            | :? DependentPair<'Sigma, 'Config, 'T, 'T2> as y ->
                match box pair, box y.Value with
                | null, null -> 0
                | null, _ -> -1
                | _, null -> 1
                | a, b -> (a :?> IComparable).CompareTo(b)
            | _ -> invalidArg "yobj" "cannot compare values of different types"

    interface IEquatable<DependentPair<'Sigma, 'Config, 'T, 'T2>> with
        member __.Equals(y) =
            not (isNull (box y)) && obj.Equals(box pair, box y.Value)

    /// Create instance of dependent pair type.
    static member Create(x: 'T) : DependentPair<'Sigma, 'Config, 'T, 'T2> =
        new DependentPair<'Sigma, 'Config, 'T, 'T2>(x)
