struct A
    a::Int
    b::Int
    c::Int
    d::Int
end

struct AA
    a::Int
    b::Int
    c::Int
    d::Int
    e::Int
end

StructUtils.fielddefaults(::StructUtils.StructStyle, ::Type{AA}) = (e=5,)

mutable struct B
    a::Int
    b::Int
    c::Int
    d::Int
    B() = new()
end

StructUtils.noarg(::StructUtils.StructStyle, ::Type{B}) = true
Base.:(==)(b1::B, b2::B) = b1.a == b2.a && b1.b == b2.b && b1.c == b2.c && b1.d == b2.d

Base.@kwdef struct BB
    a::Int = 1
    b::Int = 2
    c::Int = 3
    d::Int = 4
end

StructUtils.kwarg(::StructUtils.StructStyle, ::Type{BB}) = true

struct C
end

struct D
    a::Int
    b::Float64
    c::String
end

struct LotsOfFields
    x1::String
    x2::String
    x3::String
    x4::String
    x5::String
    x6::String
    x7::String
    x8::String
    x9::String
    x10::String
    x11::String
    x12::String
    x13::String
    x14::String
    x15::String
    x16::String
    x17::String
    x18::String
    x19::String
    x20::String
    x21::String
    x22::String
    x23::String
    x24::String
    x25::String
    x26::String
    x27::String
    x28::String
    x29::String
    x30::String
    x31::String
    x32::String
    x33::String
    x34::String
    x35::String
end

struct Wrapper
    x::NamedTuple{(:a, :b), Tuple{Int, String}}
end

struct AbstractDictHolder
    d::AbstractDict
end

struct AbstractArrayHolder
    a::AbstractArray
end

struct AbstractVectorHolder
    v::AbstractVector
end

mutable struct UndefGuy
    id::Int
    name::String
    UndefGuy() = new()
end

StructUtils.noarg(::StructUtils.StructStyle, ::Type{UndefGuy}) = true

struct E
    id::Int
    a::A
end

Base.@kwdef struct F
    id::Int
    rate::Float64
    name::String
end

StructUtils.kwarg(::StructUtils.StructStyle, ::Type{F}) = true

Base.@kwdef struct G
    id::Int
    rate::Float64
    name::String
    f::F
end

StructUtils.kwarg(::StructUtils.StructStyle, ::Type{G}) = true

struct H
    id::Int
    name::String
    properties::Dict{String, Any}
    addresses::Vector{String}
end

@enum Fruit apple banana

struct I
    id::Int
    name::String
    fruit::Fruit
end

abstract type Vehicle end

struct Car <: Vehicle
    make::String
    model::String
    seatingCapacity::Int
    topSpeed::Float64
end

struct Truck <: Vehicle
    make::String
    model::String
    payloadCapacity::Float64
end

struct J
    id::Union{Int, Nothing}
    name::Union{String, Nothing}
    rate::Union{Int, Float64}
end

struct K
    id::Int
    value::Union{Float64, Missing}
end

Base.@kwdef struct System
    duration::Real = 0 # mandatory
    cwd::Union{Nothing, String} = nothing
    environment::Union{Nothing, Dict} = nothing
    batch::Union{Nothing, Dict} = nothing
    shell::Union{Nothing, Dict} = nothing
end

StructUtils.kwarg(::StructUtils.StructStyle, ::Type{System}) = true

struct L
    id::Int
    first_name::String
    rate::Float64
end

struct ThreeDates
    date::Date
    datetime::DateTime
    time::Time
end

# A date field whose wire form follows a format.
@tags struct FormattedDate
    d::Date &(dateformat="yyyy/mm/dd",)
end

struct M
    id::Int
    value::Union{Nothing,K}
end

struct Recurs
    id::Int
    value::Union{Nothing,Recurs}
end

struct N
    id::Int
    uuid::UUID
end

@tags struct O
    id::Int
    name::Union{I,L,Missing,Nothing} &(choosetype=x->isnothing(x) ? Nothing : ismissing(x) ? Missing : haskey(x, :fruit) ? I : L,)
end

@noarg mutable struct P
    id::Int
    @atomic(name::String) = "Jim"
end

struct Point
    x::Int
    y::Int
end

# Test structs for @nonstruct macro
@nonstruct struct NonStructUnit
    value::String
end

@nonstruct struct NonStructComplex
    id::Int
    data::String
end

@nonstruct struct NonStructMapping
    value::Any
end

StructUtils.lift(::Type{NonStructMapping}, value) = NonStructMapping(value)
StructUtils.lower(value::NonStructMapping) = value.value

struct NonStructMappingHolder
    value::NonStructMapping
end

struct NonStructMappingTarget
    leaf::Int
end

abstract type AbstractNonStructMappingTarget end

struct ConcreteNonStructMappingTarget <: AbstractNonStructMappingTarget
    leaf::Int
end

StructUtils.@choosetype AbstractNonStructMappingTarget source -> begin
    source isa NonStructMapping || error("expected the raw non-struct source")
    ConcreteNonStructMappingTarget
end

mutable struct NonStructMappingStyle <: StructUtils.StructStyle
    lower_calls::Int
end

function StructUtils.lower(style::NonStructMappingStyle, value::NonStructMapping)
    style.lower_calls += 1
    return value.value
end

struct NonStructCustomMakeTarget
    saw_raw_source::Bool
end

function StructUtils.make(
    style::NonStructMappingStyle,
    ::Type{NonStructCustomMakeTarget},
    source::NonStructMapping,
)
    return NonStructCustomMakeTarget(true), StructUtils.defaultstate(style)
end

struct RecursiveLowerStyle <: StructUtils.StructStyle end

struct RecursiveLowerLeaf
    value::Int
end

struct RecursiveLowerRoot
    leaf::RecursiveLowerLeaf
    label::String
end

function StructUtils.lower(
    style::RecursiveLowerStyle,
    value::Union{RecursiveLowerLeaf,RecursiveLowerRoot},
)
    result, _ = StructUtils.make(style, Dict{String,Any}, value)
    return result
end

struct Q
    id::Int
    value::MIME
end

# Union{scalar, array} disambiguation test types
struct ScalarOrVec
    val::Union{Float64, Vector{Float64}}
end

struct ScalarOrVecStr
    val::Union{String, Vector{String}}
end

struct ScalarOrVecInt
    val::Union{Int, Vector{Int}}
end

struct ScalarOrVecNothing
    val::Union{Int, Vector{Int}, Nothing}
end

struct ScalarOrVecMissing
    val::Union{Float64, Vector{Float64}, Missing}
end
Base.:(==)(a::ScalarOrVecMissing, b::ScalarOrVecMissing) = isequal(a.val, b.val)

struct ScalarOrVecNested
    id::Int
    data::Union{Float64, Vector{Float64}}
end

struct FrankenTuple
    params::Tuple{Union{Float64, Nothing}, Union{Vector{Float64}, Float64}, Union{Vector{Float64}, Float64, Nothing}}
end

# Shaped like FixedPointDecimals.FixedDecimal: a `Number` backed by a single integer
# field, where the field layout is an implementation detail and the value itself is a
# scalar. Such a type must be made by lifting a scalar source, not by reading `{"i": n}`.
struct Centi <: Real
    i::Int
end
Base.convert(::Type{Centi}, x::AbstractFloat) = Centi(round(Int, 100x))
Base.convert(::Type{Centi}, x::Integer) = Centi(100 * Int(x))
Base.:(==)(a::Centi, b::Centi) = a.i == b.i

struct CentiHolder
    x::Centi
end
Base.:(==)(a::CentiHolder, b::CentiHolder) = a.x == b.x

# A field renamed with a Symbol.
@tags struct SymbolNamed
    a::Int = 0 &(name=:A,)
end

# Absent keys for fields whose type admits `missing` or `nothing`.
struct AbsentMissing
    a::Int
    b::Union{Missing,String}
end
struct AbsentNothing
    a::Int
    b::Union{Nothing,String}
end

# Defaults whose literal type differs from the field type.
@defaults struct ConvertedDefaults
    a::Int
    b::Float64 = 1
    c::Vector{Float64} = [1, 2]
    d::Union{Nothing,Float64} = 3
end
@kwarg struct ConvertedParamDefault{T}
    a::T = 1
end
@kwarg mutable struct ConvertedMutableDefault
    a::Float64 = 1
end
# A style that declares a default for one field of a NamedTuple target.
struct NamedTupleDefaultStyle <: StructUtils.StructStyle end
StructUtils.fielddefaults(::NamedTupleDefaultStyle, ::Type{NamedTuple{(:a, :b),Tuple{Int,Int}}}) = (b=2,)

# A style-first `applyeach` overload, as a package defines for its own types.
struct PinStyle <: StructUtils.StructStyle end
struct Pinned
    x::Int
end
StructUtils.applyeach(::PinStyle, f, p::Pinned) = f("x", p.x)

# Lowers every key, so an array index would become a string if it were lowered.
struct StringKeyStyle <: StructUtils.StructStyle end
StructUtils.lowerkey(::StringKeyStyle, x) = string(x)

# A style whose keys are strings and that takes struct field names from `lowerfieldname`.
struct FieldNameStyle <: StructUtils.StructStyle end
StructUtils.lowerkey(::FieldNameStyle, s::Symbol) = String(s)
StructUtils.lowerfieldname(::FieldNameStyle, ::Symbol, str::String) = str
@tags struct NamedFields
    a::Int
    b::Int &(name="B",)
    c::Int
    d::Int
end
# Uses each key, so a key made per call cannot be optimized away.
mutable struct KeyBytes
    n::Int
end
(c::KeyBytes)(k, v) = (c.n += sizeof(k); nothing)

# A field wider than inference splits (four members) and a same-shaped array element type.
struct WideUnion
    v::Union{Nothing,Int,String,Float64,Bool}
end

struct CallableCollector
    values::Vector{Any}
end
(c::CallableCollector)(k, v) = (push!(c.values, k => v); nothing)

struct ZeroDimHolder
    a::Array{Int,0}
end

@enum UnionColor union_red union_green
struct NumberOrString
    x::Union{Float64,String}
end
struct MaybeNumberOrString
    x::Union{Nothing,Float64,String}
end
struct IntOrSymbol
    x::Union{Int,Symbol}
end
struct NarrowNumbers
    x::Union{Int32,Float32,String}
end
struct IntOrColor
    x::Union{Int,UnionColor,Date}
end

# A default computed from another field's value.
@kwarg struct DependentDefault
    a::Int
    b::Int = a + 1
end
# Fields left undefined, one with a declared default and one without.
mutable struct UndefWithDefault
    a::Int
    b::String
    c::String
    UndefWithDefault() = new()
end
StructUtils.fielddefaults(::StructUtils.StructStyle, ::Type{UndefWithDefault}) = (b="dflt",)

# Values a `Memory{Any}` boxes (numbers outside Julia's small-integer box cache,
# floats, dates, an isbits union): one such field, and eight.
struct OneBoxable
    a::Union{Nothing,Int}
end
struct EightBoxable
    a::Union{Nothing,Int}
    b::Int
    c::Float64
    d::Date
    e::DateTime
    f::Int32
    g::Float32
    h::UInt64
end
# The most fields one typed storage holds, and one more.
@eval struct Fields64
    $([:($(Symbol(:f, i))::Int) for i = 1:64]...)
end
@eval @defaults struct Fields65
    $([:($(Symbol(:f, i))::Int = -$i) for i = 1:65]...)
end
# A `lift` tag whose result is not the field type.
@tags struct WrongLift
    x::Float64 &(lift = s -> parse(Int, s),)
end
