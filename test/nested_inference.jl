# A source shaped like JSON.jl's lazy values, with separate object and array loops.
struct NestedSource
    kind::Symbol
    keys::Vector{String}
    vals::Vector{NestedSource}
    leaf::String
end
nested_obj(pairs...) = NestedSource(:object, String[first(p) for p in pairs], NestedSource[last(p) for p in pairs], "")
nested_arr(vals...) = NestedSource(:array, String[], NestedSource[vals...], "")
nested_leaf(s) = NestedSource(:leaf, String[], NestedSource[], s)

function StructUtils.applyeach(st::StructUtils.StructStyle, f, x::NestedSource)
    if x.kind === :object
        for i in eachindex(x.vals)
            ret = f(x.keys[i], x.vals[i])
            ret isa StructUtils.EarlyReturn && return ret
        end
    else
        for i in eachindex(x.vals)
            ret = f(i, x.vals[i])
            ret isa StructUtils.EarlyReturn && return ret
        end
    end
    return StructUtils.defaultstate(st)
end
StructUtils.structlike(::StructUtils.StructStyle, x::NestedSource) = x.kind === :object
StructUtils.arraylike(::StructUtils.StructStyle, x::NestedSource) = x.kind === :array
StructUtils.lift(::Type{String}, x::NestedSource) = x.leaf
StructUtils.lift(::Type{Int}, x::NestedSource) = parse(Int, x.leaf)

# Levels alternate between untagged and tagged, because a tagged struct inside an untagged one
# is what widens `applyeach` without the sink wrapper. Each level holds a vector of the level
# below next to a Dict, the shape from #98.
abstract type NestedLeaf end
struct Nested0; s::NestedLeaf; end
@tags struct Nested1; x::Vector{Nested0} &(name="xs",); m::Dict{String,Int}; end
struct Nested2; x::Vector{Nested1}; m::Dict{String,Int}; end
@tags struct Nested3; x::Vector{Nested2} &(name="xs",); m::Dict{String,Int}; end
struct Nested4; x::Vector{Nested3}; m::Dict{String,Int}; end

@testset "nested struct targets infer without widening" begin
    src = nested_obj(
        "x" => nested_arr(nested_obj("xs" => nested_arr(), "m" => nested_obj())),
        "m" => nested_obj("a" => nested_leaf("1")))
    x = StructUtils.make(Nested4, src)
    @test x.m == Dict("a" => 1) && length(x.x) == 1 && isempty(x.x[1].x)
    # On Julia 1.11 and later, a widened call (a bounded `Type{<:X}` target, or a `FieldSink`
    # without its struct type) makes the first `make` of a nested target exponential in its
    # depth. On 1.10 StructUtils calls `make` and `applyeach` directly (see `_MAXHEIGHT`) and
    # compile time stays linear, so there the test checks only the result.
    if VERSION >= v"1.11"
        makes = sinks = 0
        widened = Any[]
        for m in methods(StructUtils.make), mi in Base.specializations(m)
            params = Base.unwrap_unionall(mi.specTypes).parameters
            NestedSource in params || continue
            makes += 1
            for p in params
                p isa UnionAll && p <: Type && p.var.ub !== Any && push!(widened, mi.specTypes)
            end
        end
        for m in methods(StructUtils.applyeach), mi in Base.specializations(m)
            mi.specTypes <: Tuple{Any,Any,StructUtils.FieldSink,NestedSource} || continue
            sinks += 1
            # A sink that keeps its struct type but has an abstract style comes from unrelated
            # abstract calls into other tests' methods (seen on Julia 1.14), not from this widening.
            sink = Base.unwrap_unionall(mi.specTypes).parameters[3]
            (sink isa TypeVar || Base.unwrap_unionall(sink).parameters[1] isa TypeVar) &&
                push!(widened, mi.specTypes)
        end
        @test makes > 0 && sinks > 0
        @test isempty(widened)
    end
end

abstract type UnrelatedPolyA end
struct UnrelatedLeafA1 <: UnrelatedPolyA; a::Int; end
struct UnrelatedLeafA2 <: UnrelatedPolyA; b::String; end
StructUtils.@choosetype UnrelatedPolyA x -> x.leaf == "a" ? UnrelatedLeafA1 : UnrelatedLeafA2

abstract type UnrelatedPolyB end
struct UnrelatedLeafB1 <: UnrelatedPolyB; c::Int; end
struct UnrelatedLeafB2 <: UnrelatedPolyB; d::String; end
StructUtils.@choosetype UnrelatedPolyB x -> x.leaf == "c" ? UnrelatedLeafB1 : UnrelatedLeafB2

struct UnionAllDictHolder
    d::Union{Nothing, Dict}
    m::Union{Missing, Nothing, Dict}
end

@tags struct ChooseTypeAnyHolder
    id::Int
    any::Any &(choosetype=x -> x.leaf == "i" ? @NamedTuple{k::String, v::Int} :
                               x.leaf == "s" ? @NamedTuple{k::String, v::String} :
                               @NamedTuple{k::String, v::Int, w::String},)
end

@testset "union-all and choosetype fields infer without widening to unrelated methods" begin
    h = StructUtils.make(UnionAllDictHolder, nested_obj("d" => nested_obj("a" => nested_leaf("1"))))
    @test h.d isa Dict && h.d["a"].leaf == "1" && h.m === nothing
    @test StructUtils.make(ChooseTypeAnyHolder, nested_obj("id" => nested_leaf("1"), "any" => nested_obj("k" => nested_leaf("x"), "v" => nested_leaf("2"), "w" => nested_leaf("z")))) ==
          ChooseTypeAnyHolder(1, (k="x", v=2, w="z"))
    if VERSION >= v"1.11"
        leaked = Any[]
        for fn in (StructUtils.make, StructUtils._make_chosen, StructUtils._make_union, StructUtils.applyeach)
            for m in methods(fn), mi in Base.specializations(m)
                s = string(mi.specTypes)
                occursin("NestedSource", s) || continue
                if occursin("UnrelatedLeafA", s) || occursin("UnrelatedLeafB", s) || occursin(", Val,", s)
                    push!(leaked, mi.specTypes)
                end
            end
        end
        @test isempty(leaked)
    end
end

struct NestedCount <: NestedLeaf; n::Int; end
struct NestedText <: NestedLeaf; text::String; end
StructUtils.@choosetype NestedLeaf x -> "n" in x.keys ? NestedCount : NestedText

@testset "nested abstract fields select a concrete leaf for each element" begin
    xs = nested_arr(nested_obj("s" => nested_obj("n" => nested_leaf("2"))),
                    nested_obj("s" => nested_obj("text" => nested_leaf("abc"))))
    src = nested_obj("xs" => xs, "m" => nested_obj())
    rows = StructUtils.make(Nested1, src).x
    @test rows[1].s == NestedCount(2)
    @test rows[2].s == NestedText("abc")
end
