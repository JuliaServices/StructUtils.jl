module StructUtils

using Dates, UUIDs

export @noarg, @defaults, @tags, @kwarg, @nonstruct, Selectors

"""
    StructUtils.StructStyle

Abstract type that all concrete struct styles must subtype.
Custom struct styles allow fine-grained control over various
StructUtils.jl interface methods like `fieldtags`, `fielddefaults`,
`lift`, `lower`, etc.
"""
abstract type StructStyle end

"""
    StructUtils.DefaultStyle

Default struct style that all StructUtils.jl interface methods
are defined for by default.
"""
struct DefaultStyle <: StructStyle end

include("macros.jl")

"""
    StructUtils.parentstyle(style::StructStyle) -> Union{StructStyle, Nothing}

Return the style that `style` wraps, or `nothing` (the default).

A type-classification trait (`dictlike`, `arraylike`, `structlike`, `nulllike`,
`noarg`, `kwarg`, `fixedsizearray`) that has no method for `style` is answered by
`parentstyle(style)`. A package that wraps a caller's style in its own style type
should overload `parentstyle` rather than forward each trait: a forwarding method
like `dictlike(::Wrapper, ::Type{T}) where {T}` is ambiguous with methods like
`dictlike(::StructStyle, ::Type{MyType})`, including those `@noarg` and
`@nonstruct` define.
"""
parentstyle(::StructStyle) = nothing

# the answer of a trait `f` for a style that has no method of its own
@inline function _parenttrait(f::F, st::StructStyle, T::Type) where {F}
    p = parentstyle(st)
    return p === nothing ? f(T) : f(p, T)
end

"""
    StructUtils.dictlike(x) -> Bool
    StructUtils.dictlike(::StructStyle, x) -> Bool
    StructUtils.dictlike(::StructStyle, ::Type{T}) -> Bool

Returns `true` if `x` or type `T` is dictionary-like, `false` otherwise.
When `StructUtils.make(T, source)` is called, if `dictlike(T)` is `true`,
an instance will be `initialize`d, and then `addkeyval!`ed for each
key-value pair in `source`. Keys and values are made as the instance's
`keytype` and `valtype`, so a non-`AbstractDict` type must define both.
"""
function dictlike end

dictlike(st::StructStyle, x) = dictlike(st, typeof(x))
dictlike(st::StructStyle, T::Type) = _parenttrait(dictlike, st, T)
dictlike(::Type{<:AbstractDict}) = true
dictlike(::Type{<:AbstractVector{<:Pair}}) = true
dictlike(@nospecialize(T)) = false

"""
    StructUtils.noarg(x) -> Bool
    StructUtils.noarg(::StructStyle, x) -> Bool
    StructUtils.noarg(::StructStyle, ::Type{T}) -> Bool

Signals that `x` or type `T` is a mutable type that can be constructed by calling an empty
constructor, like `t = T()`. Automatically overloaded when structs use the
`@noarg` macro in their struct definition. The default value is `false` unless
explicitly overloaded.
"""
function noarg end

noarg(st::StructStyle, x) = noarg(st, typeof(x))
noarg(st::StructStyle, T::Type) = _parenttrait(noarg, st, T)
noarg(@nospecialize(T)) = false

"""
    StructUtils.kwarg(x) -> Bool
    StructUtils.kwarg(::StructStyle, x) -> Bool
    StructUtils.kwarg(::StructStyle, ::Type{T}) -> Bool

Signals that `x` or type `T` can be constructed by passing struct fields as keyword arguments
to the constructor, like `t = T(field1=a, field2=b, ...)`. Automatically overloaded
when structs use the `StructUtils.@kwarg` macro in their struct definition. The default value
is `false` unless explicitly overloaded.

Note that `StructUtils.@kwarg` is a separate implementation of `Base.@kwdef`, yet should
be a drop-in replacement for it.
"""
function kwarg end

kwarg(st::StructStyle, x) = kwarg(st, typeof(x))
kwarg(st::StructStyle, T::Type) = _parenttrait(kwarg, st, T)
kwarg(@nospecialize(T)) = false

"""
    StructUtils.fieldtagkey(::StructStyle) -> Symbol

Field tags defined on struct fields can be grouped by keys that are associated with
a particular struct style. This function returns the key that should be used to
retrieve field tags for a given struct style. By default, this function returns
`nothing`. An example overload might look like:

```julia
struct MySQLStyle <: StructStyle end

StructUtils.fieldtagkey(::MySQLStyle) = :mysql

@tags struct Foo
    a::Int &(mysql=(name="foo_a",),)
    b::String
end
```

In this example, when `StructUtils.make` is called on `Foo` with the `MySQLStyle` style,
only `(name="foo_a",)` will be retrieved from the field tags for `a` because the
`mysql` key is associated with the `MySQLStyle` struct style. In other words, fieldtag keys
allow custom struct styles to "namespace" field tags so structs can overload specific tags
in multiple ways for different namespaces, i.e. `a::Int &(mysql=(name="foo_a",), json=(name="json_a",))`.
"""
function fieldtagkey end

fieldtagkey(::StructStyle) = nothing

"""
    StructUtils.defaultstate(::StructStyle) -> Any

Returns the default state for a given struct style. This is used to initialize
the state of a struct when no state is provided. The default implementation
returns `nothing`.
"""
defaultstate(::StructStyle) = nothing

"""
    StructUtils.unknownfield(::StructStyle, ::Type{T}, key, value)

Called from [`StructUtils.make`](@ref) and [`StructUtils.make!`](@ref) when a
source key or index does not match any field or positional slot in the target
type `T`.

The default implementation ignores the extra input by returning
[`StructUtils.defaultstate`](@ref). Custom struct styles can overload this to
throw, return [`StructUtils.EarlyReturn`](@ref), or otherwise customize the
behavior for unknown fields.
"""
function unknownfield end

unknownfield(st::StructStyle, ::Type{T}, key, value) where {T} = defaultstate(st)

"""
    StructUtils.fieldtags(::StructStyle, ::Type{T}) -> NamedTuple
    StructUtils.fieldtags(::StructStyle, ::Type{T}, fieldname) -> NamedTuple

Returns a `NamedTuple` of field tags for the struct `T`. Field tags can be
added manually by overloading `fieldtags`, or included via convenient syntax
using the StructUtils.jl macros: `@tags`, `@noarg`, `@defaults`, or `@kwarg`.
Note this function returns the tags of *all* fields as a single NamedTuple.
"""
function fieldtags end

fieldtags(::StructStyle, T::Type)::NamedTuple{(),Tuple{}} = (;)

function fieldtags(st::StructStyle, T::Type, field)
    return _fieldtag(st, fieldtags(st, T), field)
end

function _fieldtag(st::StructStyle, ft, field)
    isempty(ft) && return (;)
    fft = get(ft, field, (;))
    ftk = fieldtagkey(st)
    return ftk === nothing ? fft : get(fft, ftk, fft)
end

@generated function _fieldtagtuple(st::StructStyle, ::Type{T}) where {T}
    t = Expr(:tuple)
    for i = 1:fieldcount(T)
        push!(t.args, :(_fieldtag(st, ft, $(QuoteNode(fieldname(T, i))))))
    end
    return quote
        Base.@_inline_meta
        ft = fieldtags(st, T)
        if isempty(ft)
            return _fieldtagtuple_public(st, T)
        else
            return $t
        end
    end
end

@generated function _fieldtagtuple_public(st::StructStyle, ::Type{T}) where {T}
    t = Expr(:tuple)
    for i = 1:fieldcount(T)
        push!(t.args, :(fieldtags(st, T, $(QuoteNode(fieldname(T, i))))))
    end
    return Expr(:block, :(Base.@_inline_meta), :(return $t))
end

"""
    StructUtils.fielddefaults(::StructStyle, ::Type{T}) -> NamedTuple
    StructUtils.fielddefault(::StructStyle, ::Type{T}, fieldname) -> NamedTuple

Returns a `NamedTuple` of field defaults for the struct `T`. Field defaults can be
added manually by overloading `fielddefaults`, or included via convenient syntax
using the StructUtils.jl macros: `@tags`, `@noarg`, `@defaults`, or `@kwarg`.
"""
function fielddefaults end

fielddefaults(::StructStyle, T::Type)::NamedTuple{(),Tuple{}} = (;)
fielddefaults(st::StructStyle, T::Type, vals) = fielddefaults(st, T)
fielddefault(st::StructStyle, T::Type, key) = get(fielddefaults(st, T), key, nothing)

"See [`fielddefaults`](@ref)."
fielddefault

"""
    StructUtils.initialize(::StructStyle, T, source) -> T

Allocate a destination for `make!(T, source)` or for `make` on a dictionary,
growable array or `noarg` type. Fixed-size `make` uses [`discover_dims`](@ref)
and [`arrayfromdata`](@ref) instead.

The default multidimensional array initializer allocates storage for the
validated shape. Construction must fill that storage completely. An overload
can instead supply a destination with defaults for a partial update. It must
initialize every cell the update may leave untouched and enforce its own
allocation limits. Calling `initialize` alone does not populate the array.
"""
function initialize end

initialize(st::StructStyle, T::Type, @nospecialize(source)) =
    arraylike(st, T) ? T(undef, 0) : T()

function initialize(st::StructStyle, ::Type{A}, source) where {A<:AbstractArray}
    if ndims(A) > 1
        dims = discover_dims(st, A, source)
        _checked_array_length(st, A, dims)
        return A(undef, dims)
    else
        return A(undef, 0)
    end
end

initialize(::StructStyle, ::Type{T}, source) where {T<:AbstractSet} = T()

"""
    StructUtils.addkeyval!(d, k, v)

Add a key-value pair to a dictionary-like object `d`. This function is called
by `StructUtils.make` when `d` is `dictlike`. The default implementation is to
call `d[k] = v` for `AbstractDict`.
"""
function addkeyval! end

addkeyval!(d::AbstractDict, k, v) = d[k] = v
addkeyval!(d::AbstractVector, k, v) = push!(d, k => v)

_keytype(d) = keytype(d)
_keytype(::AbstractVector{Pair{A,B}}) where {A,B} = A
_valtype(d) = valtype(d)
_valtype(::AbstractVector{Pair{A,B}}) where {A,B} = B

"""
    StructUtils.arraylike(x) -> Bool
    StructUtils.arraylike(::StructStyle, x) -> Bool
    StructUtils.arraylike(::StructStyle, ::Type{T}) -> Bool

Returns `true` if `x` or type `T` is array-like, `false` otherwise. This function is
called by `StructUtils.make` to determine if `T` is array-like. The default
implementation returns `true` for `<:AbstractArray`, `<:AbstractSet`, `<:Tuple`,
`<:Base.Generator`, and `<:Core.SimpleVector` types, and `false` for `<:AbstractArray{T,0}`.

Growable destinations use `push!`. See [`fixedsizearray`](@ref) for
destinations filled by index.
"""
function arraylike end

arraylike(st::StructStyle, x) = arraylike(st, typeof(x))
arraylike(st::StructStyle, T::Type) = _parenttrait(arraylike, st, T)
arraylike(::Type{<:AbstractArray{T,0}}) where {T} = false
arraylike(::Type{<:AbstractArray}) = true
arraylike(::Type{<:AbstractSet}) = true
arraylike(::Type{<:Tuple}) = true
arraylike(::Type{<:Base.Generator}) = true
arraylike(::Type{<:Core.SimpleVector}) = true
arraylike(@nospecialize(::Type)) = false
arraylike(@nospecialize(x)) = arraylike(typeof(x))

"""
    StructUtils.fixedsizearray(::Type{T}) -> Bool
    StructUtils.fixedsizearray(::StructStyle, ::Type{T}) -> Bool

Returns `true` if `T` is a fixed-size array type that should be pre-allocated
and filled via `setindex!` rather than grown via `push!`. The default
implementation returns `true` for multidimensional `<:AbstractArray` types
(ndims > 1) and `false` for everything else.

Override this for custom array types that have a fixed, known size but
are not growable (e.g. `StaticArrays.StaticArray`).
"""
function fixedsizearray end

fixedsizearray(::Type) = false
fixedsizearray(::Type{<:AbstractArray{T,N}}) where {T,N} = N > 1
fixedsizearray(::Type{<:AbstractSet}) = false
fixedsizearray(st::StructStyle, T::Type) = _parenttrait(fixedsizearray, st, T)

"""
    StructUtils.arraylimit(style::StructStyle, ::Type{T}) -> Int

Maximum number of elements in one preallocated array of type `T`. Override
this for a style to impose a smaller budget. The default inherits from
[`parentstyle`](@ref) and otherwise uses `typemax(Int)`. Exceeding the limit
throws `DimensionMismatch` before allocating the destination.

This applies to fixed-size `make` and default multidimensional initialization.
It does not count nested allocations, growable collections or caller-owned
storage, and is independent of any input size or depth limit in a reader.
"""
function arraylimit(st::StructStyle, T::Type)
    parent = parentstyle(st)
    return parent === nothing ? typemax(Int) : arraylimit(parent, T)
end

"""
    StructUtils.structlike(x) -> Bool
    StructUtils.structlike(::StructStyle, x) -> Bool
    StructUtils.structlike(::StructStyle, ::Type{T}) -> Bool

Returns `true` if `x` or type `T` is struct-like, `false` otherwise. This function is
called by `StructUtils.make` to determine if `T` is struct-like. The default
implementation returns `true` for `isstructtype(T)` and `!Base.issingletontype(T)`.

`structlike` structs are expected to be able to be constructed by the default constructor
like `T(field1, field2, ...)`.

Due to how `StructUtils.make` works, `structlike` is often overloaded to `false` by "unit"/"atom" types
where fields should be considered private to the `make` process and should instead attempt to
`lift` the `source` object into the `unit` type.
"""
function structlike end

structlike(st::StructStyle, x) = structlike(st, typeof(x))
structlike(st::StructStyle, T::Type) = _parenttrait(structlike, st, T)
structlike(::Type{<:Function}) = false
structlike(::Type{<:Module}) = false
structlike(::Type{<:AbstractArray{T,0}}) where {T} = false
structlike(::Type{<:AbstractChar}) = false
structlike(::Type{<:AbstractString}) = false
structlike(::Type{Symbol}) = false
structlike(::Type{Regex}) = false
structlike(::Type{<:Dates.TimeType}) = false
# A `Number`, including a user-defined one such as a fixed-point decimal, is
# represented by its value rather than its fields.
structlike(::Type{<:Number}) = false
# ...except multi-component numbers, which have no single scalar representation and so
# keep their field layout. Note `lower` overloads may still be used to control exactly
# which fields these serialize as.
structlike(::Type{<:Complex}) = true
structlike(::Type{<:Rational}) = true
structlike(::Type{Nothing}) = false
structlike(::Type{Missing}) = false
structlike(::Type{UUID}) = false
structlike(::Type{VersionNumber}) = false
structlike(::Type{MIME}) = false
structlike(::Type{<:NamedTuple}) = true
structlike(@nospecialize(x)) = structlike(typeof(x))
structlike(@nospecialize(T::Type)) = isstructtype(T) && !Base.issingletontype(T)

"""
    StructUtils.nulllike(x) -> Bool
    StructUtils.nulllike(::StructStyle, x) -> Bool
    StructUtils.nulllike(::StructStyle, ::Type{T}) -> Bool

Returns `true` if `x` or type `T` is null-like, `false` otherwise. This function is
mainly used in the `make!` implementation to determine if a
`Union` type can be narrowed by excluding `nulllike` types like `Nothing` and `Missing`.
"""
function nulllike end

nulllike(st::StructStyle, x) = nulllike(st, typeof(x))
nulllike(st::StructStyle, T::Type) = _parenttrait(nulllike, st, T)
nulllike(@nospecialize(T)) = T === Missing || T === Nothing

"""
    StructUtils.lower(x) -> x
    StructUtils.lower(::StructStyle, x) -> x

Domain value transformation function. This function is called by
`StructUtils.applyeach` on each value in the `source` object before
calling the apply function. By default, `lower` is the identity function.
This allows a domain transformation of values according to the
style used.

When [`StructUtils.make`](@ref) uses a structural or container builder, it
also calls `lower` once on a root source that is not struct-like. Struct-like
root sources are traversed directly, so their `lower` methods may call `make`
to reuse its field mapping without recursion.
"""
function lower end

lower(::StructStyle, x) = lower(x)
lower(x) = x

function lower(st::StructStyle, x, tags)
    # there are a few builtin tags supported
    if x isa Dates.TimeType && haskey(tags, :dateformat)
        return Dates.format(x, tags.dateformat)
    elseif haskey(tags, :lower)
        return tags.lower(x)
    else
        return lower(st, x)
    end
end

"""
    StructUtils.lowerkey(x) -> x
    StructUtils.lowerkey(style::StructUtils.StructStyle, x) -> x

Allows customizing how a value is lowered when used specifically as a key.
By default, calls [`StructUtils.lower`](@ref). Called from [`StructUtils.applyeach`](@ref)
on the key or index before passed to the key-value function.

### Example

```julia
struct Point
    x::Int; y::Int
end

# lower a Point as a single string value
StructUtils.lowerkey(::StructUtils.StructStyle, p::Point) = "\$(p.x)_\$(p.y)"

d = Dict(Point(1, 2) => 99)

StructUtils.make(Dict{String, Dict{String, Point}}, Dict(Point(1, 2) => Dict(Point(3, 4) => Point(5, 6))))
# Dict{String, Dict{String, Point}} with 1 entry:
#   "1_2" => Dict("3_4"=>Point(5, 6))
```

For loss-less round-tripping also provide a [`StructUtils.liftkey`](@ref) overload to "lift" the key back.
"""
lowerkey(::StructStyle, x) = lowerkey(x)
lowerkey(x) = x

"""
    StructUtils.lowerfieldname(style::StructStyle, name::Symbol, str::String)

Return the key [`StructUtils.applyeach`](@ref) passes for the struct field `name` when
the field has no `name` tag. This is an internal, experimental integration hook. `str` is
`String(name)`, made once when `applyeach` is compiled for the struct type, so a style
whose keys are strings can return it rather than make a new `String` for every field on
every call. The default is `lowerkey(style, name)`; a method must return a key equal to
what `lowerkey(style, name)` returns.
"""
lowerfieldname(st::StructStyle, name::Symbol, str::String) = lowerkey(st, name)

"""
    StructUtils.lift(::Type{T}, x) -> T
    StructUtils.lift(::StructStyle, ::Type{T}, x) -> Tuple{T, Any}

Lifts a value `x` to a type `T`. This function is called by `StructUtils.make`
to lift unit/atom values to the appropriate type. The default implementation is
the identity function for most types, but it also includes special cases
for `Symbol`, `Char`, `UUID`, `VersionNumber`, `MIME`, `Regex`, and `TimeType` types to be
constructed from strings. For a `Union` target that `x` is not an instance of, `x` is lifted
into one member: for a number, the first numeric member (an integer type for an integer and a
float type for a float, when there is one); for a string, `String`, or else the only member
that is not a number, `Nothing`, or `Missing`.
Allows transforming a "domain value" that may be some primitive representation
into a more complex Julia type.

The method with a `StructStyle` argument should return a tuple of the lifted value and any side-effect state
derived from lifting the value.
"""
function lift end

lift(::Type{Symbol}, x) = Symbol(x)
lift(::Type{String}, x::Symbol) = String(x)
function lift(::Type{T}, x) where {T}
    # `convert` to a Union only accepts an instance of a member
    if T isa Union && !(x isa T)
        M = _scalarmember(T, typeof(x))
        M === nothing || return lift(M, x)
    end
    return Base.issingletontype(T) ? T() : convert(T, x)
end

# The member of the Union `T` that a scalar of type `X` lifts into: for a number, the
# first numeric member, preferring an integer type for an integer and a float type for
# a float; for a string, `String`, or else the only member that is not a number or a
# null. `nothing` when there is no such member.
@generated function _scalarmember(::Type{T}, ::Type{X}) where {T,X}
    members = Base.uniontypes(T)
    if X <: Number
        numbers = [M for M in members if M <: Number]
        kind = X <: Integer ? Integer : X <: AbstractFloat ? AbstractFloat : Number
        preferred = [M for M in numbers if M <: kind]
        member = isempty(preferred) ? (isempty(numbers) ? nothing : first(numbers)) : first(preferred)
    elseif X <: AbstractString
        others = [M for M in members if !(M <: Number) && M !== Nothing && M !== Missing]
        member = String in members ? String : length(others) == 1 ? only(others) : nothing
    else
        member = nothing
    end
    return member === nothing ? :(return nothing) : :(return $member)
end
lift(::Type{>:Missing}, ::Nothing) = missing
lift(::Type{>:Nothing}, ::Nothing) = nothing
lift(::Type{>:Union{Missing,Nothing}}, ::Nothing) = nothing
lift(::Type{>:Union{Missing,Nothing}}, ::Missing) = missing
lift(::Type{Char}, x::AbstractString) = length(x) == 1 ? x[1] : throw(ArgumentError("expected single character, got $x"))
lift(::Type{UUID}, x::AbstractString) = UUID(x)
lift(::Type{VersionNumber}, x::AbstractString) = VersionNumber(x)
lift(::Type{MIME}, x::AbstractString) = MIME(x)
lift(::Type{Regex}, x::AbstractString) = Regex(x)
lift(::Type{T}, x::AbstractString) where {T<:Dates.TimeType} = T(x)
lift(::Type{Dates.Date}, x::AbstractString) = _liftdate(String(x))
lift(::Type{Dates.DateTime}, x::AbstractString) = _liftdatetime(String(x))
lift(::Type{Dates.Time}, x::AbstractString) = _lifttime(String(x))

# ISO 8601 parsers for the three core Dates types. The `Date(str)` family
# routes through the DateFormat machinery, whose token handling and
# diagnostics are too dynamic for static compilation (`juliac --trim`); these
# accept exactly the grammar the default formats do — variable-width numeric
# fields, an optional year sign, progressively optional smaller fields, and a
# fraction — and construct through the validating constructors. A `DateTime`
# fraction has millisecond precision. Follow the running Dates for trailing
# zeros and for the precision of a `Time` fraction.

# JuliaLang/julia@a1f31d9 allows extra zeros after the milliseconds in
# DateTime(str). Probe the constructor itself, since tryparse differed earlier.
const _DATETIME_TRAILING_ZEROS = try
    Dates.DateTime("2000-01-01T00:00:00.1230")
    true
catch err
    err isa ArgumentError || rethrow()
    false
end

# Julia 1.14 parses a `Time` fraction to the nanosecond (Dates' `n` format code);
# earlier versions stop at the millisecond. Follow the running Dates.
const _TIME_FRACTION_DIGITS = try
    Dates.Time("00:00:00.000000001")
    9
catch err
    err isa ArgumentError || rethrow()
    3
end

@inline function _isodigits(s::String, i::Int, maxwidth::Int)
    n = ncodeunits(s)
    value = 0
    width = 0
    while i <= n && width < maxwidth
        b = codeunit(s, i)
        (UInt8('0') <= b <= UInt8('9')) || break
        value = 10 * value + Int(b - UInt8('0'))
        i += 1
        width += 1
    end
    return width == 0 ? -1 : value, i
end

@inline _isochar(s::String, i::Int, c::Char) =
    i <= ncodeunits(s) && codeunit(s, i) == UInt8(c)

# The default formats treat input as the token sequence
# `y - m - d T H : M : S . s` (dates stop after `d`, times start at `H`):
# numeric fields are variable-width, the year may carry a sign, delimiters
# must match in exact order, and input may end after any complete token —
# remaining fields default. A missing numeric field, a wrong delimiter, or
# trailing content is an error.
macro _isofield(var, maxwidth)
    esc(quote
        i > n && @goto done
        $var, i = _isodigits(s, i, $maxwidth)
        $var == -1 && throw(ArgumentError(errmsg))
    end)
end

macro _isodelim(c)
    esc(quote
        i > n && @goto done
        codeunit(s, i) == UInt8($c) || throw(ArgumentError(errmsg))
        i += 1
    end)
end

# Reads up to `fracdigits` fraction digits; the result counts units of 10^-fracdigits
# seconds. With `extrazeros`, zero digits may follow them.
function _isoparse(s::String, withdate::Bool, withtime::Bool, fracdigits::Int=3,
                   extrazeros::Bool=false)
    errmsg = withtime ? (withdate ? "invalid ISO 8601 date-time" : "invalid ISO 8601 time") : "invalid ISO 8601 date"
    n = ncodeunits(s)
    i = 1
    y = 0
    m = 1
    d = 1
    h = 0
    mi = 0
    sec = 0
    frac = 0
    if withdate
        negative = _isochar(s, i, '-')
        (negative || _isochar(s, i, '+')) && (i += 1)
        y, i = _isodigits(s, i, 18)
        y == -1 && throw(ArgumentError(errmsg))
        negative && (y = -y)
        @_isodelim '-'
        @_isofield m 2
        @_isodelim '-'
        @_isofield d 2
        withtime || @goto done
        @_isodelim 'T'
        @_isofield h 2
    else
        # the leading field is required: time-only input may not be empty
        h, i = _isodigits(s, i, 2)
        h == -1 && throw(ArgumentError(errmsg))
    end
    @_isodelim ':'
    @_isofield mi 2
    @_isodelim ':'
    @_isofield sec 2
    @_isodelim '.'
    i > n && @goto done
    fraction_start = i
    frac, i = _isodigits(s, i, fracdigits)
    frac == -1 && throw(ArgumentError(errmsg))
    # scale as if right-padded: ".4" is 400 milliseconds
    for _ = 1:(fracdigits - (i - fraction_start))
        frac *= 10
    end
    while extrazeros && _isochar(s, i, '0')
        i += 1
    end
    @label done
    i > n || throw(ArgumentError(errmsg))
    return y, m, d, h, mi, sec, frac
end

function _liftdate(s::String)
    y, m, d, _, _, _, _ = _isoparse(s, true, false)
    return Dates.Date(y, m, d)
end

function _liftdatetime(s::String)
    # `DateTime(str)` rejects time-zone designators, but RFC 3339 date-times
    # with an offset — `2026-08-07T15:00:00Z`, `…+02:00` — are what most JSON
    # producers emit. Accept them here and normalize to UTC; without an
    # offset the value is taken as-is, exactly like the constructor.
    n = ncodeunits(s)
    offsetminutes = 0
    body = s
    if n > 1 && codeunit(s, n) == UInt8('Z') &&
       any(i -> codeunit(s, i) == UInt8('T'), 1:(n - 1))
        body = String(view(codeunits(s), 1:(n - 1)))
    elseif n >= 6 &&
           (codeunit(s, n - 5) == UInt8('+') || codeunit(s, n - 5) == UInt8('-')) &&
           codeunit(s, n - 2) == UInt8(':') &&
           # require a 'T' before the sign so a date's own '-' never matches
           any(i -> codeunit(s, i) == UInt8('T'), 1:(n - 6))
        all(i -> UInt8('0') <= codeunit(s, i) <= UInt8('9'), (n - 4, n - 3, n - 1, n)) ||
            throw(ArgumentError("invalid ISO 8601 date-time"))
        hours = 10 * Int(codeunit(s, n - 4) - UInt8('0')) +
                Int(codeunit(s, n - 3) - UInt8('0'))
        minutes = 10 * Int(codeunit(s, n - 1) - UInt8('0')) +
                  Int(codeunit(s, n) - UInt8('0'))
        offsetminutes = (codeunit(s, n - 5) == UInt8('+') ? -1 : 1) *
                        (60 * hours + minutes)
        body = String(view(codeunits(s), 1:(n - 6)))
    end
    y, m, d, h, mi, sec, ms = _isoparse(body, true, true, 3, _DATETIME_TRAILING_ZEROS)
    value = Dates.DateTime(y, m, d, h, mi, sec, ms)
    return offsetminutes == 0 ? value : value + Dates.Minute(offsetminutes)
end

function _lifttime(s::String)
    _, _, _, h, mi, sec, frac = _isoparse(s, false, true, _TIME_FRACTION_DIGITS, true)
    ms, rest = divrem(frac * 10^(9 - _TIME_FRACTION_DIGITS), 1_000_000)
    us, ns = divrem(rest, 1_000)
    return Dates.Time(h, mi, sec, ms, us, ns)
end

# Compare a Symbol's name with a string without making a Symbol from the string:
# Symbols are never freed, so interning parsed input would keep every distinct
# value in memory for good.
function symbolnameeq(sym::Symbol, x::AbstractString)
    codeunit(x) === UInt8 || return symbolnameeq(sym, String(x))
    p = Base.unsafe_convert(Ptr{UInt8}, sym)
    n = ncodeunits(x)
    for i in 1:n
        b = unsafe_load(p, i)
        (b == 0x00 || b != codeunit(x, i)) && return false
    end
    return unsafe_load(p, n + 1) == 0x00
end

function lift(::Type{T}, x::AbstractString) where {T<:Enum}
    for (k, v) in Base.Enums.namemap(T)
        symbolnameeq(v, x) && return T(k)
    end
    throw(ArgumentError("invalid `$T` string value: \"$x\""))
end

lift(st::StructStyle, ::Type{T}, x) where {T} = lift(T, x), defaultstate(st)

# bit of an odd case, but support 0-dimensional array lifting from scalar value
function lift(st::StructStyle, ::Type{A}, x) where {A<:AbstractArray{T,0}} where {T}
    m = A(undef)
    m[1], _ = lift(st, T, x)
    return m, defaultstate(st)
end

function lift(st::StructStyle, ::Type{T}, x, tags) where {T}
    if haskey(tags, :lift)
        return tags.lift(x), defaultstate(st)
    # a `dateformat` describes the text form, so a source that is already a date lifts as usual
    elseif T <: Dates.TimeType && x isa AbstractString && haskey(tags, :dateformat)
        if tags.dateformat isa String
            return parse(T, x, Dates.DateFormat(tags.dateformat)), defaultstate(st)
        else
            return parse(T, x, tags.dateformat), defaultstate(st)
        end
    else
        return lift(st, T, x)
    end
end

"""
    StructUtils.liftkey(::Type{T}, x) -> x
    StructUtils.liftkey(style::StructStyle, ::Type{T}, x) -> x

Allows customizing how a key is lifted before being passed to [`addkeyval!`](@ref)
in `dictlike` construction.

By default, calls [`StructUtils.lift`](@ref).

### Example

```julia
struct Point
    x::Int; y::Int
end

# lift a Point from a string value
StructUtils.liftkey(::StructUtils.StructStyle, x::String) = Point(parse(Int, split(x, "_")[1]), parse(Int, split(x, "_")[2]))

d = Dict("1_2" => 99)
StructUtils.make(Dict{Point, Int}, Dict("1_2" => 99))
# Dict{Point, Int} with 1 entry:
#   Point(1, 2) => 99
```

For loss-less round-tripping also provide a [`StructUtils.lowerkey`](@ref) overload to "lower" the key.
"""
function liftkey end

liftkey(::StructStyle, ::Type{T}, x) where {T} = liftkey(T, x)
liftkey(::Type{T}, x) where {T} = lift(T, x)
liftkey(f, st::StructStyle, ::Type{T}, x) where {T} = f(liftkey(st, T, x))

"""
    StructUtils.applyeach(style, f, x) -> Union{StructUtils.EarlyReturn, Nothing}

A custom `foreach`-like function that operates specifically on `(key, val)` or `(ind, val)` pairs,
and supports short-circuiting (via `StructUtils.EarlyReturn`). It also supports a `StructStyle` argument
to allow for style-specific behavior for non-owned types.

For each key-value or index-value pair in `x`, call `f(k, v)`.
If `f` returns a `StructUtils.EarlyReturn` instance, `applyeach` should
return the `EarlyReturn` immediately and stop iterating (i.e. short-circuit).
Otherwise, the return value of `f` can be ignored and iteration continues.

Key types are generally expected to be Symbols, Strings, or Integers.

An example overload of `applyeach` for a generic iterable would be:

```julia
function StructUtils.applyeach(style::StructUtils.StructStyle, f, x::MyIterable)
    for (i, v) in enumerate(x)
        ret = f(StructUtils.lowerkey(style, i), StructUtils.lower(style, v))
        # if `f` returns EarlyReturn, return immediately
        ret isa StructUtils.EarlyReturn && return ret
    end
    return
end
```

Note that `applyeach` must include the `style` argument when overloading.

Before applying `f`, keys and indices pass through `StructUtils.lowerkey(style, k)`
and values pass through `StructUtils.lower(style, v)`.
The callback-first forms `applyeach(f, x)` and `applyeach(f, style, x)` also accept callable
structs. Define overloads in style-first order.

If a value is `#undef` or otherwise not defined, the `f` function should generally be called with `nothing` or skipped.
"""
function applyeach end

"""
    StructUtils.EarlyReturn{T}

A wrapper type that can be used in function arguments to `applyeach`
to short-circuit iteration and return a value from `applyeach`.

Example usage:

```julia
function find_needle_in_haystack(haystack, needle)
    ret = applyeach(haystack) do k, v
        k == needle && return StructUtils.EarlyReturn(v)
    end
    ret isa StructUtils.EarlyReturn && return ret.value
    throw(ArgumentError("needle not found in haystack"))
end
```
"""
struct EarlyReturn{T}
    value::T
end

struct _MatchedState{T}
    value::T
end

applyeach(f, x) = applyeach(DefaultStyle(), f, x)
# Leave both leading arguments unconstrained so every style-first overload is more
# specific, without excluding callable structs from the callback-first form.
function applyeach(f, st, x)
    st isa StructStyle || throw(MethodError(applyeach, (f, st, x)))
    return applyeach(st, f, x)
end

# `f(key, lower(st, val))` with `val` narrowed to one member of the union `U` at a time.
# Inference splits a union of at most four members, and none inside a recursive cycle, so a
# wider union or one met while recursing (a tree of structs) would reach `f` as one dynamic
# call; each `isa` branch here is a statically resolved call instead.
@generated function _applysplit(f, key, val, ::Type{U}, st, tags) where {U}
    call = tags === Nothing ? :(f(key, lower(st, val))) : :(f(key, lower(st, val, tags)))
    ex = call
    if U isa Union
        for M in reverse(Base.uniontypes(U))
            ex = :(val isa $M ? $call : $ex)
        end
    end
    # Wide struct unions otherwise duplicate the ladder at every field. Keep one
    # compiled helper; array loops still benefit from inlining the same ladder.
    if tags !== Nothing && U isa Union && length(Base.uniontypes(U)) > 4
        return quote
            Base.@_noinline_meta
            $ex
        end
    end
    return ex
end

function applyeach(st::StructStyle, f, x::AbstractArray)
    for i in eachindex(x)
        ret = if @inbounds(isassigned(x, i))
            eltype(x) isa Union ? _applysplit(f, lowerkey(st, i), @inbounds(x[i]), eltype(x), st, nothing) :
                f(lowerkey(st, i), lower(st, @inbounds(x[i])))
        else
            f(lowerkey(st, i), lower(st, nothing))
        end
        ret isa EarlyReturn && return ret
    end
    return defaultstate(st)
end

# special-case Pair vectors to act like Dicts
function applyeach(st::StructStyle, f, x::AbstractVector{Pair{K,V}}) where {K,V}
    for (k, v) in x
        ret = f(lowerkey(st, k), lower(st, v))
        ret isa EarlyReturn && return ret
    end
    return defaultstate(st)
end

# special-case Pair to act like key-value object
function applyeach(st::StructStyle, f, x::Pair)
    ret = f(lowerkey(st, x.first), lower(st, x.second))
    ret isa EarlyReturn && return ret
    return defaultstate(st)
end

# appropriate definition for iterables that
# can't have #undef values
function applyeach(st::StructStyle, f, x::Union{AbstractSet,Base.Generator,Core.SimpleVector})
    for (i, v) in enumerate(x)
        ret = f(lowerkey(st, i), lower(st, v))
        ret isa EarlyReturn && return ret
    end
    return defaultstate(st)
end

# generic definition for Tuple, NamedTuple, structs
# Defaults are read only for an undefined field: `fielddefaults(st, T)` cannot see the
# struct's values, so a default computed from another field cannot be evaluated there.
function applyeach(st::StructStyle, f, x::T) where {T}
    if @generated
        N = fieldcount(T)
        ex = Expr(:block)
        for i = 1:N
            fname = Meta.quot(fieldname(T, i))
            # a Tuple's field names are its indices
            namekey = fieldname(T, i) isa Symbol ?
                :(lowerfieldname(st, $fname, $(String(fieldname(T, i))))) : :(lowerkey(st, $fname))
            keyex = :(haskey(ftags, :name) ? lowerkey(st, ftags.name) : $namekey)
            FT = fieldtype(T, i)
            valex = FT isa Union ? :(_applysplit(f, $keyex, getfield(x, $i), $FT, st, ftags)) :
                                   :(f($keyex, lower(st, getfield(x, $i), ftags)))
            push!(ex.args, quote
                ftags = fieldtags(st, T, $fname)
                if !haskey(ftags, :ignore) || !ftags.ignore
                    ret = if isdefined(x, $i)
                        $valex
                    else
                        defs = fielddefaults(st, T)
                        if haskey(defs, $fname)
                            f($keyex, lower(st, defs[$fname], ftags))
                        else
                            f($keyex, lower(st, nothing, ftags))
                        end
                    end
                    ret isa EarlyReturn && return ret
                end
            end)
        end
        push!(ex.args, :(return defaultstate(st)))
        return ex
    else
        for i = 1:fieldcount(T)
            fname = fieldname(T, i)
            ftags = fieldtags(st, T, fname)
            if !haskey(ftags, :ignore) || !ftags.ignore
                key = haskey(ftags, :name) ? lowerkey(st, ftags.name) :
                      fname isa Symbol ? lowerfieldname(st, fname, String(fname)) : lowerkey(st, fname)
                ret = if isdefined(x, i)
                    f(key, lower(st, getfield(x, i), ftags))
                else
                    defs = fielddefaults(st, T)
                    if haskey(defs, fname)
                        f(key, lower(st, defs[fname], ftags))
                    else
                        f(key, lower(st, nothing, ftags))
                    end
                end
                ret isa EarlyReturn && return ret
            end
        end
        return defaultstate(st)
    end
end

function applyeach(st::StructStyle, f, x::AbstractDict)
    for (k, v) in x
        ret = f(lowerkey(st, k), lower(st, v))
        ret isa EarlyReturn && return ret
    end
    return defaultstate(st)
end

_setfield!(x, i, v) = setfield!(x, i, v, Base.isfieldatomic(typeof(x), i) ? :sequentially_consistent : :not_atomic)

keyeq(a::Symbol, b::String) = a === Symbol(b)
keyeq(a::AbstractString, b::Symbol) = symbolnameeq(b, a)
keyeq(a, b::String) = string(a) == b
keyeq(a::AbstractString, b::String) = String(a) == b
keyeq(a, b::Tuple) = any(keyeq(a), b)
keyeq(a, b) = isequal(a, b)
keyeq(x) = y -> keyeq(x, y)

macro _f(i)
    esc(:(x = f($i); x isa EarlyReturn && return x.value))
end

@generated function _foreach(f, ::Type{T}) where {T}
    # marked inline since this benefits from constant propagation of `n`
    n = fieldcount(T)
    ex = Expr(:block)
    push!(ex.args, :(Base.@_inline_meta))
    for i = 1:n
        push!(ex.args, :(@_f($i)))
    end
    return ex
    return
end

# helper closure that computes the length of an applyeach source
# note that it should be used sparingly/carefully since it consumes
# the source object and we generally want to do a single pass
struct LengthClosure
    len::Ptr{Int}
end

(f::LengthClosure)(_, _) = unsafe_store!(f.len, unsafe_load(f.len) + 1)

function applylength(x)
    ref = Ref(0)
    GC.@preserve ref begin
        lc = LengthClosure(Base.unsafe_convert(Ptr{Int}, ref))
        StructUtils.applyeach(lc, x)
        return unsafe_load(lc.len)
    end
end

# Check the entire inferred shape before sizing the destination. Share one
# counter per axis across siblings, with axis 1 at the innermost level.
mutable struct _ShapeScan{S}
    style::S
    dims::Vector{Int}
    counts::Vector{Int}
    axis::Int
end

function _measure_axis!(scan::_ShapeScan, x)
    arraylike(scan.style, x) || throw(DimensionMismatch("expected a nested array"))
    d = scan.axis
    scan.counts[d] = 0
    # As with applylength, measure the source without applying user conversions.
    state = applyeach(scan, x)
    n = scan.counts[d]
    expected = scan.dims[d]
    expected == -1 || expected == n || throw(DimensionMismatch("inconsistent array dimensions"))
    scan.dims[d] = n
    return state
end

function (scan::_ShapeScan)(_, v)
    d = scan.axis
    scan.counts[d] = Base.checked_add(scan.counts[d], 1)
    d == 1 && return nothing # an array-valued element is a single value
    scan.axis = d - 1
    state = _measure_axis!(scan, v)
    scan.axis = d
    return state
end

# Keep a literal rank visible to inference, including in trimmed builds.
@inline function discover_dims(style, x, ndims::Int)
    ndims == 1 && return (applylength(x),)
    return _discover_dims(style, x, Val(ndims))
end

function _discover_dims(style, x, ::Val{N}) where {N}
    scan = _ShapeScan(style, fill(-1, N), zeros(Int, N), N)
    _measure_axis!(scan, x)
    # An empty outer array leaves all unobserved inner dimensions empty.
    return ntuple(d -> max(scan.dims[d], 0), Val(N))
end

function _checked_array_length(style, ::Type{T}, dims) where {T}
    if T <: AbstractArray && length(dims) != ndims(T)
        throw(DimensionMismatch("wrong number of array dimensions"))
    end
    n = 1
    for d in dims
        d isa Integer && d >= 0 || throw(DimensionMismatch("expected nonnegative integer dimensions"))
        n = Base.checked_mul(n, Int(d))
    end
    n <= arraylimit(style, T) || throw(DimensionMismatch("array exceeds element limit"))
    Base.checked_mul(n, Base.elsize(Vector{eltype(T)}))
    return n
end

"""
    StructUtils.discover_dims(style, ::Type{T}, source) -> Tuple

Discover the dimensions for a fixed-size array type `T`. By default,
checks that the nested source has a consistent length at every axis before
allocation. Inferred shapes require a repeatable source. Override for types
where dimensions are encoded in the type itself (e.g. `StaticArrays.StaticArray`)
to support a single traversal. Return nonnegative integer dimensions in
Julia axis order.
"""
discover_dims(style, ::Type{T}, source) where {T} = discover_dims(style, source, ndims(T))

"""
    StructUtils.arrayfromdata(::Type{T}, mem, dims::Tuple) -> T

Convert a filled data buffer `mem` with shape `dims` into the target array
type `T`. Called at the end of `makearray` for `fixedsizearray` types.
"""
function arrayfromdata end

arrayfromdata(::Type{T}, buf::Vector, dims::Tuple) where {T<:AbstractArray} =
    reshape(buf, dims)

if VERSION >= v"1.11"
    arrayfromdata(::Type{T}, mem::Memory, dims::Tuple) where {T<:AbstractArray} =
        Base.wrap(Array, Base.memoryref(mem), dims)
end

struct MultiDimClosure{S,A}
    style::S
    arr::A
    dims::Vector{Int}
    cur_dim::Base.RefValue{Int}
    # elements set so far, by linear index; `nothing` when updating an existing array,
    # which may be updated only in part
    filled::Union{Nothing,BitVector}
end

MultiDimClosure(style, arr, dims, cur_dim) = MultiDimClosure(style, arr, dims, cur_dim, nothing)

function (f::MultiDimClosure{S,A})(i::Int, val) where {S,A}
    if f.filled !== nothing
        1 <= i <= size(f.arr, f.cur_dim[]) || throw(DimensionMismatch("input exceeds multidimensional array shape"))
    end
    f.dims[f.cur_dim[]] = i
    if arraylike(f.style, val) && f.cur_dim[] > 1
        f.cur_dim[] -= 1
        st = applyeach(f.style, f, val)
        f.cur_dim[] += 1
    elseif f.filled === nothing
        val, st = make(f.style, eltype(f.arr), val)
        setindex!(f.arr, val, f.dims...)
    else
        for d in 1:(f.cur_dim[] - 1)
            size(f.arr, d) == 1 || throw(DimensionMismatch("only singleton axes can be omitted"))
        end
        indices = ntuple(dim -> f.dims[dim], Val(ndims(f.arr)))
        checkbounds(Bool, f.arr, indices...) || throw(DimensionMismatch("input exceeds multidimensional array shape"))
        val, st = make(f.style, eltype(f.arr), val)
        f.arr[indices...] = val
        f.filled[LinearIndices(f.arr)[indices...]] = true
    end
    return st
end

struct MultiDimValFunc{S,A}
    style::S
    arr::A
    dims::Vector{Int}
end

(f::MultiDimValFunc{S,A})(x) where {S,A} = setindex!(f.arr, x, f.dims...)

"""
    StructUtils.make(T, source) -> T
    StructUtils.make(T, source, style) -> T
    StructUtils.make(style, T, source) -> Tuple{T, Any}
    StructUtils.make!(style, x::T, source)
    StructUtils.make!(T, source; style=DefaultStyle()) -> T
    StructUtils.make!(x, source; style=DefaultStyle())

Construct a struct of type `T` from `source` using the given `style`. The `source` can be any
type of object, and the `style` can be any `StructStyle` subtype (default `StructUtils.DefaultStyle()`).

`make` will use any knowledge of `noarg`, `arraylike`, or `dictlike` in order to
determine how to construct an instance of `T`. The fallback for structs is to rely on
the automatic "all argument" constructor that structs have defined by default (e.g. `T(fields...)`).

`make` calls `applyeach` on the `source` object, where the key-value pairs
from `source` will be used in constructing `T`.

For a multidimensional array, `make` and the default `make!(T, source)`
require complete coverage. Inferred dimensions require one level of nesting
per axis and equal lengths at each level, with the innermost axis first.
Array-valued elements can have different lengths. A type with known dimensions
can omit inner singleton axes. Integer keys select positions and later writes
to the same position win. Inconsistent shapes or missing positions throw
`DimensionMismatch`. See [`arraylimit`](@ref) for an optional element budget.

Before structural construction, `make` calls [`StructUtils.lower`](@ref) on a
root source for which [`StructUtils.structlike`](@ref) is `false`. Struct-like
root sources are traversed directly. `applyeach` still lowers their nested
values.

The 3rd definition takes a `style` argument, allowing for overloads of non-owned types `T`.
The main difference between this and the 2nd definition is that the 3rd definition allows for
the `make` function to return a tuple of the constructed struct and any side-effect state
derived from making the struct.

Passing a mutable instance to `make!` updates only the supplied positions or
fields. The type form `make!(T, source)` calls [`initialize`](@ref) and returns
the resulting instance. A custom initializer can supply defaults for omitted
positions, just like an existing instance.

For structs, `fieldtags` will be accounted for and certain tags can be used
to influence the construction of the struct.
"""
function make end

function make(::Type{T}, source, style::StructStyle=DefaultStyle()) where {T}
    x, _ = make(style, T, source)
    return x
end

if isdefined(Base, :delete) && applicable(Base.delete, (a=1,), :a)
    const _delete = Base.delete
else
    Base.@constprop :aggressive function delete(a::NamedTuple{an}, field::Symbol) where {an}
        names = Base.diff_names(an, (field,))
        NamedTuple{names}(a)
    end
    const _delete = delete
end

# Abstract collection targets are not constructible, so when the incoming value
# already satisfies the abstract type we must preserve it instead of rebuilding.
@inline abstractcollectionpassthrough(style::StructStyle, ::Type{T}, source) where {T} =
    isabstracttype(T) && source isa T && (dictlike(style, T) || arraylike(style, T))

# Non-struct sources opt into representation lowering at the root. Structural
# sources stay intact so a custom `lower` method can call `make` to traverse
# their fields without immediately calling itself again.
@inline _lowerrootsource(style::StructStyle, source) =
    structlike(style, source) ? source : lower(style, source)

# Optional integrations can select a target when one member of a Union has
# package-specific meaning. Returning `nothing` leaves the normal Union
# disambiguation unchanged.
@inline _unionmember(
    ::StructStyle,
    ::Type{T},
    ::Type{M},
    @nospecialize(source),
) where {T,M} = nothing

@inline _unionbody(T::Type) = T isa UnionAll ? Base.unwrap_unionall(T) : T
@inline _isuniontype(T::Type) = _unionbody(T) isa Union
@inline _rewrapunionmember(T::Type, member) =
    T isa UnionAll ? Base.rewrap_unionall(member, T) : member

# Keep member types constant so extension dispatch remains visible to trimming.
@generated function _unionmembers(::Type{T}) where {T}
    return QuoteNode(Tuple(Base.uniontypes(_unionbody(T))))
end

@generated function _specialuniontype(style::StructStyle, ::Type{T}, source) where {T}
    ex = Expr(:block)
    for member in Base.uniontypes(_unionbody(T))
        push!(ex.args, quote
            selected = _unionmember(style, T, $member, source)
            selected === nothing || return _rewrapunionmember(T, selected)
        end)
    end
    push!(ex.args, :(return nothing))
    return ex
end

# Exactly one array-like member and one scalar member can be told apart by the shape of
# the source, so only a two-member union (after Nothing/Missing were peeled) qualifies.
@generated function _uniontype(style::StructStyle, ::Type{T}, source) where {T}
    members = Base.uniontypes(_unionbody(T))
    length(members) == 2 || return :(return nothing)
    a, b = members
    return quote
        aa = arraylike(style, $a)
        ba = arraylike(style, $b)
        if aa && !ba
            return _rewrapunionmember(T, arraylike(style, source) ? $a : $b)
        elseif ba && !aa
            return _rewrapunionmember(T, arraylike(style, source) ? $b : $a)
        end
        return nothing
    end
end

# A field tag or @choosetype can select several possible types. Specialize on
# each chosen type before re-entering four-argument make so inference doesn't
# widen the recursive call to include unrelated constructors.
@inline _make_chosen(style, ::Type{T}, source, tags) where {T} =
    make(style, T, source, tags)

# Re-enter public make after peeling each nullable member so custom methods
# can handle the remaining type. Only unions need a Val. Wrapping a target
# like Dict after peeling Nothing can widen Val{Dict} to bare Val.
function make(style::StructStyle, ::Type{T}, source, tags) where {T}
    if haskey(tags, :choosetype)
        return _make_chosen(style, tags.choosetype(source), source, _delete(tags, :choosetype))
    end
    if T !== Any && _isuniontype(T)
        return _make_union(style, Val{T}(), source, tags)
    end
    # a `lift` tag decides the value for any field type, structural ones included
    if !haskey(tags, :lift) && (T <: Tuple || dictlike(style, T) || arraylike(style, T) || noarg(style, T) || structlike(style, T))
        return make(style, T, source)
    else
        return lift(style, T, source, tags)
    end
end

function _make_union(style::StructStyle, ::Val{T}, source, tags) where {T}
    selected = _specialuniontype(style, T, source)
    selected === nothing || return make(style, selected, source, tags)
    if T >: Missing && T !== Missing
        if nulllike(style, source)
            return make(style, Missing, source, tags)
        else
            return make(style, nonmissingtype(T), source, tags)
        end
    elseif T >: Nothing && T !== Nothing
        if nulllike(style, source)
            return make(style, Nothing, source, tags)
        else
            return make(style, Base.nonnothingtype(T), source, tags)
        end
    end
    selected = _uniontype(style, T, source)
    selected === nothing || return make(style, selected, source, tags)
    if !haskey(tags, :lift) && (T <: Tuple || dictlike(style, T) || arraylike(style, T) || noarg(style, T) || structlike(style, T))
        return make(style, T, source)
    else
        return lift(style, T, source, tags)
    end
end

function make(style::StructStyle, ::Type{T}, source) where {T}
    if abstractcollectionpassthrough(style, T, source)
        return source, defaultstate(style)
    end
    # start with some hard-coded Union cases
    if T !== Any
        if _isuniontype(T)
            selected = _specialuniontype(style, T, source)
            selected === nothing || return make(style, selected, source)
        end
        if T >: Missing && T !== Missing
            if nulllike(style, source)
                return make(style, Missing, source)
            else
                return make(style, nonmissingtype(T), source)
            end
        elseif T >: Nothing && T !== Nothing
            if nulllike(style, source)
                return make(style, Nothing, source)
            else
                return make(style, Base.nonnothingtype(T), source)
            end
        end
        if _isuniontype(T)
            selected = _uniontype(style, T, source)
            selected === nothing || return make(style, selected, source)
        end
    end
    if T <: Tuple
        return maketuple(style, T, _lowerrootsource(style, source))
    elseif dictlike(style, T)
        lowered = _lowerrootsource(style, source)
        if abstractcollectionpassthrough(style, T, lowered)
            return lowered, defaultstate(style)
        end
        return makedict(style, T, lowered)
    elseif arraylike(style, T)
        lowered = _lowerrootsource(style, source)
        if abstractcollectionpassthrough(style, T, lowered)
            return lowered, defaultstate(style)
        end
        return makearray(style, T, lowered)
    elseif noarg(style, T)
        return makenoarg(style, T, _lowerrootsource(style, source))
    elseif structlike(style, T)
        return makestruct(style, T, _lowerrootsource(style, source))
    else
        return lift(style, T, source)
    end
end

if VERSION < v"1.11"
    mem(n) = Vector{Any}(undef, n)
else
    mem(n) = Memory{Any}(undef, n)
end

# Holds the field values of a struct or NamedTuple target while its source is read.
# `FieldValuesN` has one field per target field, declared with the target's field type,
# so a value is stored as it is; a `Memory{Any}` boxes every value that is not already a
# heap object (numbers, dates, immutable structs). Bit `i - 1` of `assigned` is set once
# target field `i` holds a value.
abstract type FieldValues end

const _MAXFIELDVALUES = 64

for n = 1:_MAXFIELDVALUES
    name = Symbol(:FieldValues, n)
    params = [Symbol(:T, i) for i = 1:n]
    fields = [:($(Symbol(:v, i))::$(params[i])) for i = 1:n]
    @eval mutable struct $name{$(params...)} <: FieldValues
        assigned::UInt64
        $(fields...)
        $name{$(params...)}() where {$(params...)} = new{$(params...)}(UInt64(0))
    end
end

const _FIELDVALUES = Tuple(getfield(@__MODULE__, Symbol(:FieldValues, n)) for n = 1:_MAXFIELDVALUES)

# The storage for the field values of target `T`: a `FieldValuesN` for a concrete type
# with 1 to `_MAXFIELDVALUES` fields, else a `Memory{Any}` (`Vector{Any}` before 1.11).
@generated function fieldvalues(::Type{T}) where {T}
    isconcretetype(T) || return :(mem(fieldcount(T)))
    n = fieldcount(T)
    1 <= n <= _MAXFIELDVALUES || return :(mem($n))
    types = Any[]
    for i = 1:n
        push!(types, fieldtype(T, i))
    end
    FV = _FIELDVALUES[n]{types...}
    return :($FV())
end

@inline Base.isassigned(x::FieldValues, i::Int) = (getfield(x, :assigned) >> (i - 1)) & 0x1 == 0x1
@inline Base.getindex(x::FieldValues, i::Int) = getfield(x, i + 1)

# The value for a field the source did not supply: its declared default converted to the
# field type, as the type's constructor converts it, else the null its type admits
# (`nothing` first, so `Union{Missing,Nothing,T}` matches `lift`), else an error naming the
# field. The message holds no type, so it is safe under `juliac --trim`.
@noinline _absentfield_error(name) =
    throw(ArgumentError(string("field `", name, "` has no default and is absent from the source")))
@inline function _absentfield(default, ::Type{FT}, name) where {FT}
    default === nothing || return convert(FT, default)
    Nothing <: FT && return nothing
    Missing <: FT && return missing
    return _absentfield_error(name)
end

macro _t(i, name)
    esc(:(isassigned(vals, $i) ? @inbounds(vals[$i])::fieldtype(T, $i) : _absentfield(fielddefault(style, T, $name), fieldtype(T, $i), $name)::fieldtype(T, $i)))
end

@generated function _tuple(::Type{T}, vals, style) where {T}
    t = Expr(:tuple)
    for i = 1:fieldcount(T)
        push!(t.args, :(@_t($i, $(QuoteNode(fieldname(T, i))))))
    end
    return Expr(:block, :(Base.@_inline_meta), t)
end

struct TupleClosure{T,A,S}
    vals::A
    style::S
    i::Ptr{Int}
end

function (f::TupleClosure{T,A,S})(k, v) where {T,A,S}
    st = _foreach(T) do i
        if typeof(k) == Int
            if k == i
                intval, intst = make(f.style, fieldtype(T, i), v)
                @inbounds f.vals[i] = intval
                return EarlyReturn(_MatchedState(intst))
            end
        else
            j = unsafe_load(f.i)
            if j == i
                unsafe_store!(f.i, i + 1)
                elseval, elsest = make(f.style, fieldtype(T, i), v)
                @inbounds f.vals[i] = elseval
                return EarlyReturn(_MatchedState(elsest))
            end
        end
    end
    return st isa _MatchedState ? st.value : unknownfield(f.style, T, k, v)
end

function maketuple(style, ::Type{T}, source) where {T}
    vals = mem(fieldcount(T))
    ref = Ref(1)
    GC.@preserve ref begin
        i = Base.unsafe_convert(Ptr{Int}, ref)
        st = applyeach(style, TupleClosure{T,typeof(vals),typeof(style)}(vals, style, i), source)
        return _tuple(T, vals, style), st
    end
end

struct DictClosure{T,S}
    dict::T
    style::S
end

function (f::DictClosure{T,S})(k, v) where {T,S}
    val, st = make(f.style, _valtype(f.dict), v)
    addkeyval!(f.dict, liftkey(f.style, _keytype(f.dict), k), val)
    return st
end

makedict(style, ::Type{T}, source) where {T} = makedict(style, initialize(style, T, source), source)

function makedict(style, dict::T, source) where {T}
    st = applyeach(style, DictClosure(dict, style), source)
    return dict, st
end

struct ArrayClosure{T,S}
    arr::T
    style::S
end

function (f::ArrayClosure{T,S})(_, v) where {T,S}
    val, st = make(f.style, eltype(f.arr), v)
    push!(f.arr, val)
    return st
end

struct FixedArrayClosure{A,S}
    arr::A
    style::S
    idx::Base.RefValue{Int}
end

function (f::FixedArrayClosure{A,S})(_, v) where {A,S}
    i = f.idx[]
    i <= length(f.arr) || throw(DimensionMismatch("too many elements for fixed-size array"))
    val, st = make(f.style, eltype(f.arr), v)
    @inbounds f.arr[i] = val
    f.idx[] = i + 1
    return st
end

# Both constructors use this only for fresh storage. Count distinct positions
# rather than writes, since an integer key can occur more than once.
function _fill_multidim!(style, buf, source)
    n = ndims(buf)
    filled = falses(length(buf))
    st = applyeach(style, MultiDimClosure(style, buf, ones(Int, n), Ref(n), filled), source)
    all(filled) || throw(DimensionMismatch("input does not fill multidimensional array shape"))
    return st
end

# The existing three-argument hook returns the destination itself. Only our
# fallback promises fresh storage. Preserve overloads on style, type or source
# without wrapping any of those arguments or guessing defaults from cell values.
const _array_initializer = which(initialize, (StructStyle, Type{AbstractArray}, Any))
function _uses_default_array_initializer(style, ::Type{T}, source) where {T}
    return T <: AbstractArray && ndims(T) > 1 &&
        which(initialize, (typeof(style), Type{T}, typeof(source))) === _array_initializer
end

function makearray(style, ::Type{T}, source) where {T}
    if fixedsizearray(style, T)
        ET = eltype(T)
        dims = discover_dims(style, T, source)
        L = _checked_array_length(style, T, dims)
        if VERSION >= v"1.11"
            data = Memory{ET}(undef, L)
        else
            data = Vector{ET}(undef, L)
        end
        N = length(dims)
        if N > 1
            buf = reshape(data, dims)
            st = _fill_multidim!(style, buf, source)
        else
            idx = Ref(1)
            st = applyeach(style, FixedArrayClosure(data, style, idx), source)
            idx[] == L + 1 || throw(DimensionMismatch("too few elements for fixed-size array"))
        end
        return arrayfromdata(T, data, dims), st
    else
        x = initialize(style, T, source)
        if _uses_default_array_initializer(style, T, source)
            return x, _fill_multidim!(style, x, source)
        end
        return @inline makearray(style, x, source)
    end
end

function makearray(style, x::T, source) where {T}
    if !(T <: AbstractSet) && ndims(T) > 1
        # multidimensional arrays
        n = ndims(T)
        st = applyeach(style, MultiDimClosure(style, x, ones(Int, n), Ref(n)), source)
        return x, st
    else
        st = applyeach(style, ArrayClosure(x, style), source)
        return x, st
    end
end

# NOTE for all @generated functions in this file: generator bodies avoid
# comprehensions/generators that capture `T` — each such closure type is
# specific to `Type{T}`, so running the generator would trigger fresh
# inference of `collect(Generator{...})` for every target type (measured at
# ~5-10ms per closure per type)

# Quoting the whole tuple lets callers index a literal without first storing
# every field name in a temporary tuple on the stack.
@generated function fieldnamestrings(::Type{T}) where {T}
    names = Vector{String}(undef, fieldcount(T))
    for i in eachindex(names)
        names[i] = String(fieldname(T, i))
    end
    return QuoteNode(Tuple(names))
end

@generated function fieldnamesymbols(::Type{T}) where {T}
    return QuoteNode(fieldnames(T))
end

if VERSION < v"1.11"
    setval!(vals::Vector{Any}, x, i) = @inbounds vals[i] = x
else
    setval!(vals::Memory{Any}, x, i) = @inbounds vals[i] = x
end

setval!(vals::T, x, i) where {T} = _setfield!(vals, i, x)

# The assertion raises the same `TypeError` that building the target from a
# `Memory{Any}` raises for a value of the wrong type.
@inline function setval!(vals::FieldValues, x, i)
    setfield!(vals, i + 1, x::fieldtype(typeof(vals), i + 1))
    setfield!(vals, :assigned, getfield(vals, :assigned) | (UInt64(1) << (i - 1)))
    return
end

# Struct-shaped targets are filled by a FieldSink: a source key is matched to
# a field index (see `cursorhit`/`matchscan` below), then the generated
# `applyfield!` ladder dispatches the index to a `make` call on that field's
# concrete type.

struct NoFieldMetadata end

struct FieldMetadata{FT}
    tags::FT
end

struct NoCursor end

@inline fieldmetadata(tags::Tuple{Vararg{@NamedTuple{}}}) = NoFieldMetadata()
@inline fieldmetadata(tags) = FieldMetadata(tags)

@inline sinktag(::NoFieldMetadata, ::Int) = (;)
@inline sinktag(metadata::FieldMetadata, i::Int) = @inbounds metadata.tags[i]

@inline ignoredfield(tags::NamedTuple{names}) where {names} =
    :ignore in names && tags.ignore

"""
    StructUtils.orderedfields(::StructStyle) -> Bool

Return `true` only when a style consumes source keys in field order and its
owned key type implements [`StructUtils.orderedfieldmatch`](@ref). This is an
internal, experimental integration hook. The source integration must own the
only key type for which `orderedfieldmatch` can return `true`; generic sources
must keep declaration-order matching.
"""
orderedfields(::StructStyle) = false

@inline fieldcursor(style, ::NoFieldMetadata) =
    orderedfields(style) ? Ref(1) : NoCursor()
@inline fieldcursor(style, ::FieldMetadata) = NoCursor()

struct FieldSink{T,S,V,M,C}
    vals::V           # `fieldvalues(T)` (immutable/NamedTuple targets) or the instance itself (noarg)
    style::S
    metadata::M       # empty marker or per-field tag NamedTuples, fetched once per `make`
    cursor::C         # NoCursor, or source-owned ordered-key cursor storage
end

FieldSink{T}(vals::V, style::S, metadata::M, cursor::C) where {T,S,V,M,C} =
    FieldSink{T,S,V,M,C}(vals, style, metadata, cursor)

# Key matching is two-phase. Phase 1 (`cursorhit`) is an internal opt-in for
# source-owned key types that can prove the next raw field-name match without
# changing `keyeq` semantics. Generic sources skip it: a custom key may match
# several fields and must always select the first one in declaration order.
# Phase 2 (`matchscan`) is a per-type generated scan with field-name literals.
@inline function matchone(k, ::NoFieldMetadata, i, fn, fstr)
    _ = i
    if typeof(k) == Symbol
        return keyeq(k, fn)
    else
        return keyeq(k, fstr)
    end
end

@inline function matchone(k, metadata::FieldMetadata, i, fn, fstr)
    tags = sinktag(metadata, i)
    if typeof(k) == Symbol
        name = get(tags, :name, fn)
        return keyeq(k, name) || keyeq(k, fn)
    else
        return keyeq(k, get(tags, :name, fstr))
    end
end

"""
    StructUtils.orderedfieldmatch(key, field::String) -> Bool

Return `true` when an integration-owned source-key type proves an exact raw
field-name match. This is an internal, experimental hook. Styles must also opt
in through [`StructUtils.orderedfields`](@ref), and the generic fallback must
remain `false`.
"""
@inline orderedfieldmatch(key, field::String) = false
@inline cursorhit(k, ::NoCursor, metadata, fstrs) = 0
@inline advancecursor!(::NoCursor, i::Int, n::Int) = nothing
@inline advancecursor!(cursor::Base.RefValue{Int}, i::Int, n::Int) =
    cursor[] = i == n ? 1 : i + 1

function cursorhit(k, cursor::Base.RefValue{Int}, metadata, fstrs)
    N = length(fstrs)
    # Tagged names can overlap. Preserve first-field scan order by using the
    # cursor only when every field has the default empty metadata.
    metadata isa NoFieldMetadata || return 0
    N == 0 && return 0
    i = cursor[]
    i > N && (i = 1)
    if orderedfieldmatch(k, @inbounds(fstrs[i]))
        cursor[] = i == N ? 1 : i + 1
        return i
    end
    return 0
end

@generated function matchscan(::Type{T}, k, metadata) where {T}
    ex = Expr(:block)
    for i = 1:fieldcount(T)
        fn = QuoteNode(fieldname(T, i))
        fstr = String(fieldname(T, i))
        push!(ex.args, :(matchone(k, metadata, $i, $fn, $fstr) && return $i))
    end
    push!(ex.args, :(return 0))
    return ex
end

# On Julia 1.11 and later, use distinct wrapper methods for different levels
# of struct nesting. Otherwise inference can mistake a repeated caller and
# callee pair for unbounded recursion, widen the field types and infer the
# same nested calls repeatedly. Julia 1.10 calls applyeach directly and
# wraps only fields with a choosetype tag. Wrapping ordinary fields there
# can increase allocations for self-referential types.
#
# The declared field types determine the height, capped for recursive and
# deeply nested types. A choosetype field tag can select a type of unknown
# height, so _sinkheight uses the top wrapper for that struct only. Its
# enclosing structs still use the heights of their declared fields.
const _MAXHEIGHT = 32

function _structheight(@nospecialize(T), path::Vector{Any}, memo::IdDict{Any,Int})
    T isa Type || return 0
    h = get(memo, T, -1)
    h >= 0 && return h
    # a type that holds itself, or whose field types keep growing
    length(path) >= 4 * _MAXHEIGHT && return _MAXHEIGHT
    for p in path
        p === T && return _MAXHEIGHT
    end
    push!(path, T)
    h = 0
    if T isa Union
        h = max(_structheight(T.a, path, memo), _structheight(T.b, path, memo))
    elseif T isa DataType
        for p in T.parameters
            h = max(h, _structheight(p, path, memo))
        end
        if arraylike(T) || dictlike(T)
            h = max(h, _structheight(eltype(T), path, memo))
        elseif isconcretetype(T) && structlike(T)
            for i = 1:fieldcount(T)
                h = max(h, _structheight(fieldtype(T, i), path, memo))
            end
            h += 1
        elseif isabstracttype(T) && T !== Any && !(T <: Number || T <: AbstractString || T <: AbstractChar || T <: AbstractPattern || T <: Dates.TimeType)
            # Reserve height 1 for a concrete leaf selected by @choosetype
            # without collapsing all enclosing structs onto the same wrapper.
            h = max(h, 1)
        end
    end
    pop!(path)
    h = min(h, _MAXHEIGHT)
    memo[T] = h
    return h
end

_structheight(@nospecialize(T)) = _structheight(T, Any[], IdDict{Any,Int}())

@generated _heightval(::Type{T}) where {T} = Val(_structheight(T))

@inline _haschoosetype(::NoFieldMetadata) = false
@generated function _haschoosetype(::FieldMetadata{FT}) where {FT}
    if FT isa DataType && FT <: Tuple
        for t in FT.parameters
            if t isa DataType && t <: NamedTuple && :choosetype in t.parameters[1]
                return true
            end
        end
    end
    return false
end

@inline _sinkheight(::Type{T}, metadata) where {T} =
    _haschoosetype(metadata) ? Val(_MAXHEIGHT) : _heightval(T)

for h = 0:_MAXHEIGHT
    @eval @inline _fieldcall(::Val{$h}, style, ::Type{T}, v, tags::@NamedTuple{}) where {T} = make(style, T, v, tags)
    @eval @inline _fieldcall(::Val{$h}, style, ::Type{T}, v, tags) where {T} = make(style, T, v, tags)
    @eval @inline _sinkcall(::Val{$h}, style, sink, source) = applyeach(style, sink, source)
end

# Splice each field type as a literal. Normal `make` dispatch remains visible,
# including exact custom methods; its default path uses `_make_union`'s concrete
# `Val{T}` token for Union targets.
function _fieldmake(j::Int, @nospecialize(ft))
    @static if VERSION >= v"1.11"
        return :(_fieldcall(_sinkheight(T, f.metadata), f.style, $ft, v, sinktag(f.metadata, $j)))
    else
        # Separate the call with a chooser from calls made while building
        # the chosen type, so inference keeps the untagged calls distinct.
        return :(let tags = sinktag(f.metadata, $j)
            haskey(tags, :choosetype) ? _fieldcall(Val(_MAXHEIGHT), f.style, $ft, v, tags) :
                                        make(f.style, $ft, v, tags)
        end)
    end
end

@generated function applyfield!(f::FieldSink{T}, i::Int, v) where {T}
    ex = Expr(:block)
    for j = 1:fieldcount(T)
        push!(ex.args, quote
            if i == $j
                ignoredfield(sinktag(f.metadata, $j)) && return defaultstate(f.style)
                val, st = $(_fieldmake(j, fieldtype(T, j)))
                setval!(f.vals, val, $j)
                return st
            end
        end)
    end
    push!(ex.args, :(return defaultstate(f.style)))
    return ex
end

function (f::FieldSink{T,S,V,M,C})(k, v) where {T,S,V,M,C}
    N = fieldcount(T)
    i = typeof(k) == Int ? ((1 <= k <= N) ? k : 0) :
        cursorhit(k, f.cursor, f.metadata, fieldnamestrings(T))
    if i == 0
        typeof(k) == Int && return unknownfield(f.style, T, k, v)
        i = matchscan(T, k, f.metadata)
        i == 0 && return unknownfield(f.style, T, k, v)
        advancecursor!(f.cursor, i, N)
    end
    return applyfield!(f, i, v)
end

# The sink for one make of `T` (tags fetched exactly once per make). Generic sources
# use an allocation-free NoCursor; source integrations can provide private cursor
# storage for owned key types.
@inline function fieldsink(style::StructStyle, ::Type{T}, vals) where {T}
    metadata = fieldmetadata(_fieldtagtuple(style, T))
    return FieldSink{T}(vals, style, metadata, fieldcursor(style, metadata))
end

# Run the source through the sink for `T`. The method that calls `_sinkcall` (this one,
# or `makestruct`) also builds the sink and its storage: passed to another method first,
# their types, which change with every nesting level, would be arguments of a call that
# repeats at every level, and inference widens those (see `_MAXHEIGHT`).
function fillfields!(style::StructStyle, ::Type{T}, vals, source) where {T}
    sink = fieldsink(style, T, vals)
    @static if VERSION >= v"1.11"
        return _sinkcall(_sinkheight(T, sink.metadata), style, sink, source)
    else
        return applyeach(style, sink, source)
    end
end

makenoarg(style, ::Type{T}, source) where {T} = makenoarg(style, initialize(style, T, source), source)

function makenoarg(style, y::T, source) where {T}
    st = fillfields!(style, T, y, source)
    return y, st
end

@inline _missingfield(::StructStyle, T::Type, key, defs) = get(defs, key, nothing)

macro _v(i)
    esc(:(
        isassigned(vals, $i) ?
        @inbounds(vals[$i])::fieldtype(T, $i) :
        _absentfield(_missingfield(style, T, @inbounds(fsyms[$i]), defs), fieldtype(T, $i), @inbounds(fsyms[$i]))::fieldtype(T, $i)
    ))
end

@generated function _construct(::Type{T}, vals, style, fsyms) where {T}
    n = fieldcount(T)
    # fast path: all fields assigned, skip fielddefaults entirely
    all_assigned = n == 0 ? true : :(isassigned(vals, 1))
    for i = 2:n
        all_assigned = Expr(:&&, all_assigned, :(isassigned(vals, $i)))
    end
    fast = Expr(:call, :T)
    slowcall = Expr(:call, :T)
    for i = 1:n
        push!(fast.args, :(@inbounds(vals[$i])::fieldtype(T, $i)))
        push!(slowcall.args, :(@_v($i)))
    end
    slow = Expr(:block, :(defs = fielddefaults(style, T, vals)), slowcall)
    return Expr(:block, :(Base.@_inline_meta), Expr(:if, all_assigned, fast, slow))
end

function makestruct(style, ::Type{T}, source) where {T}
    # `fillfields!` with storage made here; see `fillfields!` for why it is not passed in
    vals = fieldvalues(T)
    sink = fieldsink(style, T, vals)
    @static if VERSION >= v"1.11"
        st = _sinkcall(_sinkheight(T, sink.metadata), style, sink, source)
    else
        st = applyeach(style, sink, source)
    end
    if T <: NamedTuple
        return T(_tuple(T, vals, style)), st
    else
        return _construct(T, vals, style, fieldnamesymbols(T)), st
    end
end

make!(x::T, source; style::StructStyle=DefaultStyle()) where {T} = make!(style, x, source)
make!(::Type{T}, source; style::StructStyle=DefaultStyle()) where {T} = make!(style, T, source)

function make!(style::StructStyle, x::T, source) where {T}
    if dictlike(style, x)
        _, st = makedict(style, x, source)
    elseif arraylike(style, x)
        _, st = makearray(style, x, source)
    elseif noarg(style, x)
        _, st = makenoarg(style, x, source)
    else
        throw(ArgumentError("Type `$T` does not support in-place `make!`"))
    end
    return st
end

function make!(style::StructStyle, ::Type{T}, source) where {T}
    if abstractcollectionpassthrough(style, T, source)
        return source
    end
    x = initialize(style, T, source)
    if _uses_default_array_initializer(style, T, source)
        _fill_multidim!(style, x, source)
    else
        make!(style, x, source)
    end
    return x
end

"See [`make`](@ref)."
make!

"""
    StructUtils.reset!(x::T)

If `T` was defined with default values via `@defaults`, `@tags`, `@kwarg`, or `@noarg`,
`reset!` will reset the fields of `x` to their default values.
`T` must be a mutable struct type.
"""
function reset!(x::T; style::StructStyle=DefaultStyle()) where {T}
    if @generated
        N = fieldcount(T)
        ex = quote
            defs = fielddefaults(style, T)
        end
        for i = 1:N
            fname = Meta.quot(fieldname(T, i))
            push!(ex.args, quote
                if haskey(defs, $fname)
                    _setfield!(x, $i, convert(fieldtype(T, $i), defs[$fname]))
                end
            end)
        end
        push!(ex.args, :(return x))
        return ex
    else
        defs = fielddefaults(style, T)
        for i = 1:fieldcount(T)
            fname = fieldname(T, i)
            if haskey(defs, fname)
                _setfield!(x, i, convert(fieldtype(T, i), defs[fname]))
            end
        end
        return x
    end
end

include("selectors.jl")

"""
    StructUtils.@choosetype T func
    StructUtils.@choosetype style T func

Convenience macro for defining `StructUtils.make` overloads for an abstract type `T` where
`func` is a function that "chooses" a concrete type `S` at runtime. `func` can be one of two forms:
  * `source -> S`
  * `(source, tags) -> S`

That is, it either takes just the `source` object that is passed to `make` and must choose a concrete
type `S`, or it can take both the `source` and a set of fieldtags that may be present for the field
of a type being "made".

The 2nd definition also takes a `style` argument, allowing for overloads of non-owned types `T`.

Example:

```julia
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

StructUtils.@choosetype Vehicle x -> x["type"] == "car" ? Car : x["type"] == "truck" ? Truck : throw(ArgumentError("Unknown vehicle type: \$(x["type"])"))

x = StructUtils.make(Vehicle, Dict("type" => "car", "make" => "Toyota", "model" => "Corolla", "seatingCapacity" => 4, "topSpeed" => 120.5))
@test x == Car("Toyota", "Corolla", 4, 120.5)
```
"""
macro choosetype(T, ex)
    esc(quote
        function StructUtils.make(st::StructUtils.StructStyle, ::Type{$T}, source, tags)
            func = $(ex)
            StructUtils._make_chosen(st, applicable(func, source, tags) ? func(source, tags) : func(source), source, tags)
        end
        function StructUtils.make(st::StructUtils.StructStyle, ::Type{$T}, source)
            func = $(ex)
            StructUtils.make(st, func(source), source)
        end
    end)
end

macro choosetype(style, T, ex)
    esc(quote
        function StructUtils.make(st::$(style), ::Type{$T}, source, tags)
            func = $(ex)
            StructUtils._make_chosen(st, applicable(func, source, tags) ? func(source, tags) : func(source), source, tags)
        end
        function StructUtils.make(st::$(style), ::Type{$T}, source)
            func = $(ex)
            StructUtils.make(st, func(source), source)
        end
    end)
end

end
