struct CompileError
  transform
  args
  err
end

struct Self end
const self = Self()

# S -> function signature
# I -> generation world and lambda indices
# T -> environment type
struct Lambda{S,I,T}
  data::T
end

Lambda{D,S}(data...) where {D,S} =
  Lambda{D,S,typeof(data)}(data)

@inline Base.getindex(l::Lambda, i::Integer) = l.data[i]

Base.show(io::IO, l::Lambda) = print(io, "λ")

function Base.showerror(io::IO, err::CompileError)
  println(io, "Error compiling @dynamo $(err.transform) on $(err.args):")
  showerror(io, err.err)
end

function transform end
function refresh end

function fallthrough(args...)
  Expr(:block,
       Expr(:meta, :inline),
       Expr(:call, [:(args[$i]) for i = 1:length(args)]...))
end

function lambdalift!(ir, S, I = ())
  i = 0
  for (v, st) in ir
    isexpr(st.expr, :lambda) || continue
    ir[v] = Expr(:call, Lambda{S,(I...,i+=1)}, st.expr.args[2:end]...)
  end
  return ir
end

function lambdaself!(ir, _self = self)
  for (v, st) in ir
    if isexpr(st.expr, :lambda)
      push!(st.expr.args, _self)
      λ = st.expr.args[1]
      s = pushfirst!(λ, xcall(:getindex, arguments(λ)[1], length(st.expr.args)-1))
      lambdaself!(λ, s)
    else
      ir[v] = prewalk(x -> x === self ? _self : x, st.expr)
    end
  end
  return ir
end

function getlambda(ir, I)
  isempty(I) && return ir
  i = 0
  for (v, st) in ir
    isexpr(st.expr, :lambda) || continue
    (i += 1) == I[1] && return getlambda(st.expr.args[1], Base.tail(I))
  end
  error("Something has gone wrong in IRTools; couldn't find lambda in IR")
end

# Used only for its CodeInfo
dummy(args...) = nothing

function dynamo(cache, world, mod, f, args...; deps = DynamoDependencies(world))
  hasmethod(transform, Tuple{Type{f},map(T -> Type{T}, args)...}; world) ||
    return :(throw(MethodError(methodinstance, args)))
  try
    # IR lookups use the generator's world through the scoped dependencies.
    ir = task_local_storage(() -> transform(f, args...), DynamoDependencies, deps)::Union{IR,Expr,Nothing}
  catch e
    rethrow(CompileError(f, args, e))
  end
  ir isa Expr && return ir
  ir == nothing && return fallthrough(args...)
  ir = lambdaself!(ir)
  if any(((_, st),) -> isexpr(st.expr, :lambda), ir)
    cache[(world, args...)] = ir
  end
  ir = lambdalift!(copy(ir), Tuple{f,args...}, (world,))
  if ir.meta isa Meta
    m = ir.meta
    ir = varargs!(m, ir)
    argnames!(m, :args)
    pushfirst!(m.code.slotnames, Symbol("#self#"))
  else
    m = @meta world dummy(1)
    m === nothing && error("Error looking up metadata for $f")
    m.code.method_for_inference_limit_heuristics = nothing
  end
  if isdefined(Base, :__has_internal_change) && Base.__has_internal_change(v"1.12-alpha", :codeinfonargs)
    m.code.nargs = 2
    m.code.isva = true
  end
  _self = splicearg!(ir)
  prewalk!(x -> x === self ? _self : x, ir)
  return add_dependencies!(update!(m.code, ir, mod = mod), deps)
end

function dynamo_lambda(cache, world, mod, f::Type{<:Lambda{S,I}}) where {S,I}
  ir = cache[(I[1], S.parameters[2:end]...)]
  ir = getlambda(ir, Base.tail(I))
  ir = lambdalift!(copy(ir), S, I)
  closureargs!(ir)
  m = @meta world dummy(1)
  m.code.method_for_inference_limit_heuristics = nothing
  if isdefined(Base, :__has_internal_change) && Base.__has_internal_change(v"1.12-alpha", :codeinfonargs)
    m.code.nargs = 2
    m.code.isva = true
  end
  return update!(m.code, ir, mod = mod)
end

unesc(x) = prewalk(x -> isexpr(x, :escape) ? x.args[1] : x, x)

function lifttype(x)
  isexpr(x, :(::)) || return x
  named = length(x.args) == 2
  T = named ? x.args[2] : x.args[1]
  T = :(Type{<:$T})
  named ? Expr(:(::), x.args[1], T) : Expr(:(::), T)
end

const caches = Dict()

sourcemodule(source::Method) = source.module
sourcemodule(source::Core.MethodInstance) = sourcemodule(source.def)
sourcemodule(source::Module) = source
sourcemodule(source) = Main

function dynamo_generator(world::UInt, source, self, args)
  cache = if haskey(caches, self)
    caches[self]
  else
    caches[self] = Dict()
  end

  deps = DynamoDependencies(world)
  ex = dynamo(cache, world, sourcemodule(source), self, args...; deps)
  ex isa Core.CodeInfo && return ex

  stub = Core.GeneratedFunctionStub(identity, Core.svec(:methodinstance, :args), Core.svec())
  ex = stub(world, source, ex)
  ex isa Core.CodeInfo && return add_dependencies!(ex, deps)
  if !isempty(deps.edges) || deps.min_world != typemin(UInt) || deps.max_world != typemax(UInt)
    # Older stubs return an unlowered lambda. Lower it here to attach its dependencies.
    mod = Base._which(Tuple{self,args...}; world).method.module
    ci = Base.Meta.lower(mod, ex)
    ci isa Core.CodeInfo && return add_dependencies!(ci, deps)
  end
  return ex
end

function dynamo_lambda_generator(world::UInt, source, self, args)
  f = self.parameters[1].parameters[1]
  cache = caches[f]

  ex = dynamo_lambda(cache, world, sourcemodule(source), self)
  ex isa Core.CodeInfo && return ex

  stub = Core.GeneratedFunctionStub(identity, Core.svec(:methodinstance, :args), Core.svec())
  stub(world, source, ex)
end

macro dynamo(ex)
  @capture(shortdef(ex), (name_(args__) = body_) |
                         (name_(args__) where {Ts__} = body_)) ||
    error("@dynamo needs a function definition.")
  Ts = Ts == nothing ? [] : esc.(Ts)
  f, T = isexpr(name, :(::)) ?
    (length(name.args) == 1 ? (esc(gensym()), esc(name.args[1])) : esc.(name.args)) :
    (esc(gensym()), :(Core.Typeof($(esc(name)))))
  gendef = quote
    function ($f::$T)($(esc(:args))...) where $(Ts...)
      $(Expr(:meta, :generated, dynamo_generator))
      $(Expr(:meta, :generated_only))
    end
    function (f::IRTools.Inner.Lambda{<:Tuple{<:$T,Vararg{Any}}})(args...) where $(Ts...)
      $(Expr(:meta, :generated, dynamo_lambda_generator))
      $(Expr(:meta, :generated_only))
    end
  end
  quote
    $(isexpr(name, :(::)) || esc(:(function $name end)))
    function IRTools.transform($f::Type{<:$T}, $(esc.(lifttype.(args))...)) where $(Ts...)
      $(esc(body))
    end
    $gendef
    IRTools.refresh(::$T) where $(Ts...) = (Core.eval($__module__, $(QuoteNode(unesc(gendef)))); return)
  end
end

macro code_ir(dy, ex)
  isexpr(ex, :call) || error("@code_dynamo f(x...)")
  :(transform(typeof($(esc(dy))), meta($typesof($(callargs(ex)...)))))
end

is_global(x, m, s) = x === getfield(m, s) || x == GlobalRef(m, s)

# TODO could support lambdas
function recurse!(ir, to = self)
  for (x, st) in ir
    isexpr(st.expr, :call) || continue
    args = st.expr.args
    if length(args) >= 4 && is_global(args[1], Core, :_apply_iterate) &&
       is_global(args[2], Base, :iterate)
      f = insert!(ir, x, xcall(Core, :tuple, args[3]))
      ir[x] = Expr(:call, args[1], args[2], to, f, args[4:end]...)
    else
      ir[x] = Expr(:call, to, args...)
    end
  end
  return ir
end
