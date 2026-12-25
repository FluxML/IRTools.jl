using IRTools, Test
using IRTools: IR, @dynamo

function f(x)
    N = 4
    for i1 in 1:3    # single loop works without issue
        for i2 in 1:N   # needs to be a variable `1:4` works fine
        end
    end
    0.0 # same error with `x`
end

@test @code_ir(f(1)) isa IR

function f(a, b)
    u = 1
    while true
        if true
        end
    end
    f(u)
end

@test @code_ir(f(1, 2)) isa IR

# issue 30
@dynamo function foo(a...)
    ir = IR(a...)
    return ir
end

mylog2(x) = ccall((:log2, Base.Math.libm), Float64, (Float64,), x)

@test foo(mylog2, 3.3) === mylog2(3.3)

bar(a, b) = a > b ? a : b

function foo(a, b)
  bar(a, b)
end

let
  ir1 = @code_ir foo(1, 2)
  ir2 = @code_ir bar(1, 2)
  inline_at = findfirst(ir1) do (_, stmt)
    IRTools.isexpr(stmt.expr, :call) &&
      stmt.expr.args[1] == GlobalRef(@__MODULE__, :bar)
  end
  @test inline_at !== nothing
  ir = IRTools.inline(ir1, inline_at, ir2)
  f = IRTools.func(ir)
  # `invokelatest` is needed because `func` defines the method in a world newer
  # than the one this `let` block executes in.
  @test Base.invokelatest(f, nothing, 2, 3) == 3
  @test Base.invokelatest(f, nothing, 3, 2) == 3
end

function foo1(x)
  while x < 10
    x += 1
  end
  return x
end

function foo2(x)
  if x < 100
    x + foo1(x)
  else
    x
  end
end

let
  ir = @code_ir foo2(1)
  ir2 = @code_ir foo1(1)
  inline_at = findfirst(ir) do (_, stmt)
    IRTools.isexpr(stmt.expr, :call) &&
      stmt.expr.args[1] == GlobalRef(@__MODULE__, :foo1)
  end
  @test inline_at !== nothing
  ir3 = IRTools.inline(ir, inline_at, ir2)
  f = IRTools.func(ir3)
  @test Base.invokelatest(f, nothing, 2) == 12
  @test Base.invokelatest(f, nothing, 101) == 101
end


function foo1(x)
  while x < 10
    x += 1
  end
  return x
end

function foo2(x)
  foo1(x)
  x > 0 ? x : 0
end

let
  ir = @code_ir foo2(1)
  ir2 = @code_ir foo1(1)
  inline_at = findfirst(ir) do (_, stmt)
    IRTools.isexpr(stmt.expr, :call) &&
      stmt.expr.args[1] == GlobalRef(@__MODULE__, :foo1)
  end
  @test inline_at !== nothing
  ir3 = IRTools.inline(ir, inline_at, ir2)
  f = IRTools.func(ir3)
  @test Base.invokelatest(f, nothing, 2) == foo2(2)
  @test Base.invokelatest(f, nothing, -2) == foo2(-2)
end

function inline_catches_inner(x)
  y = 0
  try
    y = 2x
    x > 0 || error("negative")
    return x
  catch
    return y
  end
end

function inline_caller(x)
  x > 100 && return 0
  return inline_catches_inner(x) + 1
end

inline_branch(x) = x > 0 ? x : -x

function inline_catches_outer(x)
  y = 0
  try
    y = inline_branch(x)
    y > 3 && error("big")
    return y + 1
  catch
    return -y
  end
end

function inline_catches_later(x)
  y = inline_branch(x)
  try
    y > 3 && error("big")
    return y + 1
  catch
    return -1
  end
end

@testset "Inline exception handlers" begin
  handler_targets(ir) = [st.expr.args[1] for (_, st) in ir
                        if IRTools.isexpr(st.expr, :enter) || IRTools.isexpr(st.expr, :catch)]
  for (caller, callee) in ((inline_caller, inline_catches_inner),
                          (inline_catches_outer, inline_branch),
                          (inline_catches_later, inline_branch))
    ir1, ir2 = IR(typeof(caller), Int), IR(typeof(callee), Int)
    inline_at = findfirst(ir1) do (_, st)
      IRTools.isexpr(st.expr, :call) &&
        st.expr.args[1] == GlobalRef(@__MODULE__, nameof(callee))
    end
    @test inline_at !== nothing
    ir = IRTools.inline(ir1, inline_at, ir2)
    start = IRTools.block(ir1, inline_at).id
    offset = length(IRTools.blocks(ir)) - length(IRTools.blocks(ir1))
    expected = [t > start ? t + offset : t for t in handler_targets(ir1)]
    append!(expected, handler_targets(ir2) .+ (start - 1))
    actual = sort!(handler_targets(ir))
    @test actual == sort!(expected)
    # A bad handler target can make the generated code loop.
    if actual == expected
      f = IRTools.func(ir)
      for x in (-5, 1, 200)
        @test Base.invokelatest(f, caller, x) == caller(x)
      end
    end
  end
end

# literals aren't looked up in the variable map, so `get` isn't compiled per literal type
let
  ir = IR()
  IRTools.argument!(ir)
  x = IRTools.argument!(ir)
  IRTools.return!(ir, push!(ir, IRTools.xcall(:tuple, x, Val(:pipe_literal))))
  pr = IRTools.Pipe(ir)
  for _ in pr end
  f = IRTools.func(IRTools.finish(pr))
  @test Base.invokelatest(f, nothing, 1) == (1, Val(:pipe_literal))
  m = which(get, Tuple{Dict{Any,Any},Any,Any})
  @test !any(Base.specializations(m)) do mi
    Val{:pipe_literal} in Base.unwrap_unionall(mi.specTypes).parameters
  end
end

# blocks index their statements' variables, which is rebuilt if `ir.defs` is changed directly
let
  ir = IR()
  x = IRTools.argument!(ir)
  a = push!(ir, IRTools.xcall(:sin, x))
  b = push!(ir, IRTools.xcall(:cos, a))
  c = insert!(ir, b, IRTools.xcall(:tan, a))
  d = IRTools.insertafter!(ir, x, IRTools.xcall(:exp, x))
  bl = IRTools.block(ir, 1)
  @test keys(bl) == [d, a, c, b]
  @test length(bl) == 4
  @test first.(collect(bl)) == [d, a, c, b]
  @test ir[c].expr == IRTools.xcall(:tan, a)
  delete!(ir, c)
  @test keys(bl) == [d, a, b]
  @test sort(IRTools.Inner.definitions(bl), by = v -> v.id) == [x, a, b, d]
  IRTools.block!(ir, 1)
  bl = IRTools.block(ir, 2)
  @test isempty(keys(IRTools.block(ir, 1)))
  @test keys(bl) == [d, a, b]
  t = push!(IRTools.block(ir, 1), ir[b])
  ir.defs[b.id], ir.defs[t.id] = ir.defs[t.id], (-1, -1)
  @test keys(IRTools.block(ir, 1)) == [b]
  @test keys(bl) == [d, a]
  @test insert!(ir, a, :foo) in keys(bl)
  @test length.(IRTools.blocks(ir)) == [1, 3]
end

let
  ir = IR()
  xs = [IRTools.argument!(ir, T) for T in (Int, Float64, String, Symbol)]
  y = IRTools.argument!(ir, Char, at = 4)
  @test IRTools.exprtype.((ir,), [xs; y]) == [Int, Float64, String, Symbol, Char]
  IRTools.deletearg!(ir, [3, 1])
  @test IRTools.arguments(ir) == [xs[2], y, xs[4]]
  @test IRTools.exprtype.((ir,), IRTools.arguments(ir)) == [Float64, Char, Symbol]
end

@testset "Flatten nested insertions" begin
  xcall = IRTools.xcall
  nested(x) = IRTools.stmt(xcall(:+, xcall(:*, xcall(:+, x, 1), 2), xcall(:-, x, 3)),
                          type = Int, line = 7)

  function check_insertion(ir, x, anchors, idx, result)
    vars = keys(IRTools.block(ir, 1))
    inserted = setdiff(vars, anchors)
    @test vars == [anchors[1:idx-1]; inserted; anchors[idx:end]]
    @test length(inserted) == 4
    if length(inserted) == 4
      a, b, c, d = inserted
      @test result == d
      @test [ir[v].expr for v in inserted] ==
        [xcall(:+, x, 1), xcall(:*, a, 2), xcall(:-, x, 3), xcall(:+, b, c)]
      @test all(v -> ir[v].type === Int && ir[v].line == 7, inserted)
    end
  end

  for (insert_at, idx) in (
      ((ir, _, _, st) -> pushfirst!(ir, st), 1),
      ((ir, _, _, st) -> pushfirst!(IRTools.block(ir, 1), st), 1),
      ((ir, _, _, st) -> insert!(IRTools.block(ir, 1), 2, st), 2),
      ((ir, _, v, st) -> insert!(ir, v, st), 1),
      ((ir, _, v, st) -> IRTools.insertafter!(IRTools.block(ir, 1), v, st), 2),
      ((ir, x, _, st) -> IRTools.insertafter!(ir, x, st), 1))
    ir = IR()
    x = IRTools.argument!(ir)
    a = push!(ir, xcall(:identity, x))
    b = push!(ir, xcall(:identity, a))
    result = insert_at(ir, x, a, nested(x))
    check_insertion(ir, x, [a, b], idx, result)
  end

  for (insert_at, idx, late) in ((insert!, 1, false), (insert!, 1, true),
                                (IRTools.insertafter!, 2, false),
                                ((p, _, st) -> pushfirst!(p, st), 1, false))
    ir = IR()
    x = IRTools.argument!(ir)
    a = push!(ir, xcall(:identity, x))
    b = push!(ir, xcall(:identity, a))
    p = IRTools.Pipe(ir)
    result = nothing
    for (v, _) in p
      if v === (late ? b : a)
        result = insert_at(p, a, nested(x))
      end
    end
    out = IRTools.finish(p)
    anchors = IRTools.substitute.((p,), [a, b])
    check_insertion(out, IRTools.substitute(p, x), anchors, idx, IRTools.substitute(p, result))
    @test out[anchors[2]].expr == xcall(:identity, anchors[1])
  end

  let ir = IR()
    foreign = Expr(:foreigncall, xcall(:tuple, QuoteNode(:f), :lib), Int,
                   Core.svec(), 0, QuoteNode(:ccall))
    v = pushfirst!(ir, xcall(:identity, foreign))
    @test length(ir) == 2
    a = first(keys(ir))
    @test ir[a].expr == foreign
    @test ir[v].expr == xcall(:identity, a)
  end

  let ir = IR()
    IRTools.argument!(ir)
    trace = IRTools.argument!(ir)
    pushfirst!(ir, xcall(:tuple, xcall(:push!, trace, 1), xcall(:push!, trace, 2)))
    IRTools.return!(ir, trace)
    @test IRTools.evalir(ir, nothing, Int[]) == [1, 2]
  end
end
