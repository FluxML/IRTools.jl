using IRTools, Test
using IRTools: Meta, meta

@generated f(x) = :(x+x)

@test meta(Tuple{typeof(gcd),Int,Int}) isa Meta

@test meta(Tuple{typeof(f),Int}) isa Meta

# https://github.com/FluxML/IRTools.jl/issues/106
function g end
@test meta(Tuple{typeof(g),Int,Int}) === nothing
g(a) = 2a
@test meta(Tuple{typeof(g),Int,Int}) === nothing

@test @code_ir(map([1,2], [3,4]) do x, y
  x + y
end) isa IR

# https://github.com/FluxML/IRTools.jl/issues/103
kwf(a, b; c = 1) = a + b + c
@test @code_ir(kwf(1, 2; c = 3)) isa IR
@test @code_ir(kwf(1, 2, c = 3)) isa IR
let c = 3
  @test @code_ir(kwf(1, 2; c)) isa IR
  @test @code_ir(kwf(1, 2; (; c)...)) isa IR
end
@test length(IRTools.arguments(@code_ir(kwf(1, 2; c = 3)))) == 5
@test IRTools.@meta(kwf(1, 2; c = 3)).method == only(methods(Core.kwcall, Tuple{NamedTuple{(:c,),Tuple{Int}},typeof(kwf),Int,Int}))
kwh(f, a; c = 1) = f(a) + c
@test @code_ir(kwh(1; c = 2) do x; x; end) isa IR

# code_ir
@test IRTools.code_ir(gcd, Tuple{Int,Int}) isa IR

# https://github.com/FluxML/IRTools.jl/issues/31
let f3(x) = (y = x + 1; sin(2y)), f4(a, b = 2) = a + b
  for slots in (false, true)
    @test IRTools.argnames(IR(typeof(f3), Int; slots)) == [Symbol("#self#"), :x]
  end
  @test IRTools.argnames(IR(typeof(f4), Int, Int)) == [Symbol("#self#"), :a, :b]
  @test IRTools.argnames(@code_ir f4(1, 2)) == [Symbol("#self#"), :a, :b]
  ir = IR(typeof(f3), Int)
  IRTools.argument!(ir)
  @test IRTools.argnames(ir) == [Symbol("#self#"), :x, Symbol("")]
  @test IRTools.argnames(IR()) === nothing
end

# https://github.com/FluxML/IRTools.jl/issues/184
module Interpreted
  Base.Experimental.@compiler_options compile=min optimize=0 infer=false
  static(x::Vector{T}) where T = T
  invoked(x) = 2x
  transformed(x) = (y = 2x; y + 1)
end

IRTools.@dynamo interpreted_dynamo(a...) = IR(a...)

@testset "Interpreted methods aren't overwritten" begin
  # The source of a method is only kept uncompressed once it has been interpreted.
  @test Interpreted.static([1]) == Int
  @test Interpreted.invoked(1) == 2
  @test Interpreted.transformed(1) == 3
  @test only(methods(Interpreted.static)).source isa Core.CodeInfo

  meta(Tuple{typeof(Interpreted.static),Vector{Int}})
  @test Interpreted.static([1.0]) == Float64

  meta(Tuple{typeof(invoke),typeof(Interpreted.invoked),Type{Tuple{Any}},Int})
  @test Interpreted.invoked(1.0) == 2.0

  @test interpreted_dynamo(Interpreted.transformed, 1) == 3
  @test Interpreted.transformed(1.0) == 3.0
end
