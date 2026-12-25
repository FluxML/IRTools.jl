using IRTools, Test
using IRTools: CFG, dominators, domtree
using IRTools: IR, argument!, block!, branch!, return!, var, xcall

relu(x) = (y = x > 0 ? x : 0)
ir = @code_ir relu(1)

@test dominators(CFG(ir)) ==
  Dict(1 => Set([1]), 2 => Set([1, 2]), 3 => Set([1, 3]), 4 => Set([1, 4]))

@test domtree(CFG(ir)) == (1 => [2 => [], 3 => [], 4 => []])

@test domtree(CFG(ir)', entry = 4) == (4 => [1 => [], 2 => [], 3 => []])

# 2 ⇄ 3 is a loop, 5 has no predecessors and 6 ⇄ 7 is unreachable.
cfg = CFG([[2], [3, 4], [2], [], [4], [7], [6]])
@test IRTools.Inner.idoms(cfg) == [0, 1, 2, 1, 1, 0, 0]
@test domtree(cfg) == (1 => [2 => [3 => []], 4 => [], 5 => []])
@test dominators(cfg) == Dict(1 => Set([1]), 2 => Set([1, 2]), 3 => Set([1, 2, 3]),
                              4 => Set([1, 4]), 5 => Set([1, 5]), 6 => Set(1:7), 7 => Set(1:7))

@test domtree(CFG([[2], [1, 3], []])) == (1 => [2 => [3 => []]])

verify_catch(x) = x > 0 ? (try error("bad") catch; x end) : x

@testset "Verify IR" begin
  verify = IRTools.Inner.verify
  @test verify(IR(typeof(gcd), Int, Int)) === nothing
  @test verify(@code_ir relu(1)) === nothing
  @test verify(IR(typeof(verify_catch), Int)) === nothing

  ir = IR()
  x = argument!(ir)
  y = push!(ir, xcall(:+, x, 1))
  z = pushfirst!(ir, xcall(:*, x, 2))
  ir[y] = xcall(:+, z, 1)
  return!(ir, y)
  @test verify(ir) === nothing
  ir[z] = xcall(:*, y, 2)
  @test_throws ErrorException verify(ir)

  ir = IR()
  cond = argument!(ir)
  branch!(ir, 3; unless = cond)
  block!(ir)
  y = push!(ir, 1)
  branch!(ir, 4)
  block!(ir)
  branch!(ir, 4)
  block!(ir)
  return!(ir, y)
  @test_throws ErrorException verify(ir)

  ir = IR()
  return!(ir, var(42))
  @test_throws ErrorException verify(ir)

  λ = IR()
  argument!(λ)
  x = argument!(λ)
  return!(λ, xcall(:+, x, 1))
  ir = IR()
  return!(ir, Expr(:lambda, λ))
  @test verify(ir) === nothing
end
