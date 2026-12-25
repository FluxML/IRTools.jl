using IRTools, Test
using IRTools: @meta, IR, CFG, Simple, Loop, Multiple, reloop, explicitbranch!, stackify

relu(x) = (y = x > 0 ? x : 0)

relu_cfg = CFG(@code_ir relu(1))

@test relu_cfg == CFG([[3,2],[4],[4],[]])

@test reloop(relu_cfg) == Simple(1, Multiple([Simple(3), Simple(2)], Simple(4)))

@test sort.(stackify(relu_cfg)) == ([1=>2,1=>3,1=>4],[])

function pow(x, n)
  r = 1
  while n > 0
    n -= 1
    r *= x
  end
  return r
end

pow_cfg = CFG(@code_ir pow(2, 3))

@test pow_cfg == CFG([[2],[4,3],[2],[]])

@test reloop(pow_cfg) == Simple(1, Loop(Simple(2, Simple(3)), Simple(4)))

@test sort.(stackify(pow_cfg)) == ([1=>2,1=>4,2=>3],[3=>2])

# AST recovery

relu(x) = (y = x > 0 ? x : 0)

ir = explicitbranch!(IR(@meta(relu(1)), slots = true))
ex = reloop(ir)

@test eval(:(let arg2 = 5; $ex; end)) == 5
@test eval(:(let arg2 = -5; $ex; end)) == 0

relu(x) = x > 0 ? x : 0

ir = explicitbranch!(IR(@meta(relu(1)), slots = true))
ex = reloop(ir)

@test eval(:(let arg2 = 5; $ex; end)) == 5
@test eval(:(let arg2 = -5; $ex; end)) == 0

ir = explicitbranch!(IR(@meta(pow(1,1)), slots = true))
ex = reloop(ir)

@test eval(:(let arg2 = 5, arg3 = 3; $ex; end)) == 125

ir = explicitbranch!(IR(@meta(gcd(1,1)), slots = true))
ex = reloop(ir)

@test eval(:(let arg2 = 85, arg3 = 391; $ex; end)) == gcd(85, 391)

# Variables used across blocks (#37)

function sumloop(i)
  y = 0
  for x in 1:i
    y += x
  end
  return y
end

ir = explicitbranch!(IR(@meta(sumloop(2)), slots = true))
ex = reloop(ir)

for i in -1:5
  @test eval(:(let arg2 = $i; $ex; end)) == sumloop(i)
end

# Inlining must preserve evaluation order (#188).
reloop_read(r) = (a = r[]; r[] = 2; a)
reloop_reverse(r) = (a = popfirst!(r); b = popfirst!(r); b - a)

reloop_global = 1
reloop_write_global!() = (global reloop_global = 2; 3)
reloop_read_global() = (a = reloop_write_global!(); (reloop_global, a))

@testset "Reloop evaluation order" begin
  for inline in (true, false)
    ex = reloop(IR(typeof(reloop_read), Base.RefValue{Int}); inline)
    @test eval(:(let arg2 = $(Ref(1)); $ex; end)) == 1

    ex = reloop(IR(typeof(reloop_reverse), Vector{Int}); inline)
    @test eval(:(let arg2 = [1, 3]; $ex; end)) == 2

    global reloop_global = 1
    ex = reloop(IR(typeof(reloop_read_global)); inline)
    @test eval(:(let; $ex; end)) == (2, 3)
  end
end
