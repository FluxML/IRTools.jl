function offset_handler(ex, after, offset)
  offset == 0 && return ex
  if (isexpr(ex, :enter) || isexpr(ex, :catch)) && ex.args[1] > after
    return Expr(ex.head, ex.args[1] + offset, ex.args[2:end]...)
  end
  return ex
end

function inlinehere!(ir, line, source, args...)
  offset = length(blocks(ir.to))-1
  env = Dict()
  retvalue = nothing
  rename(x::Variable) = env[x]
  rename(x::Expr) = Expr(x.head, rename.(x.args)...)
  rename(x::Statement) = stmt(x; expr=rename(offset_handler(x.expr, 0, offset)), line=line)
  rename(x) = x
  for (name, arg) in zip(arguments(source), args)
    env[name] = arg
  end
  for bl in blocks(source)
    if bl.id != 1
      block!(ir)
      for (arg, T) in zip(arguments(bl), argtypes(bl))
        env[arg] = blockargument!(ir, T)
      end
    end
    for (v, st) in bl
      env[v] = push!(ir, rename(st))
    end
    for br in branches(bl)
      if isreturn(br)
        retvalue = rename(returnvalue(br))
      else
        branch!(ir, br.block+offset, rename.(br.args)..., unless = rename(br.condition))
      end
    end
  end
  return retvalue
end

"""
    inline(ir, location, source)

Replace the function call at `ir[location]` with the IR `source`. The inlined IR
will use the function arguments at `ir[location]` as its input.

```
julia> foo(x, y) = max(x, y)+1

julia> ir = @code_ir foo(1, 1)
1: (%1, %2, %3)
  %4 = Main.max(%2, %3)
  %5 = %4 + 1
  return %5

julia> inline(ir, var(4), @code_ir(max(1,1)))
1: (%1, %2, %3)
  %4 = %3 < %2
  %5 = Base.ifelse(%4, %2, %3)
  %6 = %5 + 1
  return %6
```
"""
function inline(ir::IR, loc::Variable, source::IR)
  # Include the block that merge_returns! may add when shifting caller targets.
  source = merge_returns!(copy(source)) # TODO preserve type info
  offset = length(blocks(source)) - 1
  startblock = haskey(ir, loc) ? block(ir, loc).id : length(blocks(ir))
  pr = Pipe(ir)
  branches(pr) do br
    if br.block > startblock
      Branch(br, block = br.block + offset)
    else
      return br
    end
  end
  for (v, st) in pr
    if v === loc
      # TODO: when inlining, we set all statements from source
      # ....  at the line from loc. Ideally, we use the `inlined_at` field.
      line = ir[loc].line
      ex = ir[loc].expr
      delete!(pr, v)
      v′ = inlinehere!(pr, line, source, ex.args...)
      substitute!(pr, v, substitute(pr, v′))
    else
      ex = offset_handler(st.expr, startblock, offset)
      ex === st.expr || (pr[v] = stmt(st, expr = ex))
    end
  end
  return finish(pr)
end
