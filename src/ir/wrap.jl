module Wrap

using MacroTools: isexpr, prewalk

using ..Inner, ..IRTools
import ..Inner: IR, Variable, Statement, Branch, BasicBlock, Meta, block!,
  undef, unreachable, varmap, argument!, branch!, return!, LineInfoNode, predecessorids
import Core: CodeInfo, GotoNode, SSAValue
import Core.Compiler: IRCode, CFG, GotoIfNot, ReturnNode, StmtRange

import Core.Compiler: InstructionStream

const LineType = Int32

@static if VERSION ≥ v"1.12.0-DEV.173"
  addline!(lines, li) = push!(lines, li, Int32(0), Int32(0))
else
  addline!(lines, li) = push!(lines, li)
end

unvars(ex) = prewalk(x -> x isa Variable ? SSAValue(x.id) : x, ex)

function IRCode(ir::IR)
  defs = IdDict()
  stmts, types, lines = [], [], Int32[]
  index = Int[]
  for b in IRTools.blocks(ir)
    if b.id == 1
      for (i, arg) in enumerate(IRTools.arguments(b))
        defs[arg] = Core.SlotNumber(i)
      end
    else
      @assert isempty(BasicBlock(b).args)
    end
    for (v, st) in b
      defs[v] = Variable(length(stmts)+1)
      ex = varmap(x -> get(defs, x, x), st.expr) |> unvars
      @static if isdefined(Core.IR, :EnterNode)
        ex = isexpr(ex, :enter) ? Core.EnterNode(ex.args...) : ex
      end
      push!(stmts, ex)
      push!(types, st.type)
      addline!(lines, st.line)
    end
    for br in BasicBlock(b).branches
      if IRTools.isreturn(br)
        x = get(defs, br.args[1], br.args[1]) |> unvars
        push!(stmts, ReturnNode(x))
      elseif br == unreachable
        push!(stmts, ReturnNode())
      elseif br.condition === nothing
        push!(stmts, GotoNode(br.block))
      else
        cond = get(defs, br.condition, br.condition) |> unvars
        push!(stmts, GotoIfNot(cond, br.block))
      end
      push!(types, Any); addline!(lines, Int32(0))
    end
    push!(index, length(stmts)+1)
  end
  ranges = StmtRange.([1, index[1:end-1]...], index.-1)
  succs = map.(x -> x.id, IRTools.successors.(IRTools.blocks(ir)))
  preds = predecessorids(ir)
  bs = Core.Compiler.BasicBlock.(ranges, preds, succs)
  cfg = CFG(bs, index)

  flags = UInt32[0x00 for _ in stmts]
  sps = Core.Compiler.VarState[]

  stmtinfo = Core.Compiler.CallInfo[Core.Compiler.NoCallInfo() for _ in 1:length(stmts)]
  stmts = InstructionStream(stmts, types, stmtinfo, lines, flags)
  meta = Expr[]
  @static if VERSION ≥ v"1.12.0-DEV.173"
    # Statements' codelocs index `ir.lines`, so the parent line table has one entry per line.
    nlocs = length(ir.lines)
    codelocs = fill(Int32(0), 3nlocs)

    if !isempty(ir.lines)
      topfile, topline = first(ir.lines).file, first(ir.lines).line

      for i in 1:3:length(lines)
        lineidx = lines[i]
        if lineidx == 0
          continue
        end
        LI = ir.lines[lineidx]
        # TODO: support inlining, see passes/inline.jl
        @assert LI.file === topfile && LI.inlined_at == 0
        codelocs[3lineidx - 2] = LI.line
      end
    else
      topline = Int32(1)
    end
    codelocs = @ccall jl_compress_codelocs(topline::Int32, codelocs::Any, nlocs::Csize_t)::Any

    debuginfo = Core.Compiler.DebugInfoStream(lines)
    debuginfo.def = ir.meta isa Meta ? ir.meta.instance : :var"n/a"
    debuginfo.linetable = Core.DebugInfo(debuginfo.def, nothing, Core.svec(), codelocs)
    IRCode(stmts, cfg, debuginfo, ir.blocks[1].argtypes, meta, sps)
  else
    mod, meth = ir.meta isa Meta ? (ir.meta.method.module, ir.meta.method) : (Main, nothing)
    linetable = map(li -> Core.LineInfoNode(mod, meth, li.file, LineType(li.line), LineType(li.inlined_at)),
                    ir.lines)
    IRCode(stmts, cfg, linetable, ir.blocks[1].argtypes, meta, sps)
  end
end

isgotoifnot(@nospecialize(ex)) = (@assert !isexpr(ex, :gotoifnot); ex isa Core.GotoIfNot)
destruct_gotoifnot(@nospecialize(ex)) = Any[ex.cond, ex.dest]

isreturn(@nospecialize(ex)) = (@assert !isexpr(ex, :return); ex isa ReturnNode)
retval(@nospecialize(ex)) = ex.val

function blockstarts(ci::CodeInfo)
  bs = Int[]
  terminator = false
  for i = 1:length(ci.code)
    ex = ci.code[i]
    if isgotoifnot(ex)
      _, dest = destruct_gotoifnot(ex)
      push!(bs, dest)
      terminator = true
    elseif ex isa GotoNode || isreturn(ex)
      ex isa GotoNode && push!(bs, ex.label)
      i < length(ci.code) && push!(bs, i+1)
      terminator = false
    elseif terminator
      push!(bs, i)
      terminator = false
    end
  end
  return sort(unique(bs))
end

# TODO more informative names, while avoiding clashes.
slotname(ci, s) = Symbol(:_, s.id)

function IR(ci::CodeInfo, nargs::Integer; meta = nothing, slots = true)
  bs = blockstarts(ci)
  codelocs, linetable = @static if VERSION ≥ v"1.12.0-DEV.173"
    def = isnothing(meta) ? :var"n/a" : meta.instance
    N = length(ci.code)
    codelocs = fill(0, N)
    linetable = LineInfoNode[]

    # NOTE: we could be faster about decoding here and support inlining?
    for pc in 1:N
      LI = Base.IRShow.buildLineInfoNode(ci.debuginfo, def, pc)
      if !isempty(LI)
        linode = first(LI) # ::Base.IRShow.LineInfoNode
        push!(linetable, LineInfoNode(linode.file, linode.line))
        codelocs[pc] = length(linetable)
      end
    end

    codelocs, linetable
  else
    ci.codelocs, map(li -> LineInfoNode(li.file, li.line), ci.linetable)
  end
  ir = IR(linetable, meta = meta)
  # Avoid calling user-defined hash and equality methods on constants in generated code.
  _rename = IdDict()
  rename(ex, line) = prewalk(ex) do x
    haskey(_rename, x) && return _rename[x]
    x isa Core.SlotNumber && return Inner.Slot(slotname(ci, x))
    if meta isa Meta && isexpr(x, :static_parameter) && Inner.isunbound_sparam(meta.sparams[x.args[1]])
      name = Inner.sparam_name(meta.method.sig, x.args[1])
      return push!(ir, IRTools.stmt(IRTools.xcall(Inner, :throw_undefined_sparam, QuoteNode(name)), line = line))
    end
    return x
  end
  for i = 1:nargs
    arg = argument!(ir)
    _rename[Core.SlotNumber(i)] = arg
    # As of Julia 1.14, lowered code (e.g. the `:new` in a struct constructor)
    # can reference arguments as `Core.Argument` rather than `Core.SlotNumber`.
    _rename[Core.Argument(i)] = arg
  end
  for i = 1:length(ci.code)
    insorted(i, bs) && block!(ir)
    ex = ci.code[i]
    line = codelocs[i]
    if ex isa Core.NewvarNode
      # Variables local to a loop are unassigned again in each iteration.
      slots || push!(ir, Expr(:(=), rename(ex.slot, line), undef))
    elseif @static if isdefined(Core.IR, :EnterNode); ex isa Core.IR.EnterNode else isexpr(ex, :enter) end
      catch_dest = @static if isdefined(Core.IR, :EnterNode)
          ex.catch_dest
      else
          ex.args[1]
      end
    enter_expr = Expr(:enter, findfirst(==(catch_dest), bs)+1)
      isdefined(ex, :scope) && push!(enter_expr.args, rename(ex.scope, line))
      _rename[Core.SSAValue(i)] = push!(ir, enter_expr)
    elseif ex isa GotoNode
      branch!(ir, findfirst(==(ex.label), bs)+1)
    elseif isgotoifnot(ex)
      cond, dest = destruct_gotoifnot(ex)
      branch!(ir, findfirst(==(dest), bs)+1,
              unless = rename(cond, line))
    elseif isreturn(ex)
      return!(ir, rename(retval(ex), line))
    elseif ex isa GlobalRef && VERSION >= v"1.12.0-DEV.173"
      # As of Julia 1.12, lowering hoists the callee of a call into its own
      # statement (e.g. `%4 = Main.:*; %5 = (%4)(%2, %3)`). Inline such bare
      # `GlobalRef` statements back into their use sites so the IR retains the
      # shape it had on earlier versions (`%4 = %2 * %3`).
      #
      # This must stay gated to versions that actually hoist: on <1.12, lowering
      # never emits a bare `GlobalRef` statement, but downstream IR producers
      # (e.g. Zygote's forward-mode dynamo) can, and inlining those reshapes the
      # IR in a way that breaks them (Zygote's nested `pushforward` recursed
      # without terminating on Julia 1.10).
      _rename[Core.SSAValue(i)] = ex
    else
      _rename[Core.SSAValue(i)] = push!(ir, IRTools.stmt(rename(ex, line), line = line))
    end
  end
  return ir
end

function IR(meta::Meta; slots = false, prune = true)
  ir = IR(meta.code, meta.nargs, meta = meta, slots = slots)
  slots && return ir
  ir = IRTools.ssa!(ir)
  if prune
    ir = ir |> IRTools.prune! |> IRTools.renumber
  end
  return ir
end

function IR(Ts::Type...; slots = false, prune = true)
  m = IRTools.meta(Tuple{Ts...})
  m == nothing && return
  IR(m, slots = slots, prune = prune)
end

end
