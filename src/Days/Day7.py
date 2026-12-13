import sys

from z3 import Int, Solver, sat, unsat, Optimize

vars = {}
solver = Optimize()

def add_var(s):
    if s in vars:
        return
    vars[s] = Int(s)

for line in sys.stdin.readlines():
    words = line.strip().split(" ")
    if len(words) == 4:
        sx = words[0] + "x"
        sy = words[0] + "y"
        add_var(sx)
        add_var(sy)
        px, py = words[3].split(",")
        solver.add(vars[sx] == int(px))
        solver.add(vars[sy] == int(py))
    elif len(words) == 5:
        sx = words[0] + "x"
        sy = words[0] + "y"
        add_var(sx)
        add_var(sy)
        tx = words[4] + "x"
        ty = words[4] + "y"
        add_var(tx)
        add_var(ty)
        dx, dy = words[2].split(",")
        solver.add(vars[tx] + int(dx) == vars[sx])
        solver.add(vars[ty] + int(dy) == vars[sy])
    elif len(words) == 6:
        sx = words[0] + "x"
        sy = words[0] + "y"
        add_var(sx)
        add_var(sy)
        tx = words[3] + "x"
        ty = words[3] + "y"
        add_var(tx)
        add_var(ty)
        rx = words[5] + "x"
        ry = words[5] + "y"
        add_var(rx)
        add_var(ry)
        solver.add_soft(2 * vars[sx] == vars[tx] + vars[rx])
        solver.add_soft(2 * vars[sy] == vars[ty] + vars[ry])
    else:
        print("INVALID")

if solver.check() == sat:
    model = solver.model()
    print(f"Solution found: x = {model[vars['Xx']]}, y = {model[vars['Xy']]}")