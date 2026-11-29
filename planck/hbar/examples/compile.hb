datatype Expr = Num{int} | Add{Expr, Expr} | Mul{Expr, Expr}
datatype Instr = Push{int} | IAdd{} | IMul{}

val append_code : xs:list(Instr) -> ys:list(Instr) -> list(Instr)
append_code([], ys) := ys
append_code(x :: xs, ys) := x :: append_code(xs, ys)
decreasing xs

val size_expr : e:Expr -> r:int{r >= 1}
size_expr(Num{n}) := 1
size_expr(Add{a, b}) := size_expr(a) + size_expr(b) + 1
size_expr(Mul{a, b}) := size_expr(a) + size_expr(b) + 1
decreasing e

val eval_expr : e:Expr -> int
eval_expr(Num{n}) := n
eval_expr(Add{a, b}) := eval_expr(a) + eval_expr(b)
eval_expr(Mul{a, b}) := eval_expr(a) * eval_expr(b)
decreasing e

val compile_expr : e:Expr -> list(Instr)
compile_expr(Num{n}) := Push{n} :: []
compile_expr(Add{a, b}) := append_code(compile_expr(a), append_code(compile_expr(b), IAdd{} :: []))
compile_expr(Mul{a, b}) := append_code(compile_expr(a), append_code(compile_expr(b), IMul{} :: []))
decreasing e

val step_instr : i:Instr -> s:list(int) -> list(int)
step_instr(Push{n}, s) := n :: s
step_instr(IAdd{}, []) := []
step_instr(IAdd{}, y :: []) := y :: []
step_instr(IAdd{}, y :: x :: r) := (x + y) :: r
step_instr(IMul{}, []) := []
step_instr(IMul{}, y :: []) := y :: []
step_instr(IMul{}, y :: x :: r) := (x * y) :: r

val run_code : c:list(Instr) -> s:list(int) -> list(int)
run_code([], s) := s
run_code(i :: r, s) := run_code(r, step_instr(i, s))
decreasing c

lemma run_append : xs:list(Instr) -> ys:list(Instr) -> s:list(int) -> {run_code(append_code(xs, ys), s) == run_code(ys, run_code(xs, s))} by induction xs

lemma compile_ok : e:Expr -> s:list(int) -> {run_code(compile_expr(e), s) == eval_expr(e) :: s} by induction e
