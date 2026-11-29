datatype Cmd = Inc{int} | Dec{int} | Reset{}

val max2 : a:int -> b:int -> r:int{r >= a and r >= b}
max2(a, b) := if (a >= b) a else b

val clamp : lo:int -> hi:int{hi >= lo} -> x:int -> r:int{r >= lo and r <= hi}
clamp(lo, hi, x) := if (x < lo) lo else if (x > hi) hi else x

val len2 : xs:list(int) -> r:int{r >= 0}
len2(xs) := match xs {
    [] -> 0
  | _ :: rest -> len2(rest) + 1
}
decreasing xs

val count_pos : xs:list(int) -> r:int{r >= 0}
count_pos([]) := 0
count_pos(x :: rest) := if (x > 0) count_pos(rest) + 1 else count_pos(rest)
decreasing xs

val apply_cmd : c:Cmd -> n:int{n >= 0} -> r:int{r >= 0}
apply_cmd(c, n) := match c {
    Inc{k} -> if (k >= 0) n + k else n
  | Dec{k} -> if (k <= n) n - k else n
  | Reset{} -> 0
}

val run_cmds : cs:list(Cmd) -> n:int{n >= 0} -> r:int{r >= 0}
run_cmds([], n) := n
run_cmds(c :: rest, n) := run_cmds(rest, apply_cmd(c, n))
decreasing cs

lemma count_pos_le : xs:list(int) -> {count_pos(xs) <= len2(xs)} by induction xs
