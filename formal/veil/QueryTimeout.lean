import Veil

/- Model impl/query_timeout.ml on one execution thread. Time advances
   independently of checks, including while a callback is blocked.
   With clock 0..4 and durations 1..3, 8 represents no deadline. -/
veil module QueryTimeout

individual clock : Nat
individual current : Nat
individual saved : List Nat

-- Independent specification: count down each requested budget separately,
-- even when the implementation reuses an earlier absolute deadline.
individual budgets : List Nat
individual timedOut : Bool
individual expectedTimeout : Bool

after_init {
  clock := 0
  current := 8
  saved := []
  budgets := []
  timedOut := false
  expectedTimeout := false
}

action advance {
  require clock < 4
  clock := clock + 1
  budgets := budgets.map (fun b => if b = 8 then 8 else b - 1)
}

-- Zero encodes an omitted timeout. Each invocation starts a fresh budget.
action enterQuery (duration : Fin 4) {
  require saved.length < 3
  require clock < current
  let expires := if duration.val = 0 then 8 else clock + duration.val
  saved := current :: saved
  current := if current ≤ expires then current else expires
  budgets := (if duration.val = 0 then 8 else duration.val) :: budgets
}

-- A successful callback still goes through the final deadline check.
-- A timeout unwinds the same frame as any other exception. The caller
-- can catch the exception or propagate it by unwinding another frame.
action finishQuery (raised : Bool) {
  require saved ≠ []
  timedOut := !raised && decide (clock ≥ current)
  expectedTimeout := !raised && budgets.contains 0
  current := saved.headD 8
  saved := saved.tail
  budgets := budgets.tail
}

safety [earliest_deadline] (if current = 8 then 8 else current - clock) = budgets.foldr min 8
safety [timeout_at_return] timedOut = expectedTimeout

#gen_spec
#model_check interpreted {} {} (sequential := true)

end QueryTimeout
