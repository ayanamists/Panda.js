namespace BlogProofs

-- @chunk: add-zero
theorem my_add_zero (n : Nat) : n + 0 = n := by
  rfl
-- @end

-- @chunk: add-comm
theorem my_add_comm (n m : Nat) : n + m = m + n := by
  induction n with
  | zero =>
    simp [Nat.zero_add]
  | succ k ih =>
    rw [Nat.succ_add, ih, Nat.add_succ]
-- @end

-- @chunk: check-demo
#check my_add_comm
-- @end

end BlogProofs
