import Std

/-! Projection of `src/Hach/Core.hs`, `goalLoopFrom`, onto the no-progress streak
of an active goal. A `cap : Nat` denotes the effective `goalBlockCap` value after
validation/defaulting (all valid Hach inputs are in `0 .. maxBound :: Int`).
We do not model the parser. The counter uses mathematical naturals; with a
positive valid cap the bound below keeps its increment representable. With cap
zero only the absence of a cap pause is relevant, not machine overflow.

Events describe paths that actually reach the indicated observation or check.
Other exits (e.g. goal met, evaluator error, failed prompt) end the trace; they
are not more not-met checks. This is not a termination model for providers, tool
execution, or the full Haskell runtime. -/
namespace GoalProgress

inductive State where
  | quiet (streak : Nat) -- no execution since the last check / submission
  | usedTool              -- execution latched; stored streak already zero
  | paused                -- block cap returned, goal still active, streak zero
  | limited (streak : Nat) -- nextTurnLimit returned before the block-cap guard
  deriving DecidableEq, Repr

inductive Event where
  | executed              -- any ToolExecuted, including an executed tool error
  | noExecution           -- e.g. denied or invalid; does not clear the latch
  | notMet (nextLimit : Bool)
  deriving DecidableEq, Repr

open State Event

def streak : State → Nat
  | quiet n | limited n => n
  | usedTool | paused => 0

/-- `goalLoopFrom` starts every new submission for an active goal this way,
regardless of its persisted count. This is outside the automatic loop. -/
def resume (_persistedStreak : Nat) : State := quiet 0

def afterCheck (cap n : Nat) (nextLimit : Bool) : State :=
  if nextLimit then limited n
  else if 0 < cap ∧ cap ≤ n then paused else quiet n

def step (cap : Nat) : State → Event → State
  | paused, _ => paused
  | limited n, _ => limited n
  | _, executed => usedTool
  | s, noExecution => s
  | quiet n, notMet l => afterCheck cap (n + 1) l
  | usedTool, notMet l => afterCheck cap 0 l

def run (cap : Nat) (s : State) (events : List Event) : State :=
  events.foldl (step cap) s

/-- Both reset sites: execution immediately zeroes the count, and a subsequent
not-met check consumes the latch even across an intervening nonexecution. -/
theorem execution_reset (cap n : Nat) :
    streak (step cap (quiet n) executed) = 0 ∧
    run cap (quiet n) [executed, noExecution, notMet false] = quiet 0 := by
  simp [streak, run, step, afterCheck] <;> omega

theorem pause_and_resume (persisted : Nat) :
    streak paused = 0 ∧ resume persisted = quiet 0 := ⟨rfl, rfl⟩

/-- A live quiet state must be *strictly* below a positive cap. A separate
turn/spend limit may return the threshold value without a block-cap reset. -/
def Bounded (cap : Nat) : State → Prop
  | quiet n => n < cap
  | limited n => n ≤ cap
  | _ => True

private theorem bounded_step {cap : Nat} (hc : 0 < cap) (s : State) (e : Event)
    (hs : Bounded cap s) : Bounded cap (step cap s e) := by
  have checkBound (n : Nat) (hn : n ≤ cap) (l : Bool) : Bounded cap (afterCheck cap n l) := by
    by_cases hit : cap ≤ n <;> cases l <;> simp only [afterCheck, hc, true_and, hit, Bool.false_eq_true, ite_false, ite_true, Bounded] <;> omega
  cases s <;> cases e <;> first | apply checkBound <;> simp_all [Bounded] <;> omega | simp_all [step, Bounded]

theorem bounded_trace {cap : Nat} (hc : 0 < cap) (events : List Event)
    (s : State) (hs : Bounded cap s) : Bounded cap (run cap s events) := by
  induction events generalizing s with
  | nil => exact hs
  | cons e es ih => exact ih _ (bounded_step hc s e hs)

theorem bounded_submission {cap : Nat} (hc : 0 < cap) (events : List Event) (old : Nat) :
    Bounded cap (run cap (resume old) events) := bounded_trace hc events _ hc

/-- Count actual checks, not prompts. Until the threshold each tool-free,
unlimited not-met check advances by exactly one. Zero disables the guard. -/
theorem quiet_prefix (cap n k : Nat) (h : cap = 0 ∨ n + k < cap) :
    run cap (quiet n) (List.replicate k (notMet false)) = quiet (n + k) := by
  induction k generalizing n with
  | zero => rfl
  | succ k ih =>
    rw [List.replicate_succ]
    change run cap (afterCheck cap (n + 1) false) _ = _
    have hguard : ¬(0 < cap ∧ cap ≤ n + 1) := by omega
    simp only [afterCheck, Bool.false_eq_true, ite_false, hguard] at *
    rw [ih (n + 1) (by omega)]
    congr 1 <;> omega

/-- From any live quiet streak below cap, the *next cap - n* quiet checks
pause the submission. No external limit, execution, or new submission intervenes. -/
theorem quiet_hits_cap {cap n : Nat} (h : n < cap) :
    run cap (quiet n) (List.replicate (cap - n) (notMet false)) = paused := by
  let k := cap - n - 1
  have hk : cap - n = k + 1 := by dsimp [k]; omega
  have hlast : n + k + 1 = cap := by dsimp [k]; omega
  rw [hk, List.replicate_succ']
  change List.foldl _ _ (_ ++ _) = _
  rw [List.foldl_append]
  change run cap (run cap (quiet n) _) [notMet false] = paused
  rw [quiet_prefix cap n k (Or.inr (by omega))]
  simp [run, step, afterCheck, hlast, show 0 < cap by omega]

/-- A single submission, never resumed: each round executes a tool, completes,
and receives GoalNotYetMet. No turn/spend limit fires. Use non-repeating tool
calls so Core's repeated-read guard need not end the trace. -/
def toolRounds (cap : Nat) : Nat → State
  | 0 => resume 0
  | k + 1 => run cap (toolRounds cap k) [executed, notMet false]

/-- Infinite witness, not just a cycle allowed from some unreachable state:
at every natural-numbered round of this same run both phases remain live.
History and total checks grow; it is the *progress projection* that cycles. -/
theorem infinite_tool_cycle (cap k : Nat) :
    toolRounds cap k = quiet 0 ∧ step cap (toolRounds cap k) executed = usedTool := by
  induction k with
  | zero => exact ⟨rfl, rfl⟩
  | succ k ih =>
    have h : toolRounds cap (k + 1) = quiet 0 := by
      rw [toolRounds, ih.1]
      exact (execution_reset cap 0).2
    exact ⟨h, by rw [h]; rfl⟩

end GoalProgress
