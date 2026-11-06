import Lean
open Lean Elab Command

def before := 1

set_option maxHeartbeats 0

-- Polls for cancellation, like any elaborator does, and otherwise runs for hours.
run_meta do
  for i in [0:100000000000] do
    if i % 1000 == 0 then Core.checkSystem "slow"

def after := 2
