# Draft rule change: agent riding box1 on buzzer1 (revises J8)

Status: draft by A, 2026-12-15, for D's agreement (then to the spec advisor).

## Why
J8 (agreed 2026-12-14) leaves out the agent riding buzzer1. D reports (2026-12-15) that in the
game the agent can ride box1 while box1 rides buzzer1, and jump between it and pedestal1.
This may get the agent west past gate9 with gate10 and gate12 handled.

## Facts from D
- F1. box1 hovering at location38 is taken by buzzer1 passing floor-blower2 (already in J8).
- F2. The agent hovering at location38 is taken onto box1's top when buzzer1, carrying box1,
  rises under it at floor-blower2.  Jumping down onto box1 there gives the same result.
- F3. pedestal1 is within a maximum jump of buzzer1's line (2026-12-15), though the model puts
  it 6.5 m from the line and the default jump reaches 2.5 m.
- F4. Riding box1, the agent can jump over gate10 (tested); the ride itself is broken by
  buzzer1 crossing a connector1 relay (J4a; not modelled).

## Proposed rules
- R1. Boarding.  With box1 riding buzzer1 and the agent hovering at location38, the agent can
  board box1 whenever buzzer1's stretch includes floor-blower2.  Since time is not modelled,
  rising-under and jumping-down are one action.
- R2. Riding.  The riding agent has no location of its own: like box1, it is somewhere in the
  stretch and moves with it.  It may hold one object.  box1 cannot be taken off the buzzer
  while the agent rides it.
- R3. Getting off to the ground.  From box1 the agent can get down to the ground at any path
  location inside the stretch.
- R4. Pedestal1 jump (special, named in the spec).  When the stretch covers the part of the
  path beside pedestal1 (between gate10 and gate12), the agent can jump from box1 onto
  pedestal1's top (a 1 m rise, at the limit) and back down onto box1.  It is written as a
  named fact in the spec, not by raising the default jump distance, which also sets reach
  for picking up and putting down everywhere.
- R5. A screen inside a stretch with a riding agent drops the state, as it does for box1 now.

## Left out (reconsider if needed)
- Jumping over a closed gate from box1 (F4): not needed for the pedestal1 plan.
- Buzzer1 blocking beams in passing (J4a) still omitted.
