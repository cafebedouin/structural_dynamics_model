# audit_log OQ-390
OPEN HEAD f196f6704bbec009bd9bf568686b8e9f1ca488ec 2026-12-15T11:02:00Z
2eeb94e651724bfb0aee4df6bb77c5d2  audits/2026-12-15_oq390_commitment_algebra/PREREGISTRATION.md
300635a5b3b742709a4fb996f621e6e5  python/audits/oq390_swap_algebra.py
3b85df826a5ccd34cb9e307a52701a1c  audits/2026-12-15_oq390_commitment_algebra/label_sheet.tsv
labels do not exist yet at this point

## Rater B (sonnet) labels landed 2026-12-15T11:06:04Z, analysis NOT run
99071ffe32bcb1e7f35e0da4fc4df393  audits/2026-12-15_oq390_commitment_algebra/labels_B.tsv
Rater's own caveat: less deliberation per row in later part01/part02 rows; near-duplicates coded quickly; continuity, locus and suspicion hardest.

## Rater A (opus) labels landed 2026-12-15T11:08:58Z, analysis NOT run
c2c9f84d99d89bef0777273134a50679  audits/2026-12-15_oq390_commitment_algebra/labels_A.tsv
run A exit 0 2026-12-15T11:12:53Z
run B exit 0 2026-12-15T11:15:21Z

## Outside seat frozen 2026-12-15T11:19:24Z, HEAD bfa0bcc07, no SubQ call made yet
4e592146c9b913ba8530d93989643285  audits/2026-12-15_oq390_commitment_algebra/ADDENDUM_outside_seat.md
f11faa6c59914da61d63d68931fe057a  python/audits/oq390_outside_seat.py
a4c67da42dd056a155b9b0b08289b1c3  audits/2026-12-15_oq390_commitment_algebra/seat/code.txt
b6fd49d35ed5c2ae2aaffd7a885dd125  audits/2026-12-15_oq390_commitment_algebra/seat/discover.txt
0821f6602de4120cb3bc7e5ea869f90d  audits/2026-12-15_oq390_commitment_algebra/seat/rate.txt

## Commutation arm frozen 2026-12-15T11:22:04Z HEAD b7113bb56; only name counts computed so far
59e045e134cf968122a25b327e247a67  audits/2026-12-15_oq390_commitment_algebra/ADDENDUM_commutation.md
03ce3b2db95be0b137d4c6849f356738  python/audits/oq390_commutation.py
dd3ea16b390c6d63502b6925ef933a81  /tmp/claude-1000/s/973771623783/scratchpad/seat/brief.txt
958f4b2ef0f8a5c90ae47349f5a1071d  /tmp/claude-1000/s/973771623783/scratchpad/seat/brief/BRIEF.md
36e0410f9585d8d4f44c11c006632e2e  /tmp/claude-1000/s/973771623783/scratchpad/seat/brief/case.md
commutation run 2026-12-15T11:23:04Z
BUG (found on reading output): P2's bootstrap merged duplicated contests, so one party drawn twice counted as two parties that never trade. P2 interval in run_commutation.txt is INVALID; P1 and P4 do not use that path. Repair + post-hoc checks: run_commutation_followup.txt

## SubQ ratings and proposed axes landed 2026-12-15T11:38:23Z; held-out coding NOT yet requested
1c604f9302ff7d133c7e88154301a617  audits/2026-12-15_oq390_commitment_algebra/labels_C.tsv
67612b301149dd4e942923d2e94dc74c  audits/2026-12-15_oq390_commitment_algebra/seat_axes.json
f11faa6c59914da61d63d68931fe057a  python/audits/oq390_outside_seat.py
