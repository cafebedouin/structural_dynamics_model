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
prior-art grep (seed text | prompt leak | lexical | shared vocabulary) in build_discipline.md: 0 lines
run seat analysis done; CLOSE HEAD 12d2da230e5a9544ce1ba68a5203e5c408f98708 2026-12-15T11:55:10Z
commits between open and close:
12d2da230 cafebedouin OQ-390: SubQ ratings and its four proposed axes frozen before held-out coding
d74ea3587 cafebedouin OQ-390: Grok seat's approach and its replicated-support test
9b0fd7371 cafebedouin OQ-390: reading-vs-model test proposed by the Gemini and SubQ seats
f4619c7fd cafebedouin OQ-390: commutation run, P2 interval repair, inside seats and SubQ approach
e98b7ecf5 cafebedouin OQ-390: observer x commitment commutation arm frozen before any role comparison; neutral brief for the seats
b7113bb56 cafebedouin OQ-390: outside-seat addendum, prompts and analysis frozen before any SubQ call
bfa0bcc07 cafebedouin OQ-390: frozen analysis run on raters A and B (raw output)
7d0bb5ec9 cafebedouin OQ-390: rater A labels frozen, analysis not yet run
27f736667 cafebedouin OQ-390: rater B labels frozen, analysis not yet run
4d0a560f7 cafebedouin OQ-390 minted; commitment-algebra prereg, instrument and label sheet frozen before any label exists
SHARED_GROUND_DRAFT.md drafted 2026-12-15T12:06:24Z from claims only; observer predictions precede any look at these ten contests' stakeholder tables

## Incidence pilot frozen 2026-12-15T15:02:12Z HEAD d1b87b4f8; names and coverage only, no role read
09da1cb25846a4b2778291266ff8e5ef  audits/2026-12-15_oq390_commitment_algebra/ADDENDUM_incidence.md
2c27ecb51a4061f52561d10813acc629  audits/2026-12-15_oq390_commitment_algebra/incidence/SOURCES.md
56fd5fd5e90924289170d1365514ceb9  audits/2026-12-15_oq390_commitment_algebra/incidence/prompt_gut.txt
e340dacce418bc571963d3e5ed7b147e  audits/2026-12-15_oq390_commitment_algebra/incidence/prompt_table.txt
610ee67ff93d5ca3e0a1eb8292b39189  audits/2026-12-15_oq390_commitment_algebra/incidence/shared_ground.json
40de9babbbe7986c8a6cf9298cad8626  python/audits/oq390_incidence_pilot.py

## Incidence coder answers landed 2026-12-15T15:13:07Z, analysis NOT run
a702d2d416fca9696768c4019750219c  audits/2026-12-15_oq390_commitment_algebra/incidence/gut_opus.tsv
a545322599c25368953090883d09c6b4  audits/2026-12-15_oq390_commitment_algebra/incidence/gut_sonnet.tsv
0e2a9b3c1562d20f1ac5d809627ab06e  audits/2026-12-15_oq390_commitment_algebra/incidence/gut_subq.tsv
706020caef96f892f97f43ee4ddf5f10  audits/2026-12-15_oq390_commitment_algebra/incidence/table_opus.tsv
61855f84a68da9b7f41423966c51516c  audits/2026-12-15_oq390_commitment_algebra/incidence/table_sonnet.tsv
1797ebaa7fa3346fbb6bffa070a1fddf  audits/2026-12-15_oq390_commitment_algebra/incidence/table_subq.tsv
40de9babbbe7986c8a6cf9298cad8626  python/audits/oq390_incidence_pilot.py
incidence run done, post-hoc followup run after reading it; CLOSE 2026-12-15T15:15:30Z

## World-label arm frozen 2026-12-15T15:35:28Z HEAD 9c10aa1db; no label or new coder answer exists
05b92ffd73d4d5864adc7da6a34c12ee  audits/2026-12-15_oq390_commitment_algebra/ADDENDUM_world.md
eb9c79c7076ac2a68ce842e2c70138e8  audits/2026-12-15_oq390_commitment_algebra/world/prompt_gets.txt
71540fc7b1cf351775af97a667f1c2a2  audits/2026-12-15_oq390_commitment_algebra/world/prompt_label.txt
dc58cfe91b04c7a9417386c674f235c8  audits/2026-12-15_oq390_commitment_algebra/world/records_0.txt
b5c0b410a8b1209263b3583f888acf90  audits/2026-12-15_oq390_commitment_algebra/world/records_1.txt
2d757e3e7f118121e2650a4bbd0b0f5f  audits/2026-12-15_oq390_commitment_algebra/world/records_2.txt
fa18c0483732a225b606b1544221a1a6  python/audits/oq390_world_label.py

## World labels and gets/pays answers landed 2026-12-15T15:49:38Z, no role split run
41294c84ebdbefe6e5ed13e10aeac205  audits/2026-12-15_oq390_commitment_algebra/world/gets_opus.tsv
4614debfda5673b02a797eb2355d137e  audits/2026-12-15_oq390_commitment_algebra/world/gets_sonnet.tsv
65a2bcddb3e7eb5373260d52eabbdf80  audits/2026-12-15_oq390_commitment_algebra/world/gets_subq.tsv
7246da502eab9959dab983d73d1564c9  audits/2026-12-15_oq390_commitment_algebra/world/label_opus.tsv
7ed118fb07afb78c6862e24173b2307c  audits/2026-12-15_oq390_commitment_algebra/world/label_sonnet.tsv
ecef733f832d3be127433c9f91ab3d08  audits/2026-12-15_oq390_commitment_algebra/world/label_subq.tsv
fa18c0483732a225b606b1544221a1a6  python/audits/oq390_world_label.py
world-label run and post-hoc followup done; CLOSE 2026-12-15T15:51:34Z

## Mountain reading test frozen 2026-12-15T17:41:18Z
86c4295e68be585dae73e963533b35a5  audits/2026-12-15_oq390_commitment_algebra/ADDENDUM_mountain.md
c35810e5af3bcb895b15af6b55aa8669  audits/2026-12-15_oq390_commitment_algebra/mountain/make_sheet.py
d42f8f86de83310bed9816386b226470  audits/2026-12-15_oq390_commitment_algebra/mountain/prompt.txt
18a1fbe41d4f6fa971b7be6b2006bfb9  audits/2026-12-15_oq390_commitment_algebra/mountain/strata.json
