% ============================================================================
% CONSTRAINT STORY: gelassenheit_separation__consequence_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_gelassenheit_separation__consequence_reading, []).

:- use_module(constraint_indexing).
:- use_module(domain_priors).
:- use_module(narrative_ontology).

% --- Constraint Identity Rule (DP-001: ε-Invariance) ---
% Each constraint story must have a single, stable base extractiveness (ε).
% If changing the observable used to evaluate this constraint would change ε,
% you are looking at two distinct constraints. Write separate .pl files for
% each, link them with affects_constraint/2, and document the relationship
% in both files' narrative context sections.
%
% The context tuple is CLOSED at arity 4: (P, T, E, S).
% Do not add measurement_basis, beneficiary/victim, or any other arguments.
% Linter Rule 23 enforces context/4.
%
% See: epsilon_invariance_principle.md

% --- Namespace Hooks (Required for loading) ---
:- multifile
    domain_priors:base_extractiveness/2,
    domain_priors:suppression_score/2,
    domain_priors:theater_ratio/2,
    domain_priors:requires_active_enforcement/1,
    narrative_ontology:has_sunset_clause/1,
    narrative_ontology:interval/3,
    narrative_ontology:measurement/5,
    narrative_ontology:constraint_metric/3,
    narrative_ontology:constraint_beneficiary/2,
    narrative_ontology:constraint_victim/2,
    narrative_ontology:constraint_claim/2,
    narrative_ontology:affects_constraint/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
    narrative_ontology:cs_interpretation_layer_present/1,
    narrative_ontology:cs_kernel_id/2,
    narrative_ontology:cs_reading_relation/3,
    narrative_ontology:cs_axiom/3,
    narrative_ontology:cs_axiom_status/2,
    narrative_ontology:cs_axiom_grounding/3,
    narrative_ontology:cs_reference_frame/2,
    narrative_ontology:cs_drift_state/3,
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: gelassenheit_separation__consequence_reading
 *   human_readable: Old Order Technology Ordnung as Practice Preservation
 *   domain: religious_studies/technology_governance
 *
 * SUMMARY:
 *   The Old Order Amish technology Ordnung is a living commitment system: an
 *   unwritten, congregation-specific body of rules about which technologies
 *   may be used and where, interpreted by an unpaid ordained ministry and
 *   enforced by the ban. This story is one reading of the
 *   gelassenheit_separation kernel. The consequence reading holds that
 *   separation means preserving the community's practices, namely visiting,
 *   mutual aid, and geographic rootedness, and that a technology is judged by
 *   its effect on those practices rather than by whether it resembles a
 *   worldly artifact (the artifact reading) or whether it entangles the
 *   community in outside systems (the principle reading). It is the reading
 *   that allows a telephone in the barn, where it serves work and keeps the
 *   household present, while forbidding it in the home, where it would
 *   replace the visit; and that allows a tractor for belt power only, keeping
 *   field work within household labor. The arrangement genuinely coordinates
 *   communal goods and genuinely enforces them asymmetrically, so it is
 *   authored as tangled rope: beneficiaries and payers are both real, and the
 *   reading's own claim of low extraction is stated as a claim, not as the
 *   authored metric.
 *
 * KEY AGENTS:
 *   - ordained_leadership: agenda setter (organized/constrained) -- interprets and enforces the Ordnung
 *   - congregation_members: primary beneficiary (moderate/identity locked) -- receives mutual aid and visiting networks
 *   - economically_constrained_members: target (moderate/constrained) -- bears labor and opportunity costs of the technology rules
 *   - members_under_discipline: target (powerless/trapped) -- subject to the ban and shunning
 *   - departing_youth: target and absent voice (powerless/constrained) -- leaves and loses family ties
 *   - women_members: excluded voice (powerless/identity locked) -- not seated in ministry or decision-making
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(gelassenheit_separation__consequence_reading, 0.4).
domain_priors:suppression_score(gelassenheit_separation__consequence_reading, 0.58).
domain_priors:theater_ratio(gelassenheit_separation__consequence_reading, 0.22).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(gelassenheit_separation__consequence_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(gelassenheit_separation__consequence_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(gelassenheit_separation__consequence_reading, theater_ratio, 0.22).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(gelassenheit_separation__consequence_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(gelassenheit_separation__consequence_reading, resistance, 0.35).

% --- Constraint claim ---
narrative_ontology:constraint_claim(gelassenheit_separation__consequence_reading, tangled_rope).
narrative_ontology:human_readable(gelassenheit_separation__consequence_reading, "Old Order Technology Ordnung as Practice Preservation").
narrative_ontology:topic_domain(gelassenheit_separation__consequence_reading, "religious_studies/technology_governance").

domain_priors:requires_active_enforcement(gelassenheit_separation__consequence_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(gelassenheit_separation__consequence_reading, 'dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d').
narrative_ontology:cs_kernel_codification('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', implicit).
narrative_ontology:cs_authority_grounding('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', practice).
narrative_ontology:cs_interpretation_layer_present('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d').
narrative_ontology:cs_reading_relation('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', gelassenheit_separation__principle_reading, coexists_with).
narrative_ontology:cs_reading_relation('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', gelassenheit_separation__artifact_reading, influences).
narrative_ontology:cs_axiom('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', foundational, separation_is_practice_preservation).
narrative_ontology:cs_axiom_status(separation_is_practice_preservation, holdable).
narrative_ontology:cs_axiom_grounding('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', separation_is_practice_preservation, instrumental).
narrative_ontology:cs_axiom('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', secondary, technology_judged_by_communal_effect).
narrative_ontology:cs_axiom_status(technology_judged_by_communal_effect, holdable).
narrative_ontology:cs_axiom_grounding('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', technology_judged_by_communal_effect, empirically_contingent).
narrative_ontology:cs_reference_frame('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', communal_practice_preservation).
narrative_ontology:cs_drift_state('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', contemporary_digital_economy, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('dbe3f221-38f0-4cb5-a2c7-fb2b6498d54d', '').
narrative_ontology:cs_kernel_id(gelassenheit_separation__consequence_reading, gelassenheit_separation).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(gelassenheit_separation__consequence_reading, congregation_members).
narrative_ontology:constraint_beneficiary(gelassenheit_separation__consequence_reading, ordained_leadership).
narrative_ontology:constraint_victim(gelassenheit_separation__consequence_reading, economically_constrained_members).
narrative_ontology:constraint_victim(gelassenheit_separation__consequence_reading, members_under_discipline).
narrative_ontology:constraint_victim(gelassenheit_separation__consequence_reading, departing_youth).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(gelassenheit_separation__consequence_reading, congregation_members).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Bishops, ministers, and deacons read the unwritten Ordnung for their district, decide which technologies are permitted and where (a telephone in the barn but not the house, a tractor for belt power only), and administer the ban when a member refuses. They farm or work like their neighbors and draw no salary, but deference, agenda power, and moral authority flow to them. Leaving would mean giving up office and community at once, so exit is constrained for them too.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__consequence_reading, ordained_leadership, agenda_setter,
    organized, generational, constrained, regional).

% Households in the district receive barn raisings, mutual aid, shared work, visiting networks, and a ready-made moral world. They also give up schooling past eighth grade, private cars and telephones, and the technologies the Ordnung forbids, and they carry the costs indirectly when neighbors are disciplined. Their identity is constituted by the congregation, so leaving is less a move than a loss of self.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__consequence_reading, congregation_members, beneficiary,
    moderate, biographical, identity_locked, local).
narrative_ontology:stakeholder_secondary_role(gelassenheit_separation__consequence_reading, congregation_members, payer).

% Families without land or capital bear the sharpest edge of the rules: they must find work in Amish-owned shops or outside factories where the technology limits bite hardest, and the belt-power-only tractor rule keeps farm labor high. They accept the rules to stay, and moving to a more lenient district or leaving the church are real but costly options.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__consequence_reading, economically_constrained_members, payer,
    moderate, biographical, constrained, local).

% People who have broken the Ordnung, for a car, a television, or a divorce, face the ban: no shared meals, no church membership, limited contact with their own families. Their exit is trapped because leaving the ban means leaving the community entirely, and their children and spouse remain inside it.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__consequence_reading, members_under_discipline, payer,
    powerless, biographical, trapped, local).

% Young people who choose not to join after rumspringa, or who leave after joining, find that parents, siblings, and grandparents remain inside the church. Outside they can get jobs, schooling, and freedom, but birthdays, weddings, and funerals are shaded by the ban. They are the future the rules are meant to keep and the people least present when the rules are made.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__consequence_reading, departing_youth, payer,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(gelassenheit_separation__consequence_reading, departing_youth, excluded).

% Women keep households, gardens, visiting networks, and much of the labor that makes the community work, and they are central to the practices the Ordnung is said to preserve. They are not seated in the ministry and do not vote at the conference that sets the Ordnung, so their voice on the rules is indirect at best. Their identity and social world sit inside the church, which makes exit costly.
narrative_ontology:constraint_stakeholder(gelassenheit_separation__consequence_reading, women_members, excluded,
    powerless, biographical, identity_locked, local).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a face-to-face, mutually aiding, geographically rooted congregation: visiting, shared work, childcare, elder care, and barn raisings are organized through proximity and personal relationship rather than markets or mediated communication. The technology rules are calibrated to keep social life local and interpersonal.
% TRANSFER_FUNCTION: Moves restraint and labor from individual households into the common life: members give up private technology, extended schooling, and mobility; in return mutual aid flows from the congregation to households in need, and deference and agenda power flow to the ordained leadership.
% ABSENT_VOICES: Women are not seated in the ministry or the conference that sets the Ordnung; departing youth and ex-members under the ban are not in the room where the rules are decided; outside employers and neighbors who depend on Amish labor have no standing to object. Each would raise a different objection: women about who defines the practices being preserved, youth about the cost of the rules to those who leave, ex-members about the ban's reach into family life.
% DISAPPEARANCE_RATIONALE: The practices are real and would not vanish at once, but the boundary and the enforcement that sustain them would: within a generation the district would see private telephones, cars, and wage labor spread, visiting would shift to mediated forms, and the congregation would have to reconstitute itself on another basis or dissolve into the surrounding society. Arrangements depend on this constraint.
% FOUNDING_PROBLEM: How to keep a face-to-face, mutually aiding, geographically rooted congregation intact while its members live inside an industrializing and then digital economy.
% FOUNDING_PROBLEM_CORROBORATION: The ordained leadership attests that the problem is still live, citing the fragility of the young and the pressures of the outside world. Outside the beneficiary set, departing members and academic observers of Amish society attest that the community has persisted across wide variations in technology rules, so the problem may be dead or transformed while the rules persist as boundary maintenance. No consensus exists among those external witnesses.
narrative_ontology:disappearance_verdict(gelassenheit_separation__consequence_reading, world_rearranges).
narrative_ontology:founding_problem_status(gelassenheit_separation__consequence_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(gelassenheit_separation__consequence_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(gelassenheit_separation__consequence_reading, 'none', 1).
narrative_ontology:epsilon_provenance(gelassenheit_separation__consequence_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(gelassenheit_separation__consequence_reading_tests).
:- end_tests(gelassenheit_separation__consequence_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.40: the rules impose real restraint (eighth-grade schooling ceiling, no private cars or telephones, high farm labor), but most members receive substantial mutual aid and social insurance in return, and the rules are fine-grained and revised rather than absolute. The reading attests a lower figure because it counts only the burden net of preserved practices; the metric is the gross burden as I assess it. Suppression is 0.58: the ban and shunning are serious sanctions that reach into family life, though there is no violence and exit is legally open. Theater is 0.22: enforcement is mostly functional, but as the rule set multiplies more enforcement effort goes to boundary display than to the practices the reading names. Accessibility collapse is 0.60: alternatives exist (other Amish affiliations, Mennonite congregations, leaving), but identity lock makes them costly to take. Resistance is 0.35: departures, rumspringa, and quiet boundary-pushing are real but do not threaten the arrangement. Measurement series run on one shared time grid (1940-2025), so every metric is authored at every examined point; the drift is the rising cost of compliance as land prices, wage labor, and digital technology raise the price of restraint.
 *
 * PERSPECTIVAL GAP:
 *   The seats diverge sharply. From the ordained leadership's seat the Ordnung is protection: a shepherd's coordination that keeps the flock together. From the disciplined member's seat the same rules are a coercive ban reaching into the family. From a departing youth's seat the community appears as a wall around people they love. From a woman member's seat the practices being preserved are defined without her voice. The engine computes these per-seat classifications from power, exit, and role; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries receive low d: congregation members get mutual aid, visiting networks, and shared identity, and the ordained leadership gets deference and agenda power. Victims receive high d: economically constrained members pay the labor and opportunity costs, members under discipline sit near full target because the ban traps them, and departing youth sit near full target because leaving costs them family ties. Women members are excluded from decision-making and sit high on d despite their centrality to the practices. The derivation should distinguish the leadership (organized, beneficiary side) from the disciplined (powerless, target side) without overrides.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification work is to keep two errors apart. Reading the Ordnung as pure extraction would misdescribe the mutual aid, visiting, and rootedness that members actually receive and that the reading correctly names. Reading it as pure coordination would misdescribe the ban, the schooling ceiling, and the asymmetry of authority. Tangled rope holds both. The R5 mismatch check matters here: if the founding problem were judged dead while the disappearance verdict is world rearranges, that would be a capture flag. I judge the founding problem contested rather than dead: the practices the reading names are still produced, but they are also produced in communities with very different technology rules, so the rules may be doing boundary work more than practice work. That uncertainty is carried in omegas, not resolved by the claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This constraint is the consequence reading of the gelassenheit_separation kernel: is separation best interpreted as practice preservation rather than visible distinction (artifact reading) or structural isolation (principle reading)?',
    'Compare congregations whose Ordnungen differ: those that forbid a technology on artifact grounds versus those that permit it because visiting is preserved. Which rules actually sustain the community over a generation?',
    'If artifact-based rules sustain the community as well as consequence-based rules, the kernel''s meaning is underdetermined and the three readings coexist; if consequence-based rules correlate with community persistence, the consequence reading is vindicated.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'The kernel is contested among three readings; this story instantiates the consequence reading.').

omega_variable(
    visiting_causality,
    'Does banning the telephone in the home actually preserve visiting frequency and mutual aid, or does visiting persist through other mechanisms such as proximity, church district structure, and shared farm work?',
    'Comparative ethnographic and network data across congregations with different telephone rules, measuring visit frequency, mutual-aid flows, and distances between households.',
    'If visiting is insensitive to telephone rules, the consequence reading''s central empirical premise fails and the rules are better explained as boundary maintenance; if sensitive, the rules are genuine coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(visiting_causality, empirical, 'Whether the technology-practice causal claim holds.').

omega_variable(
    practice_preservation_vs_authority_preservation,
    'Are the technology rules calibrated to preserve community practices, or to preserve the ordained leadership''s authority to set them?',
    'Trace specific decisions (telephone shanty, belt-power tractors) through conference minutes and interviews: were they justified by observed practice effects or by authority maintenance?',
    'If authority preservation dominates, the constraint''s extraction is higher than the consequence reading attests and the balance shifts toward extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(practice_preservation_vs_authority_preservation, empirical, 'Whether the rules serve practices or the rulers.').

omega_variable(
    tractor_rule_effect,
    'Does restricting tractors to belt power actually preserve family farming and rootedness, or does it merely slow consolidation while raising the labor burden on households?',
    'Farm-economy data comparing Amish districts with different tractor rules: farm size, household labor, land prices, and exit rates.',
    'If the rule raises household labor without slowing consolidation, it is a cost on farm families with little coordination payoff; if it slows consolidation, it is doing what the reading claims.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tractor_rule_effect, empirical, 'Whether belt-power-only tractors preserve rootedness.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(gelassenheit_separation__consequence_reading, 1940, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(gela_tr_t1940, gelassenheit_separation__consequence_reading, theater_ratio, 1940, 0.1).
narrative_ontology:measurement(gela_tr_t1960, gelassenheit_separation__consequence_reading, theater_ratio, 1960, 0.13).
narrative_ontology:measurement(gela_tr_t1980, gelassenheit_separation__consequence_reading, theater_ratio, 1980, 0.16).
narrative_ontology:measurement(gela_tr_t1995, gelassenheit_separation__consequence_reading, theater_ratio, 1995, 0.18).
narrative_ontology:measurement(gela_tr_t2010, gelassenheit_separation__consequence_reading, theater_ratio, 2010, 0.2).
narrative_ontology:measurement(gela_tr_t2025, gelassenheit_separation__consequence_reading, theater_ratio, 2025, 0.22).

% Extraction over time
narrative_ontology:measurement(gela_be_t1940, gelassenheit_separation__consequence_reading, base_extractiveness, 1940, 0.28).
narrative_ontology:measurement(gela_be_t1960, gelassenheit_separation__consequence_reading, base_extractiveness, 1960, 0.31).
narrative_ontology:measurement(gela_be_t1980, gelassenheit_separation__consequence_reading, base_extractiveness, 1980, 0.34).
narrative_ontology:measurement(gela_be_t1995, gelassenheit_separation__consequence_reading, base_extractiveness, 1995, 0.36).
narrative_ontology:measurement(gela_be_t2010, gelassenheit_separation__consequence_reading, base_extractiveness, 2010, 0.38).
narrative_ontology:measurement(gela_be_t2025, gelassenheit_separation__consequence_reading, base_extractiveness, 2025, 0.4).

% Suppression requirement over time
narrative_ontology:measurement(gela_su_t1940, gelassenheit_separation__consequence_reading, suppression_requirement, 1940, 0.46).
narrative_ontology:measurement(gela_su_t1960, gelassenheit_separation__consequence_reading, suppression_requirement, 1960, 0.49).
narrative_ontology:measurement(gela_su_t1980, gelassenheit_separation__consequence_reading, suppression_requirement, 1980, 0.52).
narrative_ontology:measurement(gela_su_t1995, gelassenheit_separation__consequence_reading, suppression_requirement, 1995, 0.54).
narrative_ontology:measurement(gela_su_t2010, gelassenheit_separation__consequence_reading, suppression_requirement, 2010, 0.56).
narrative_ontology:measurement(gela_su_t2025, gelassenheit_separation__consequence_reading, suppression_requirement, 2025, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(gelassenheit_separation__consequence_reading, attachment_coordination).
narrative_ontology:affects_constraint(gelassenheit_separation__consequence_reading, gelassenheit_separation__principle_reading).
narrative_ontology:affects_constraint(gelassenheit_separation__consequence_reading, gelassenheit_separation__artifact_reading).

% DUAL FORMULATION NOTE:
% The gelassenheit_separation kernel decomposes into three readings: artifact (separation as visible distinction), consequence (separation as practice preservation), and principle (separation as structural isolation). Each instantiates a different constraint over the same standing arrangement, and their extractiveness differs because each reading counts different costs as extraction. This story is the consequence reading; the siblings are linked as a family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
