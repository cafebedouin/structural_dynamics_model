% ============================================================================
% CONSTRAINT STORY: second_amendment_scope__civic_right_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_second_amendment_scope__civic_right_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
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
 *   constraint_id: second_amendment_scope__civic_right_reading
 *   human_readable: Militia-Conditioned Individual Right to Keep and Bear Arms (Civic Right Reading)
 *   domain: constitutional_law/political_theory/rights_jurisprudence
 *
 * SUMMARY:
 *   This story is one reading of the second_amendment_scope kernel: the
 *   civic-right reading, on which the Second Amendment secures an individual
 *   right to keep and bear arms as an incident of participation in the civic
 *   militia, so that the right is held by those who share in the common
 *   defense and is oriented to that service. The standing arrangement under
 *   contest is the constitutional regime that conditions the right on militia
 *   participation while assigning organizing authority to the states and
 *   arming and disciplining power to Congress. The reading is authored
 *   cleanly and epsilon-invariantly: it is not a hedge between the individual
 *   and collective readings, and the sibling readings are other constraints,
 *   linked through network.affects_constraints, not folded into this one.
 *   Beneficiaries are militia-eligible citizens and state militia
 *   authorities; the payers are the households that supply the service and
 *   the persons excluded from the militia, who lack both the right and the
 *   civic standing it confers.
 *
 * KEY AGENTS:
 *   - KEY AGENTS (by structural relationship):
 *   - - militia_eligible_citizens: Primary beneficiary and bearer (moderate/constrained) â holds the conditioned right, owes the service
 *   - - state_militia_authorities: Agenda setter and beneficiary (institutional/arbitrage) â organizes and commands the militia
 *   - - federal_congress: Agenda setter (institutional/mobile) â arms, disciplines, and statutorily defines the militia
 *   - - militia_service_households: Payer (moderate/constrained) â supplies person and equipment
 *   - - excluded_from_militia_persons: Payer and excluded seat (powerless/trapped) â outside the right and the standing
 *   - - constitutional_law_scholarship: Analytical observer (analytical/analytical) â reconstructs the record all readings litigate
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(second_amendment_scope__civic_right_reading, 0.5).
domain_priors:suppression_score(second_amendment_scope__civic_right_reading, 0.4).
domain_priors:theater_ratio(second_amendment_scope__civic_right_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(second_amendment_scope__civic_right_reading, extractiveness, 0.5).
narrative_ontology:constraint_metric(second_amendment_scope__civic_right_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(second_amendment_scope__civic_right_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(second_amendment_scope__civic_right_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(second_amendment_scope__civic_right_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(second_amendment_scope__civic_right_reading, tangled_rope).
narrative_ontology:human_readable(second_amendment_scope__civic_right_reading, "Militia-Conditioned Individual Right to Keep and Bear Arms (Civic Right Reading)").
narrative_ontology:topic_domain(second_amendment_scope__civic_right_reading, "constitutional_law/political_theory/rights_jurisprudence").

domain_priors:requires_active_enforcement(second_amendment_scope__civic_right_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(second_amendment_scope__civic_right_reading, '48162e0b-9434-42d8-bbfd-30aa8a27dd1b').
narrative_ontology:cs_kernel_codification('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', fixed_text).
narrative_ontology:cs_authority_grounding('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', lineage).
narrative_ontology:cs_interpretation_layer_present('48162e0b-9434-42d8-bbfd-30aa8a27dd1b').
narrative_ontology:cs_reading_relation('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', second_amendment_scope__individual_right_reading, forecloses).
narrative_ontology:cs_reading_relation('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', second_amendment_scope__collective_right_reading, coexists_with).
narrative_ontology:cs_axiom('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', foundational, militia_participation_conditions_the_right).
narrative_ontology:cs_axiom_status(militia_participation_conditions_the_right, holdable).
narrative_ontology:cs_axiom_grounding('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', militia_participation_conditions_the_right, conventional).
narrative_ontology:cs_axiom('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', foundational, arms_bearing_is_a_duty_of_civic_membership).
narrative_ontology:cs_axiom_status(arms_bearing_is_a_duty_of_civic_membership, holdable).
narrative_ontology:cs_axiom_grounding('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', arms_bearing_is_a_duty_of_civic_membership, deontological).
narrative_ontology:cs_axiom('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', secondary, universal_militia_obligation).
narrative_ontology:cs_axiom_status(universal_militia_obligation, overridden).
narrative_ontology:cs_axiom_grounding('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', universal_militia_obligation, conventional).
narrative_ontology:cs_reference_frame('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', republican_militia_citizenship).
narrative_ontology:cs_drift_state('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', contemporary_doctrinal_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('48162e0b-9434-42d8-bbfd-30aa8a27dd1b', '').
narrative_ontology:cs_kernel_id(second_amendment_scope__civic_right_reading, second_amendment_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(second_amendment_scope__civic_right_reading, militia_eligible_citizens).
narrative_ontology:constraint_beneficiary(second_amendment_scope__civic_right_reading, state_militia_authorities).
narrative_ontology:constraint_victim(second_amendment_scope__civic_right_reading, militia_service_households).
narrative_ontology:constraint_victim(second_amendment_scope__civic_right_reading, excluded_from_militia_persons).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(second_amendment_scope__civic_right_reading, militia_eligible_citizens).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adults inside the statutory militia class hold the right the amendment secures and owe the service it presupposes: equip, muster when called, and in the modern arrangement enlist in or be mobilized through the National Guard. The right and the duty arrive together; a person can leave the duty by age, exemption, or discharge, but cannot leave the right's condition behind while remaining in the class that the condition defines.
narrative_ontology:constraint_stakeholder(second_amendment_scope__civic_right_reading, militia_eligible_citizens, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_scope__civic_right_reading, militia_eligible_citizens, payer).

% Governors and adjutants general appoint officers, train and discipline the organized militia, and command the National Guard when it is not federalized. They collect the local political benefit of a funded, federally equipped force while the constitutional text assigns them the organizing role. Their exit is arbitrage: they can shift between reliance on federal funding, state defense forces, and the constitutional militia claim itself.
narrative_ontology:constraint_stakeholder(second_amendment_scope__civic_right_reading, state_militia_authorities, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_scope__civic_right_reading, state_militia_authorities, beneficiary).

% Organizes, arms, and disciplines the militia, funds the National Guard, and defines by statute who the militia is (organized and unorganized components). It can move the boundary between those components without amending anything, which is why the operative meaning of 'militia' is now largely a statutory rather than a constitutional question. Congress is also bound by the amendment it administers.
narrative_ontology:constraint_stakeholder(second_amendment_scope__civic_right_reading, federal_congress, agenda_setter,
    institutional, generational, mobile, national).

% Households that supply the person and the equipment bear the material cost: historically self-arming and mustering at their own expense, now deployment time, family separation, and civilian job loss during mobilizations. The readiness they help produce is collected by state and federal authorities; their exit is constrained by enlistment contract and by the obligation the constitutional structure presupposes.
narrative_ontology:constraint_stakeholder(second_amendment_scope__civic_right_reading, militia_service_households, payer,
    moderate, biographical, constrained, regional).

% People outside militia eligibility: historically women, enslaved and free Black men, non-citizens, the young, the aged, the disabled, and persons with disqualifying convictions. They do not hold the conditioned right and do not share the civic standing militia membership confers, while they live under the same common-defense burdens and the same armed-population risks. Exit runs only through acquiring the status, which is precisely what the membership rule withholds.
narrative_ontology:constraint_stakeholder(second_amendment_scope__civic_right_reading, excluded_from_militia_persons, payer,
    powerless, generational, trapped, national).
narrative_ontology:stakeholder_secondary_role(second_amendment_scope__civic_right_reading, excluded_from_militia_persons, excluded).

% Reconstructs the founding-era militia record, compares the three readings of the provision, and supplies the historical evidence that every party litigates over. It neither pays the levy nor collects the standing; its position is analytical, though the readings' fortunes shape its professional stakes.
narrative_ontology:constraint_stakeholder(second_amendment_scope__civic_right_reading, constitutional_law_scholarship, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(second_amendment_scope__civic_right_reading, diffuse).
narrative_ontology:fixing_cost_class(second_amendment_scope__civic_right_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes the armed capacity of the people for common defense under disciplined state authority, distributing military capability across the citizenry rather than concentrating it in a standing army, and settles by law who belongs to the body that bears arms.
% TRANSFER_FUNCTION: Moves military labor, equipment cost, and physical risk from households into a common-defense capability administered by state and federal authorities; moves political standing (the rights of armed citizenship) to those inside militia eligibility and withholds it from those outside; and moves regulatory authority over arms from individuals to legislatures and courts.
% ABSENT_VOICES: Those excluded from militia eligibility have no seat where 'the militia' is defined, though the exclusion is what makes the beneficiary class a class; persons who bear the risks of an armed population without militia standing would also object that the civic framing converts their safety into a duty they never undertook. The absence is structural rather than accidental, because the membership boundary is the very thing being adjudicated.
% DISAPPEARANCE_RATIONALE: If the conditioned-right arrangement vanished overnight, the statutory militia, the National Guard's dual state-federal status, the state defense forces, and the historical-tradition argument that now dominates Second Amendment litigation would reorganize around a different premise: states would lose their constitutional organizing role and the armed citizenry would become either a private liberty or a state prerogative. Nothing about common defense would disappear, but every institution currently built on the militia clauses would have to be rebuilt on another foundation.
% FOUNDING_PROBLEM: How a republic could provide for common defense without a standing army capable of subverting self-government: arm and organize the body of the people, tie the right to arms to the duty of service, and leave the states the means to discipline it.
% FOUNDING_PROBLEM_CORROBORATION: The militia purpose itself is corroborated outside the benefiting parties by the state ratifying conventions' militia proposals, by the Supreme Court's historical exposition in Miller and Heller, and by independent constitutional scholarship. Whether the founding problem is still live is what is contested: the professional military and the Guard attest it is solved, defenders of the civic reading attest it survives in the anti-standing-army structure, and no source outside the beneficiary set treats universal militia obligation as operative today.
narrative_ontology:disappearance_verdict(second_amendment_scope__civic_right_reading, world_rearranges).
narrative_ontology:founding_problem_status(second_amendment_scope__civic_right_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(second_amendment_scope__civic_right_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(second_amendment_scope__civic_right_reading, 'none', 1).
narrative_ontology:epsilon_provenance(second_amendment_scope__civic_right_reading, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(second_amendment_scope__civic_right_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(second_amendment_scope__civic_right_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(second_amendment_scope__civic_right_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.50): the arrangement takes real service and equipment from households and withholds civic standing from those outside eligibility, but it returns a common-defense good and a protected status to those inside. Suppression is lower (0.40) than extraction because the coercive machinery that once enforced universal obligation has atrophied; what remains is statutory classification and regulatory litigation rather than mustering and fines. Theater is substantial (0.45) because the constitutional paradigm ('the well-regulated militia') now describes a paper institution alongside a professional reserve, so a growing share of militia rhetoric defends a structure whose operative function has moved elsewhere. Accessibility collapse (0.50) and resistance (0.55) are moderate: two rival readings remain fully live and the provision is among the most contested in the Constitution. The measurement series run on one shared time grid (1791, 1868, 1903, 1939, 2008, 2024) so every metric is authored at every examined point; extractiveness peaks after Reconstruction, when exclusion was most heavily enforced, then declines as obligation atrophies and the armed right expands.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural rather than attitudinal. From the militia-eligible citizen's seat the arrangement is a bargain: duty exchanged for standing. From the household's seat it is a levy: the state collects readiness and returns a promise. From the excluded person's seat it is a wall: the same common-defense burden without the right or the standing. From the state authority's seat it is a constitutional endowment of command. The same text therefore reads as coordination for the agenda setter, as a mixed burden for the included, and as extraction for the excluded; the engine derives each seat's directionality from the authored beneficiary/victim data and exit options rather than from any single perspective being privileged.
 *
 * DIRECTIONALITY LOGIC:
 *   Militia-eligible citizens are declared beneficiaries with constrained exit: the right is theirs and the duty is not escapable, which places them nearer the symmetric middle than a pure beneficiary. State militia authorities are beneficiaries with arbitrage-grade exit between federal funding and state structures, so they sit closest to the beneficiary end. Militia service households are declared victims on the strength of the material levy they bear under constrained exit; excluded persons are declared victims with trapped exit, which pushes them toward the full-target end. Federal Congress is an agenda setter that is also bound by the constraint, so its directionality is left to the structural derivation rather than overridden; the scholarship seat is analytical and carries no directional weight.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the militia-conditioned right is coordination (a defense good with civic participation) or extraction (a levy on households and an exclusion of persons dressed as civic virtue). Authoring it as tangled rope rather than rope forces both facts into the record: there is a real coordination function, and someone pays through the same structure. Authoring it as tangled rope rather than snare forces the other fact: the arrangement does return standing and protection to those inside, and the excluded are excluded by a membership rule rather than simply robbed. The theater ratio is where mandatrophy would show: if the militia paradigm is purely performative, the coordination half is dead and the constraint is a piton at the agenda-setter's seat and a snare at the excluded seat. That is left to the omegas rather than settled by the claim. gain_flow is authored diffuse because the labor and equipment extracted are consumed in a common-defense good and the civic standing withheld from the excluded accrues to a class rather than to any organizational seat as revenue; fixing_cost is prohibitive because alteration requires constitutional amendment or the accumulation of doctrinal settlement across two centuries of statutes.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (civic_right_reading) of kernel second_amendment_scope; where exactly does the disagreement with the sibling readings sit?',
    'Compare the readings'' premises: individual_right_reading denies that militia participation conditions the right; collective_right_reading denies that any individual right is secured. If the disagreement is located at the conditioning premise, the civic reading is distinct; if it collapses into either sibling''s premise, it is not.',
    'If the conditioning is not load-bearing, this reading reduces to the individual reading with militia dicta or to the collective reading with individual rhetoric, and its extractiveness should be reauthored on the sibling''s referent.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Kernel-committer: this story is the civic_right_reading of second_amendment_scope; siblings are individual_right_reading and collective_right_reading.').

omega_variable(
    conditioning_vs_purpose,
    'Does militia participation operate as an eligibility precondition on the right, or only as the amendment''s announced purpose informing regulation?',
    'Close reading of the prefatory clause against founding-era militia statutes and the ratifying conventions'' proposed amendments; check whether persons outside the militia were understood to hold the right.',
    'As a precondition, excluded persons stand outside the right and the constraint is strongly gated; as purpose only, the reading converges toward the individual reading with a regulatory tilt, lowering its distinct extraction profile.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(conditioning_vs_purpose, conceptual, 'Whether ''conditioned on'' means eligibility gate or regulatory purpose.').

omega_variable(
    militia_burden_balance,
    'Are militia-eligible citizens net beneficiaries of the arrangement or net bearers of it?',
    'Account equipment, mustering, deployment risk, and discipline against armed self-defense, political standing, and protection from a standing army; compare across eras, since the balance shifted when universal obligation ended.',
    'If net bearers, the beneficiary set contracts toward state authorities and the constraint moves toward extraction; if net beneficiaries, the tangled-rope reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(militia_burden_balance, empirical, 'Whether the conditioned right is a net benefit or a net burden to those who hold it.').

omega_variable(
    exclusion_structural_weight,
    'Is the exclusion of women, non-citizens, and disqualified persons a live structural feature of the constraint or a superseded historical remnant?',
    'Compare the militia''s current statutory definition with the exclusion''s practical effect on who holds the right today, and whether excluded persons still bear the same common-defense burdens.',
    'If superseded, the victim set shrinks and suppression should be lowered; if live, the exclusion remains the mechanism that makes the beneficiary class a class.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exclusion_structural_weight, empirical, 'Whether militia exclusion still structures the right''s distribution.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(second_amendment_scope__civic_right_reading, 1791, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(seco_tr_t1791, second_amendment_scope__civic_right_reading, theater_ratio, 1791, 0.2).
narrative_ontology:measurement_basis(seco_tr_t1791, observed).
narrative_ontology:measurement(seco_tr_t1868, second_amendment_scope__civic_right_reading, theater_ratio, 1868, 0.28).
narrative_ontology:measurement_basis(seco_tr_t1868, observed).
narrative_ontology:measurement(seco_tr_t1903, second_amendment_scope__civic_right_reading, theater_ratio, 1903, 0.34).
narrative_ontology:measurement_basis(seco_tr_t1903, observed).
narrative_ontology:measurement(seco_tr_t1939, second_amendment_scope__civic_right_reading, theater_ratio, 1939, 0.4).
narrative_ontology:measurement_basis(seco_tr_t1939, observed).
narrative_ontology:measurement(seco_tr_t2008, second_amendment_scope__civic_right_reading, theater_ratio, 2008, 0.44).
narrative_ontology:measurement_basis(seco_tr_t2008, observed).
narrative_ontology:measurement(seco_tr_t2024, second_amendment_scope__civic_right_reading, theater_ratio, 2024, 0.45).
narrative_ontology:measurement_basis(seco_tr_t2024, observed).

% Extraction over time
narrative_ontology:measurement(seco_be_t1791, second_amendment_scope__civic_right_reading, base_extractiveness, 1791, 0.55).
narrative_ontology:measurement_basis(seco_be_t1791, observed).
narrative_ontology:measurement(seco_be_t1868, second_amendment_scope__civic_right_reading, base_extractiveness, 1868, 0.58).
narrative_ontology:measurement_basis(seco_be_t1868, observed).
narrative_ontology:measurement(seco_be_t1903, second_amendment_scope__civic_right_reading, base_extractiveness, 1903, 0.52).
narrative_ontology:measurement_basis(seco_be_t1903, observed).
narrative_ontology:measurement(seco_be_t1939, second_amendment_scope__civic_right_reading, base_extractiveness, 1939, 0.46).
narrative_ontology:measurement_basis(seco_be_t1939, observed).
narrative_ontology:measurement(seco_be_t2008, second_amendment_scope__civic_right_reading, base_extractiveness, 2008, 0.48).
narrative_ontology:measurement_basis(seco_be_t2008, observed).
narrative_ontology:measurement(seco_be_t2024, second_amendment_scope__civic_right_reading, base_extractiveness, 2024, 0.5).
narrative_ontology:measurement_basis(seco_be_t2024, observed).

% Suppression requirement over time
narrative_ontology:measurement(seco_su_t1791, second_amendment_scope__civic_right_reading, suppression_requirement, 1791, 0.5).
narrative_ontology:measurement_basis(seco_su_t1791, observed).
narrative_ontology:measurement(seco_su_t1868, second_amendment_scope__civic_right_reading, suppression_requirement, 1868, 0.55).
narrative_ontology:measurement_basis(seco_su_t1868, observed).
narrative_ontology:measurement(seco_su_t1903, second_amendment_scope__civic_right_reading, suppression_requirement, 1903, 0.45).
narrative_ontology:measurement_basis(seco_su_t1903, observed).
narrative_ontology:measurement(seco_su_t1939, second_amendment_scope__civic_right_reading, suppression_requirement, 1939, 0.4).
narrative_ontology:measurement_basis(seco_su_t1939, observed).
narrative_ontology:measurement(seco_su_t2008, second_amendment_scope__civic_right_reading, suppression_requirement, 2008, 0.36).
narrative_ontology:measurement_basis(seco_su_t2008, observed).
narrative_ontology:measurement(seco_su_t2024, second_amendment_scope__civic_right_reading, suppression_requirement, 2024, 0.4).
narrative_ontology:measurement_basis(seco_su_t2024, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(second_amendment_scope__civic_right_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(second_amendment_scope__civic_right_reading, second_amendment_scope__individual_right_reading).
narrative_ontology:affects_constraint(second_amendment_scope__civic_right_reading, second_amendment_scope__collective_right_reading).

% DUAL FORMULATION NOTE:
% The second_amendment_scope kernel decomposes into three readings that share one text and one founding-era militia record but differ in structure: civic_right_reading (individual right conditioned on militia participation), individual_right_reading (individual right unconnected to militia service), collective_right_reading (state militia authority, no individual ownership right). The civic reading supplies the militia-centric historical evidence both siblings rely on while competing with both for supporters, so the influence edges run in both directions in practice; this story declares its outgoing edges only.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
