% ============================================================================
% CONSTRAINT STORY: qwerty_persistence_inevitability__path_dependency_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qwerty_persistence_inevitability__path_dependency_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    domain_priors:emerges_naturally/1,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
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
 *   constraint_id: qwerty_persistence_inevitability__path_dependency_reading
 *   human_readable: QWERTY Standard Persistence (Path-Dependency Reading)
 *   domain: technology history / political economy / institutional analysis
 *
 * SUMMARY:
 *   QWERTY is the de facto Latin-script keyboard standard, adopted in the
 *   1870s and still dominant across typewriters, computers, and touchscreens.
 *   This story is one reading of the qwerty_persistence_inevitability kernel:
 *   the path-dependency reading. It holds that persistence is the product of
 *   historical accident plus increasing returns (touch-typing investment,
 *   complementary hardware, network effects), not manufacturer strategy. Its
 *   structural delta is explicit: no victim set (the efficiency loss, if any,
 *   is a diffuse externality), no beneficiary extraction (manufacturers
 *   respond to demand), and a mountain claim (technological inevitability
 *   given initial conditions). The metrics describe actual operation rather
 *   than the claim: extractiveness 0.12, suppression 0.06, theater 0.18,
 *   accessibility collapse 0.65, resistance 0.20. The layout's origin story
 *   is contested in the popular literature (the 'designed to slow typists'
 *   myth) and in economic history (David versus Liebowitz and Margolis); this
 *   reading is one disciplined account of the persistence, not a verdict on
 *   the whole debate.
 *
 * KEY AGENTS:
 *   - keyboard_manufacturers: institutional agenda-setter; produce hardware and follow the installed base (mobile exit, global scope)
 *   - qwerty_typists: moderate users; receive coordination and bear diffuse retraining and compatibility costs (constrained exit, biographical horizon)
 *   - alternative_layout_advocates: moderate excluded designers; promote alternatives with no standard-setting venue (constrained exit, global scope)
 *   - economic_historians: analytical observers; dispute the causal and efficiency record (analytical exit, civilizational horizon)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qwerty_persistence_inevitability__path_dependency_reading, 0.12).
domain_priors:suppression_score(qwerty_persistence_inevitability__path_dependency_reading, 0.06).
domain_priors:theater_ratio(qwerty_persistence_inevitability__path_dependency_reading, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__path_dependency_reading, extractiveness, 0.12).
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__path_dependency_reading, suppression_requirement, 0.06).
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__path_dependency_reading, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__path_dependency_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(qwerty_persistence_inevitability__path_dependency_reading, resistance, 0.2).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qwerty_persistence_inevitability__path_dependency_reading, mountain).
narrative_ontology:human_readable(qwerty_persistence_inevitability__path_dependency_reading, "QWERTY Standard Persistence (Path-Dependency Reading)").
narrative_ontology:topic_domain(qwerty_persistence_inevitability__path_dependency_reading, "technology history / political economy / institutional analysis").

domain_priors:emerges_naturally(qwerty_persistence_inevitability__path_dependency_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qwerty_persistence_inevitability__path_dependency_reading, '645a7b35-bf41-48d4-8d67-fa7959bbf288').
narrative_ontology:cs_kernel_codification('645a7b35-bf41-48d4-8d67-fa7959bbf288', implicit).
narrative_ontology:cs_authority_grounding('645a7b35-bf41-48d4-8d67-fa7959bbf288', distributed).
narrative_ontology:cs_reading_relation('645a7b35-bf41-48d4-8d67-fa7959bbf288', qwerty_persistence_inevitability__strategic_lock_in_reading, coexists_with).
narrative_ontology:cs_axiom('645a7b35-bf41-48d4-8d67-fa7959bbf288', foundational, qwerty_persistence_is_accident_driven).
narrative_ontology:cs_axiom_status(qwerty_persistence_is_accident_driven, holdable).
narrative_ontology:cs_axiom_grounding('645a7b35-bf41-48d4-8d67-fa7959bbf288', qwerty_persistence_is_accident_driven, empirically_contingent).
narrative_ontology:cs_axiom('645a7b35-bf41-48d4-8d67-fa7959bbf288', foundational, no_identifiable_strategic_rent_capture).
narrative_ontology:cs_axiom_status(no_identifiable_strategic_rent_capture, holdable).
narrative_ontology:cs_axiom_grounding('645a7b35-bf41-48d4-8d67-fa7959bbf288', no_identifiable_strategic_rent_capture, empirically_contingent).
narrative_ontology:cs_axiom('645a7b35-bf41-48d4-8d67-fa7959bbf288', secondary, qwerty_imposes_net_efficiency_loss).
narrative_ontology:cs_axiom_status(qwerty_imposes_net_efficiency_loss, overridden).
narrative_ontology:cs_axiom_grounding('645a7b35-bf41-48d4-8d67-fa7959bbf288', qwerty_imposes_net_efficiency_loss, empirically_contingent).
narrative_ontology:cs_reference_frame('645a7b35-bf41-48d4-8d67-fa7959bbf288', self_reinforcing_standard_equilibrium).
narrative_ontology:cs_drift_state('645a7b35-bf41-48d4-8d67-fa7959bbf288', contemporary_reassessment, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('645a7b35-bf41-48d4-8d67-fa7959bbf288', '').
narrative_ontology:cs_kernel_id(qwerty_persistence_inevitability__path_dependency_reading, qwerty_persistence_inevitability).

% --- Structural relationships ---
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(qwerty_persistence_inevitability__path_dependency_reading, qwerty_typists).
narrative_ontology:constraint_victim(qwerty_persistence_inevitability__path_dependency_reading, qwerty_typists).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Firms that build and sell keyboards and typewriters around the installed QWERTY layout. They follow consumer demand and the touch-typing training market; no single firm can profitably introduce a different layout because complementary skills and hardware are specific to QWERTY. Their returns come from ordinary competition in office equipment.
narrative_ontology:constraint_stakeholder(qwerty_persistence_inevitability__path_dependency_reading, keyboard_manufacturers, agenda_setter,
    institutional, generational, mobile, global).

% People who learn QWERTY as the default and invest in touch-typing skill that does not transfer cleanly to alternative layouts. They receive the benefit of a universal interface and carry a diffuse, small efficiency cost. Switching is possible but requires retraining and gives up compatibility, so exit is constrained rather than blocked.
narrative_ontology:constraint_stakeholder(qwerty_persistence_inevitability__path_dependency_reading, qwerty_typists, beneficiary,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(qwerty_persistence_inevitability__path_dependency_reading, qwerty_typists, payer).

% Designers and promoters of alternative layouts that perform comparably or better in controlled studies. There is no standard-setting body to petition: the installed base, training market, and hardware ecosystem do not respond to their evidence. If admitted to a decision, they would argue for layout-neutral training and open remapping.
narrative_ontology:constraint_stakeholder(qwerty_persistence_inevitability__path_dependency_reading, alternative_layout_advocates, excluded,
    moderate, biographical, constrained, global).

% Scholars who reconstruct the causal record of QWERTY's adoption and persistence. They dispute whether the outcome was inefficient lock-in or market-tested selection with negligible inefficiency. They neither collect from nor pay for the standard.
narrative_ontology:constraint_stakeholder(qwerty_persistence_inevitability__path_dependency_reading, economic_historians, observer,
    analytical, civilizational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(qwerty_persistence_inevitability__path_dependency_reading, diffuse).
narrative_ontology:fixing_cost_class(qwerty_persistence_inevitability__path_dependency_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one interoperable text-entry standard so typists, hardware makers, and training institutions can coordinate without per-pair negotiation; touch-typing skill and keyboard hardware are complementary and mutually reinforcing.
% TRANSFER_FUNCTION: Moves typing effort and training investment into a common standard. The diffuse efficiency cost falls on typists generally; manufacturers and training providers earn ordinary competitive returns from serving the installed base. No concentrated stream of value is transferred to a strategic capturer.
% ABSENT_VOICES: Alternative-layout designers and ergonomists have no standard-setting venue to enter; they would argue for layout-neutral training and open remapping. Their absence is produced by the decentralized structure of the standard, not by an enforcement apparatus.
% DISAPPEARANCE_RATIONALE: Touch-typing curricula, keyboard hardware, and muscle memory are QWERTY-specific. If the standard vanished overnight, training, manufacturing, and workflow would reorganize around another layout at real transition cost; because the net efficiency difference is small, the post-transition world would not be dramatically better.
% FOUNDING_PROBLEM: The typewriter needed a mechanical key arrangement that avoided typebar jams and supported a workable typing rhythm; the office later needed one interoperable layout for touch-typing training and mass-produced keyboards.
% FOUNDING_PROBLEM_CORROBORATION: Keyboard manufacturers and typing-training institutions attest that the interoperability problem remains live. Economic historians and ergonomists attest that the original mechanical-jam problem is dead and that the efficiency rationale is weak. No corroboration comes from a beneficiary set, because this reading identifies none.
narrative_ontology:disappearance_verdict(qwerty_persistence_inevitability__path_dependency_reading, world_rearranges).
narrative_ontology:founding_problem_status(qwerty_persistence_inevitability__path_dependency_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qwerty_persistence_inevitability__path_dependency_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qwerty_persistence_inevitability__path_dependency_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qwerty_persistence_inevitability__path_dependency_reading, 0.12, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qwerty_persistence_inevitability__path_dependency_reading_tests).

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(qwerty_persistence_inevitability__path_dependency_reading, ExtMetricName, E),
    domain_priors:suppression_score(qwerty_persistence_inevitability__path_dependency_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(qwerty_persistence_inevitability__path_dependency_reading),
    narrative_ontology:constraint_metric(qwerty_persistence_inevitability__path_dependency_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(qwerty_persistence_inevitability__path_dependency_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(qwerty_persistence_inevitability__path_dependency_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.12 because the only cost QWERTY imposes is a diffuse efficiency and retraining burden; no rent stream is identifiable. Suppression is 0.06: there is no coercion, no gatekeeping authority, and alternative layouts can be installed or learned. Theater is 0.18: the standard's defense is mostly ordinary use, with a smaller performative layer (the 'scientific design' story, the contested Dvorak Navy study). Accessibility collapse is 0.65 rather than the ~0.85 of a natural law because alternatives exist and are used by a minority, but network effects, training investment, and hardware complementarity make switching costly. Resistance is 0.20 from ergonomics and alternative-layout communities. The mountain claim is the reading's hypothesis: given initial conditions, the lock-in is a fixed point no single actor can escape. The measurement grid is shared by both tracked metrics at 0/30/60/90/120/150; suppression_requirement is not tracked because there is no enforcement-capacity change to trace. The receipt surface is diffuse/prohibitive: no seat captures the gain, and fixing is not worth the coordination cost. That receipt is the honest path-dependency profile; whether it makes the constraint a mountain or a piton is the mountain_vs_inertial_convention omega.
 *
 * PERSPECTIVAL GAP:
 *   Manufacturers sit in the agenda-setter seat but experience the standard as a market constraint they cannot unilaterally change; typists sit closest to a payer seat, bearing diffuse costs while receiving coordination; alternative-layout advocates are excluded and experience the same structure as an unaccountable gate; historians are analytical and see the causal dispute whole. The engine computes per-seat types from power and exit, so the manufacturer's institutional/mobile seat and the typist's moderate/constrained seat should diverge even though the reading assigns no beneficiary-victim extraction.
 *
 * DIRECTIONALITY LOGIC:
 *   Typists are near symmetric (coordination benefit plus diffuse cost, d around 0.5). Manufacturers sit nearer the beneficiary end only in the harmless sense that they sell compatible goods; because they cannot capture the standard, d should be around 0.2 to 0.3 rather than 0.0. Alternative-layout advocates are excluded and bear the standard's indifference, d around 0.6 to 0.7. Historians are analytical with no d assignment. No directionality override is authored: the beneficiary and victim arrays are deliberately empty for this reading, so the derivation has no structural data to correct.
 *
 * MANDATROPHY ANALYSIS:
 *   The path-dependency reading is the anti-mandatrophy reading: the standard is not a defunct mandate kept alive by a beneficiary, nor a theatrical compliance regime. It is a live coordination equilibrium with diffuse costs. If the strategic-lock-in reading were correct, we would expect a concentrated beneficiary set, active enforcement, and a higher theater ratio; the record shows ordinary competitive returns and no enforcement apparatus. The R5 status is contested because the original typebar-jam problem is dead while the interoperability problem is live. The classification should therefore not collapse into snare or tangled rope on inefficiency alone: inefficiency without a capturer is not extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'This story is the path-dependency reading of the qwerty_persistence_inevitability kernel; the sibling strategic_lock_in_reading reads the same persistence as manufacturer-engineered. Where is the disagreement located?',
    'Archival study of Remington''s training-school partnerships, standardization agreements, and patent pooling, plus comparison of manufacturer margins under QWERTY and alternative layouts.',
    'If strategic action created the complementarities, the sibling reading is supported and this constraint would carry a beneficiary set with active enforcement (tangled_rope or snare); if the complementarities emerged from decentralized adoption, the path-dependency reading stands and the constraint remains a no-capturer mountain or coordination standard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Kernel-level causal attribution between the path-dependency and strategic-lock-in readings.').

omega_variable(
    efficiency_loss_magnitude,
    'How large is the net efficiency loss from QWERTY relative to alternative layouts?',
    'Controlled typing-speed and error studies with adequate training on each layout; ergonomic injury data; meta-analysis of Dvorak, Colemak, and QWERTY comparisons.',
    'If negligible, the diffuse-externality claim weakens and the constraint is nearly pure coordination; if substantial, the cost is real though unclaimed and the reading''s no-victim claim needs qualification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(efficiency_loss_magnitude, empirical, 'Magnitude of the diffuse efficiency cost borne by typists.').

omega_variable(
    strategic_beneficiary_absence,
    'Did any party capture a strategic rent from QWERTY''s persistence (manufacturers, touch-typing schools, office-equipment cartels)?',
    'Archival accounting of typewriter and keyboard manufacturers'' margins; evidence of training-school ownership; comparison with margins under alternative standards.',
    'If a concentrated capturer exists, the strategic_lock_in_reading is supported and this reading''s no-beneficiary premise fails; if returns were competitive, the path-dependency reading holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(strategic_beneficiary_absence, empirical, 'Whether any seat captured the standard''s persistence.').

omega_variable(
    mountain_vs_inertial_convention,
    'Is QWERTY''s persistence a mountain-like inevitability given initial conditions, or an inertial convention better modeled as rope or piton?',
    'Test whether a single actor (a manufacturer or standards body) could change the standard at acceptable cost; compare with standards that switched, such as metric conversion and the AZERTY/QWERTZ divergence.',
    'If no actor can change it, the mountain claim is defensible; if it is merely inertial, the engine will compute rope or piton and the mountain claim is a false summit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(mountain_vs_inertial_convention, conceptual, 'Naturalness and inevitability of the QWERTY lock-in.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qwerty_persistence_inevitability__path_dependency_reading, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qwer_tr_t0, qwerty_persistence_inevitability__path_dependency_reading, theater_ratio, 0, 0.04).
narrative_ontology:measurement(qwer_tr_t30, qwerty_persistence_inevitability__path_dependency_reading, theater_ratio, 30, 0.07).
narrative_ontology:measurement(qwer_tr_t60, qwerty_persistence_inevitability__path_dependency_reading, theater_ratio, 60, 0.11).
narrative_ontology:measurement(qwer_tr_t90, qwerty_persistence_inevitability__path_dependency_reading, theater_ratio, 90, 0.14).
narrative_ontology:measurement(qwer_tr_t120, qwerty_persistence_inevitability__path_dependency_reading, theater_ratio, 120, 0.17).
narrative_ontology:measurement(qwer_tr_t150, qwerty_persistence_inevitability__path_dependency_reading, theater_ratio, 150, 0.18).

% Extraction over time
narrative_ontology:measurement(qwer_be_t0, qwerty_persistence_inevitability__path_dependency_reading, base_extractiveness, 0, 0.02).
narrative_ontology:measurement(qwer_be_t30, qwerty_persistence_inevitability__path_dependency_reading, base_extractiveness, 30, 0.04).
narrative_ontology:measurement(qwer_be_t60, qwerty_persistence_inevitability__path_dependency_reading, base_extractiveness, 60, 0.07).
narrative_ontology:measurement(qwer_be_t90, qwerty_persistence_inevitability__path_dependency_reading, base_extractiveness, 90, 0.09).
narrative_ontology:measurement(qwer_be_t120, qwerty_persistence_inevitability__path_dependency_reading, base_extractiveness, 120, 0.11).
narrative_ontology:measurement(qwer_be_t150, qwerty_persistence_inevitability__path_dependency_reading, base_extractiveness, 150, 0.12).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(qwerty_persistence_inevitability__path_dependency_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qwerty_persistence_inevitability__path_dependency_reading, information_standard).
narrative_ontology:affects_constraint(qwerty_persistence_inevitability__path_dependency_reading, qwerty_persistence_inevitability__strategic_lock_in_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the QWERTY persistence kernel: this path-dependency reading (accident plus increasing returns, no strategic beneficiary) and the strategic-lock-in reading (manufacturer-engineered standardization) are structurally distinct claims with different extractiveness and beneficiary/victim structures; they are linked as sibling readings rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
