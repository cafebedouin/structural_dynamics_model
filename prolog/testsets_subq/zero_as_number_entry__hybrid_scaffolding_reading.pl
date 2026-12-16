% ============================================================================
% CONSTRAINT STORY: zero_as_number_entry__hybrid_scaffolding_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_zero_as_number_entry__hybrid_scaffolding_reading, []).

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
    narrative_ontology:constraint_vindicates/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: zero_as_number_entry__hybrid_scaffolding_reading
 *   human_readable: Zero as Number: Scaffolding-Gated Entry (Hybrid Reading)
 *   domain: history_of_mathematics/philosophy_of_mathematics/conceptual_history
 *
 * SUMMARY:
 *   This file is one reading of the zero_as_number_entry kernel. On the
 *   hybrid scaffolding reading, zero-as-number is not invented by any single
 *   tradition: the empty place of positional notation already contains the
 *   structure, and what varies between traditions is whether the surrounding
 *   conceptual vocabulary lets that structure be thought of as a number.
 *   Indian philosophical traditions, with a category for the void and an
 *   algebraic practice, supplied the scaffolding first; Greek magnitude
 *   arithmetic, whose ontology admits only positive magnitudes, bore the
 *   cost; and later contact in the Islamic and Latin chains did not deposit a
 *   foreign concept so much as make a latent structure recognizable. The
 *   constraint is claimed as a coordination arrangement over shared
 *   conceptual vocabulary, with a modest asymmetric cost carried by the
 *   tradition whose framework could not accommodate the empty place.
 *
 * KEY AGENTS:
 *   - hindu_algebraic_tradition: primary beneficiary (organized/mobile) â supplies the scaffolding and gains a general arithmetic
 *   - greek_magnitude_arithmetic: primary payer (organized/identity_locked) â bears the cost of framework revision
 *   - islamic_algebraic_transmitters: secondary beneficiary (organized/constrained) â carries the rules westward while hedging their status
 *   - medieval_latin_computists: dual-positioned (moderate/constrained) â gains the tool, bears the prohibition risk
 *   - florentine_bankers_guild: agenda setter (organized/arbitrage) â administers the rules of legitimate numeration
 *   - modern_historians_of_mathematics: analytical observer (analytical/analytical) â reconstructs the record and holds the competing readings
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(zero_as_number_entry__hybrid_scaffolding_reading, 0.35).
domain_priors:suppression_score(zero_as_number_entry__hybrid_scaffolding_reading, 0.22).
domain_priors:theater_ratio(zero_as_number_entry__hybrid_scaffolding_reading, 0.15).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(zero_as_number_entry__hybrid_scaffolding_reading, extractiveness, 0.35).
narrative_ontology:constraint_metric(zero_as_number_entry__hybrid_scaffolding_reading, suppression_requirement, 0.22).
narrative_ontology:constraint_metric(zero_as_number_entry__hybrid_scaffolding_reading, theater_ratio, 0.15).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(zero_as_number_entry__hybrid_scaffolding_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(zero_as_number_entry__hybrid_scaffolding_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(zero_as_number_entry__hybrid_scaffolding_reading, rope).
narrative_ontology:human_readable(zero_as_number_entry__hybrid_scaffolding_reading, "Zero as Number: Scaffolding-Gated Entry (Hybrid Reading)").
narrative_ontology:topic_domain(zero_as_number_entry__hybrid_scaffolding_reading, "history_of_mathematics/philosophy_of_mathematics/conceptual_history").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(zero_as_number_entry__hybrid_scaffolding_reading, 'a4c72318-2442-473a-acdc-ede4dd1bcbc6').
narrative_ontology:cs_kernel_codification('a4c72318-2442-473a-acdc-ede4dd1bcbc6', distributed).
narrative_ontology:cs_authority_grounding('a4c72318-2442-473a-acdc-ede4dd1bcbc6', expertise).
narrative_ontology:cs_interpretation_layer_present('a4c72318-2442-473a-acdc-ede4dd1bcbc6').
narrative_ontology:cs_reading_relation('a4c72318-2442-473a-acdc-ede4dd1bcbc6', zero_as_number_entry__contingent_thinkability_reading, influences).
narrative_ontology:cs_reading_relation('a4c72318-2442-473a-acdc-ede4dd1bcbc6', zero_as_number_entry__universal_discovery_reading, coexists_with).
narrative_ontology:cs_axiom('a4c72318-2442-473a-acdc-ede4dd1bcbc6', foundational, operational_thinkability_requires_conceptual_scaffolding).
narrative_ontology:cs_axiom_status(operational_thinkability_requires_conceptual_scaffolding, holdable).
narrative_ontology:cs_axiom_grounding('a4c72318-2442-473a-acdc-ede4dd1bcbc6', operational_thinkability_requires_conceptual_scaffolding, empirically_contingent).
narrative_ontology:cs_axiom('a4c72318-2442-473a-acdc-ede4dd1bcbc6', foundational, transmission_triggers_recognition_of_latent_structure).
narrative_ontology:cs_axiom_status(transmission_triggers_recognition_of_latent_structure, holdable).
narrative_ontology:cs_axiom_grounding('a4c72318-2442-473a-acdc-ede4dd1bcbc6', transmission_triggers_recognition_of_latent_structure, empirically_contingent).
narrative_ontology:cs_reference_frame('a4c72318-2442-473a-acdc-ede4dd1bcbc6', scaffolded_operational_thinkability).
narrative_ontology:cs_drift_state('a4c72318-2442-473a-acdc-ede4dd1bcbc6', contemporary_formalist_arithmetic, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a4c72318-2442-473a-acdc-ede4dd1bcbc6', '').
narrative_ontology:cs_kernel_id(zero_as_number_entry__hybrid_scaffolding_reading, zero_as_number_entry).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(zero_as_number_entry__hybrid_scaffolding_reading, hindu_algebraic_tradition).
narrative_ontology:constraint_beneficiary(zero_as_number_entry__hybrid_scaffolding_reading, islamic_algebraic_transmitters).
narrative_ontology:constraint_beneficiary(zero_as_number_entry__hybrid_scaffolding_reading, medieval_latin_computists).
narrative_ontology:constraint_victim(zero_as_number_entry__hybrid_scaffolding_reading, greek_magnitude_arithmetic).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(zero_as_number_entry__hybrid_scaffolding_reading, medieval_latin_computists).
narrative_ontology:constraint_vindicates(zero_as_number_entry__hybrid_scaffolding_reading, positional_notation_with_zero_is_expressively_complete).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Astronomers and algebraists working in Sanskrit, with a philosophical vocabulary in which the void is a legitimate category and a computational practice that already writes numbers positionally. They state rules for operating with zero (fortunes, debts, and zeros) and gain a general arithmetic in return. Adopting the rules costs them little, and nothing is taken from another group by their use.
narrative_ontology:constraint_stakeholder(zero_as_number_entry__hybrid_scaffolding_reading, hindu_algebraic_tradition, beneficiary,
    organized, generational, mobile, regional).

% Geometers and arithmeticians in the Euclidean and Aristotelian frame, where number is a collection of units or a ratio of magnitudes and an empty magnitude has no place. Their arithmetic is carried out on diagrams and positive magnitudes; admitting zero as a number means reworking the ontology that defines their practice. They can keep the framework and leave general arithmetic to others, or abandon it; there is no cheap middle path.
narrative_ontology:constraint_stakeholder(zero_as_number_entry__hybrid_scaffolding_reading, greek_magnitude_arithmetic, payer,
    organized, generational, identity_locked, regional).

% Algebraists, astronomers, and scribes in the Arabic-speaking world who take up the Indian numerals and the rules for the empty place, compile astronomical tables, and carry the arithmetic westward through al-Andalus and Sicily. They gain computational reach; their philosophical climate is ambivalent about the void and the infinite, so the numerals are used in practice while their status as numbers is hedged in theory.
narrative_ontology:constraint_stakeholder(zero_as_number_entry__hybrid_scaffolding_reading, islamic_algebraic_transmitters, beneficiary,
    organized, generational, constrained, continental).

% Abbacus teachers, merchants, and clerks who learn the new numerals as a commercial tool and teach them in the schools of Italy. They gain speed and generality in reckoning, and they also carry professional risk, since guilds and clerical authorities can restrict or ban the numerals in account books. Exit is available but costly: they can return to the abacus or to Roman notation.
narrative_ontology:constraint_stakeholder(zero_as_number_entry__hybrid_scaffolding_reading, medieval_latin_computists, beneficiary,
    moderate, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(zero_as_number_entry__hybrid_scaffolding_reading, medieval_latin_computists, payer).

% The guild authority that regulates how account books may be kept. It restricts the new numerals on the grounds that an altered digit is harder to detect than an altered Roman letter, and it can lift or keep the restriction at little cost to itself. It administers the rules of legitimate numeration without bearing the cost those rules impose on the people who keep the books.
narrative_ontology:constraint_stakeholder(zero_as_number_entry__hybrid_scaffolding_reading, florentine_bankers_guild, agenda_setter,
    organized, biographical, arbitrage, local).

% Scholars who reconstruct the record from manuscripts, astronomical tables, legal documents, and teaching texts. They can see every tradition's use of placeholders but cannot recover what practitioners thought; they neither collect from the arrangement nor pay its costs. Their readings of the same record differ, which is why this constraint is one reading of a kernel.
narrative_ontology:constraint_stakeholder(zero_as_number_entry__hybrid_scaffolding_reading, modern_historians_of_mathematics, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(zero_as_number_entry__hybrid_scaffolding_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, rule-governed vocabulary in which the empty place of positional notation can be treated as a number, so that addition, subtraction, multiplication, and the solution of equations can be stated generally and taught across trades and languages instead of being carried out on magnitudes, boards, or diagrams.
% TRANSFER_FUNCTION: Moves conceptual labor and legitimacy between traditions: the cost of reworking an ontology of magnitude falls on the geometric tradition, while the benefit of a general arithmetic accrues to the traditions whose philosophical grammar and computational practice already accommodate the empty place, and then to the Islamic and Latin chains that carry the rules westward.
% ABSENT_VOICES: Traditions that used placeholders without granting number-status (Babylonian sexagesimal astronomy, Chinese rod numerals, Mayan positional astronomy) leave no theoretical voice in the debate over whether the empty place is a number, and the commercial computists who used the numerals daily left few texts. Their absence makes the surviving record look like a single chain of transmission rather than a multi-centered negotiation over scaffolding.
% DISAPPEARANCE_RATIONALE: If zero as a number vanished overnight, positional notation, algebra, double-entry accounting, and every algorithm that uses an empty place would have to be rebuilt; traders, astronomers, and schoolteachers would reorganize their practice within a generation, and the traditions constrained by the absence would gain what the geometric tradition lost.
% FOUNDING_PROBLEM: Positional notation creates an empty place, and arithmetic must say what that place is: a gap, a marker, or a number with rules. Without an answer, place-value computation cannot be stated generally and algebra cannot treat a quantity that cancels to nothing.
% FOUNDING_PROBLEM_CORROBORATION: No party inside the benefiting set can attest the problem's status cleanly: the Hindu tradition attests a solved computational question, while the Greek tradition attests that the question was real by avoiding it. Outside the beneficiary set, historians of mathematics corroborate the problem from Babylonian placeholders, Chinese rod numerals, and the Latin prohibition documents; the strongest outside attestation is that several traditions used an empty place without ever treating it as a number.
narrative_ontology:disappearance_verdict(zero_as_number_entry__hybrid_scaffolding_reading, world_rearranges).
narrative_ontology:founding_problem_status(zero_as_number_entry__hybrid_scaffolding_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(zero_as_number_entry__hybrid_scaffolding_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(zero_as_number_entry__hybrid_scaffolding_reading, 'none', 1).
narrative_ontology:epsilon_provenance(zero_as_number_entry__hybrid_scaffolding_reading, 0.35, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(zero_as_number_entry__hybrid_scaffolding_reading_tests).
:- end_tests(zero_as_number_entry__hybrid_scaffolding_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.35) rather than negligible because the framework cost borne by the geometric tradition is real and the European reception had to rework an ontology; it is not high because nothing is collected: there is no rent-holder, and the rules, once stated, are freely usable. Suppression is low (0.22): the prohibitions (the Florentine ban on numerals in account books, clerical suspicion of the void) were local and intermittent, and merchants used the numerals regardless. Resistance is moderate (0.45) because the Aristotelian ontology and the guilds genuinely pushed back. Accessibility collapse is 0.40: alternatives (abacus, Roman notation, geometric arithmetic) remained usable for centuries, which is why the transition took a millennium. Theater ratio is low (0.15): the philosophical hedging of the numeral's status was largely performative relative to commercial practice. The measurement series run on a single shared time grid (500, 700, 900, 1100, 1300, 1500, 1600); extractiveness peaks around 1300, when the numerals were established enough to threaten the guilds but not yet legitimate, and falls as printing and commercial adoption settled the question. Suppression_requirement follows the same hump for the same reason; it is authored because the story tracks enforcement capacity, not merely extraction.
 *
 * PERSPECTIVAL GAP:
 *   From the Hindu algebraic seat the arrangement is a gain with no cost: rules for zero extend what algebra can do. From the Greek geometric seat the same arrangement is a forced abandonment: it offers nothing the ontology of magnitude can accept, and its price is the framework itself. From the guild's seat it is a control problem about fraud; from the computist's seat a tool with professional risk. From the historian's seat it is a distributed process with no author. The engine computes this divergence from the seats' power and exit options; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the traditions whose scaffolding is compatible: the Hindu algebraic tradition, the Islamic transmitters, and the Latin computists. Their directionality sits toward the beneficiary end because the constraint hands them computational reach and asks little of them; the computists are pulled slightly toward the target end by the prohibition risk, hence their dual role. The Greek magnitude tradition is the target: the constraint demands that it give up the ontology that defines it, and its exit is identity-locked, so d sits near the target end. The guild administers the rules without bearing their cost, and the historians are an analytical seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification keeps two mislabels apart. Read as pure extraction (a foreign numeral imposed on Europe) the arrangement would look like a snare and the coordination function would disappear; read as pure discovery it would look like a natural fact and the scaffolding cost would disappear. The hybrid reading keeps both: a real coordination problem (a shared vocabulary for the empty place) with a real, asymmetric cost borne by incompatible frameworks. The R5 genealogy is contested rather than dead: the computational problem is solved, but the question what the empty place is remains live in foundations, so the arrangement is neither a zombie nor a fresh solution.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Within the zero_as_number_entry kernel, where is the contest located? This reading puts it at the scaffolding gate: zero is mathematically available in positional structure but operationally thinkable only when a tradition''s vocabulary accommodates the empty place. The contingent reading puts it in transmission; the universal reading denies the gate is structural.',
    'Compile the sibling readings as separate constraints and compare their structural data: beneficiary and victim sets, directionality, and extractiveness. The contingent reading should concentrate cost on the transmission chain, the universal reading should collapse the victim set toward zero, and this reading should distribute cost by scaffolding compatibility.',
    'If the gate is transmission, the victim set shifts to receiving traditions; if there is no gate, the constraint approaches a natural fact of logical consequence with near-zero extractiveness and the payer seat disappears.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel contest is located for this reading.').

omega_variable(
    greek_lock_versus_contingency,
    'Is the Greek geometric tradition''s difficulty with zero a genuine scaffolding lock, or a contingent historical outcome (text loss, institutional choice) that could have been otherwise?',
    'Examine Hellenistic practice: sexagesimal placeholders in astronomical tables and Diophantine notation show whether an empty place was operationally available without ever becoming a number. If placeholders were used but never granted number-status, the lock reading is supported; if the barrier was mainly textual loss, the contingency reading is.',
    'If contingent, the victim set overstates the cost and the asymmetric extraction is partly an artifact of the record; if locked, the directionality asymmetry is real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(greek_lock_versus_contingency, empirical, 'Whether the Greek tradition is scaffolding-locked or historically unlucky.').

omega_variable(
    epsilon_necessity_versus_contingency,
    'Does the extractiveness measured here come from conceptual reworking (scaffolding contingency) or from suppressing a false alternative (mathematical necessity)?',
    'Look for independent formulations: if every tradition that combines positional notation with a void-permitting vocabulary arrives at zero-as-number, necessity dominates; if only one did, contingency dominates.',
    'High necessity would push the constraint toward naturalness with a smaller scaffolding component; high contingency keeps it a coordination arrangement over vocabulary with a real payer.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(epsilon_necessity_versus_contingency, conceptual, 'What the extractiveness of zero-as-number entry measures.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(zero_as_number_entry__hybrid_scaffolding_reading, 500, 1600).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(zero_tr_t500, zero_as_number_entry__hybrid_scaffolding_reading, theater_ratio, 500, 0.1).
narrative_ontology:measurement(zero_tr_t700, zero_as_number_entry__hybrid_scaffolding_reading, theater_ratio, 700, 0.11).
narrative_ontology:measurement(zero_tr_t900, zero_as_number_entry__hybrid_scaffolding_reading, theater_ratio, 900, 0.13).
narrative_ontology:measurement(zero_tr_t1100, zero_as_number_entry__hybrid_scaffolding_reading, theater_ratio, 1100, 0.16).
narrative_ontology:measurement(zero_tr_t1300, zero_as_number_entry__hybrid_scaffolding_reading, theater_ratio, 1300, 0.2).
narrative_ontology:measurement(zero_tr_t1500, zero_as_number_entry__hybrid_scaffolding_reading, theater_ratio, 1500, 0.17).
narrative_ontology:measurement(zero_tr_t1600, zero_as_number_entry__hybrid_scaffolding_reading, theater_ratio, 1600, 0.15).

% Extraction over time
narrative_ontology:measurement(zero_be_t500, zero_as_number_entry__hybrid_scaffolding_reading, base_extractiveness, 500, 0.28).
narrative_ontology:measurement(zero_be_t700, zero_as_number_entry__hybrid_scaffolding_reading, base_extractiveness, 700, 0.32).
narrative_ontology:measurement(zero_be_t900, zero_as_number_entry__hybrid_scaffolding_reading, base_extractiveness, 900, 0.36).
narrative_ontology:measurement(zero_be_t1100, zero_as_number_entry__hybrid_scaffolding_reading, base_extractiveness, 1100, 0.4).
narrative_ontology:measurement(zero_be_t1300, zero_as_number_entry__hybrid_scaffolding_reading, base_extractiveness, 1300, 0.44).
narrative_ontology:measurement(zero_be_t1500, zero_as_number_entry__hybrid_scaffolding_reading, base_extractiveness, 1500, 0.38).
narrative_ontology:measurement(zero_be_t1600, zero_as_number_entry__hybrid_scaffolding_reading, base_extractiveness, 1600, 0.35).

% Suppression requirement over time
narrative_ontology:measurement(zero_su_t500, zero_as_number_entry__hybrid_scaffolding_reading, suppression_requirement, 500, 0.08).
narrative_ontology:measurement(zero_su_t700, zero_as_number_entry__hybrid_scaffolding_reading, suppression_requirement, 700, 0.1).
narrative_ontology:measurement(zero_su_t900, zero_as_number_entry__hybrid_scaffolding_reading, suppression_requirement, 900, 0.14).
narrative_ontology:measurement(zero_su_t1100, zero_as_number_entry__hybrid_scaffolding_reading, suppression_requirement, 1100, 0.18).
narrative_ontology:measurement(zero_su_t1300, zero_as_number_entry__hybrid_scaffolding_reading, suppression_requirement, 1300, 0.3).
narrative_ontology:measurement(zero_su_t1500, zero_as_number_entry__hybrid_scaffolding_reading, suppression_requirement, 1500, 0.24).
narrative_ontology:measurement(zero_su_t1600, zero_as_number_entry__hybrid_scaffolding_reading, suppression_requirement, 1600, 0.22).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(zero_as_number_entry__hybrid_scaffolding_reading, information_standard).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
