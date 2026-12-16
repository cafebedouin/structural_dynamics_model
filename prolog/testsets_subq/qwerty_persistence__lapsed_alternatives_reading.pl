% ============================================================================
% CONSTRAINT STORY: qwerty_persistence__lapsed_alternatives_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2025-03-24
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_qwerty_persistence__lapsed_alternatives_reading, []).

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
 *   constraint_id: qwerty_persistence__lapsed_alternatives_reading
 *   human_readable: QWERTY Persistence as Voluntary Coordination Equilibrium
 *   domain: technology/standards/path-dependence
 *
 * SUMMARY:
 *   QWERTY is the default Latin-script keyboard arrangement, transmitted from
 *   the Sholes typewriter through hardware, typing pedagogy and software
 *   defaults to essentially every keyboard in use. This story is one reading
 *   of the contested QWERTY-persistence kernel: the lapsed-alternatives
 *   reading holds that the layout persists because it coordinates millions of
 *   typists, trainers and manufacturers on one interoperable convention, and
 *   that alternatives (Dvorak, Colemak and their descendants) lapse because
 *   they cannot reach the critical mass at which adoption becomes
 *   self-reinforcing. On this reading no concentrated beneficiary defends the
 *   standard: switching costs, borne symmetrically, are the whole of epsilon.
 *   The sibling reading, qwerty_persistence__incumbent_preservation_reading,
 *   holds instead that incumbents actively preserve the layout to protect
 *   sunk capital in manufacturing and training; it authors a beneficiary set
 *   and a higher epsilon, while this reading authors a diffuse surplus and a
 *   lower one. The two are linked as a constraint family rather than averaged
 *   into one epsilon, because they disagree about the structure of the
 *   mechanism, not merely its size.
 *
 * KEY AGENTS:
 *   - typists_and_keyboard_users: the mass of users (organized/constrained) - symmetric beneficiaries of interoperability who also bear training costs
 *   - alternative_layout_adopters: minority users of Dvorak, Colemak and others (powerless/constrained) - bear retraining and compatibility costs without extracting anything from the majority
 *   - keyboard_hardware_and_software_vendors: manufacturers and OS vendors (institutional/mobile) - administer the de facto standard by shipping defaults; could change it cheaply but have no incentive to move first
 *   - typing_pedagogy_establishment: schools, certification programs and training publishers (organized/constrained) - transmit the standard; a switch would strand instructor skills and curricula
 *   - ergonomics_and_hci_researchers: analytical observers (analytical/analytical) - measure efficiency differences between layouts and dispute their size
 *   - non_latin_script_typists: users of languages adapted onto QWERTY-derived layouts (organized/constrained) - excluded from the de facto standard-setting conversation; bear adaptation costs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(qwerty_persistence__lapsed_alternatives_reading, 0.27).
domain_priors:suppression_score(qwerty_persistence__lapsed_alternatives_reading, 0.18).
domain_priors:theater_ratio(qwerty_persistence__lapsed_alternatives_reading, 0.14).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(qwerty_persistence__lapsed_alternatives_reading, extractiveness, 0.27).
narrative_ontology:constraint_metric(qwerty_persistence__lapsed_alternatives_reading, suppression_requirement, 0.18).
narrative_ontology:constraint_metric(qwerty_persistence__lapsed_alternatives_reading, theater_ratio, 0.14).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(qwerty_persistence__lapsed_alternatives_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(qwerty_persistence__lapsed_alternatives_reading, resistance, 0.34).

% --- Constraint claim ---
narrative_ontology:constraint_claim(qwerty_persistence__lapsed_alternatives_reading, rope).
narrative_ontology:human_readable(qwerty_persistence__lapsed_alternatives_reading, "QWERTY Persistence as Voluntary Coordination Equilibrium").
narrative_ontology:topic_domain(qwerty_persistence__lapsed_alternatives_reading, "technology/standards/path-dependence").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(qwerty_persistence__lapsed_alternatives_reading, '2965adaa-fc50-4f34-ac3d-29f826eb7dee').
narrative_ontology:cs_kernel_codification('2965adaa-fc50-4f34-ac3d-29f826eb7dee', distributed).
narrative_ontology:cs_authority_grounding('2965adaa-fc50-4f34-ac3d-29f826eb7dee', practice).
narrative_ontology:cs_interpretation_layer_present('2965adaa-fc50-4f34-ac3d-29f826eb7dee').
narrative_ontology:cs_reading_relation('2965adaa-fc50-4f34-ac3d-29f826eb7dee', qwerty_persistence__incumbent_preservation_reading, coexists_with).
narrative_ontology:cs_axiom('2965adaa-fc50-4f34-ac3d-29f826eb7dee', foundational, coordination_value_exceeds_switching_cost).
narrative_ontology:cs_axiom_status(coordination_value_exceeds_switching_cost, holdable).
narrative_ontology:cs_axiom_grounding('2965adaa-fc50-4f34-ac3d-29f826eb7dee', coordination_value_exceeds_switching_cost, empirically_contingent).
narrative_ontology:cs_axiom('2965adaa-fc50-4f34-ac3d-29f826eb7dee', foundational, alternative_layouts_lapse_at_subcritical_mass).
narrative_ontology:cs_axiom_status(alternative_layouts_lapse_at_subcritical_mass, holdable).
narrative_ontology:cs_axiom_grounding('2965adaa-fc50-4f34-ac3d-29f826eb7dee', alternative_layouts_lapse_at_subcritical_mass, empirically_contingent).
narrative_ontology:cs_reference_frame('2965adaa-fc50-4f34-ac3d-29f826eb7dee', voluntary_coordination_equilibrium).
narrative_ontology:cs_drift_state('2965adaa-fc50-4f34-ac3d-29f826eb7dee', post_path_dependence_debate, gap(practice_drift, minor, true)).
narrative_ontology:cs_created_at('2965adaa-fc50-4f34-ac3d-29f826eb7dee', '').
narrative_ontology:cs_kernel_id(qwerty_persistence__lapsed_alternatives_reading, qwerty_persistence).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(qwerty_persistence__lapsed_alternatives_reading, typists_and_keyboard_users).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(qwerty_persistence__lapsed_alternatives_reading, alternative_layout_adopters).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Type on whatever keyboard is in front of them and find their skill transfers across machines, employers, languages and countries because everyone uses the same arrangement. They pay for this in training time and in the friction of any change, but they collect the interoperability dividend daily. Exit means retraining and losing compatibility with shared equipment; most never consider it.
narrative_ontology:constraint_stakeholder(qwerty_persistence__lapsed_alternatives_reading, typists_and_keyboard_users, beneficiary,
    organized, biographical, constrained, global).

% Use Dvorak, Colemak or other optimized arrangements. They bear retraining time and recurring compatibility friction (shared machines, hotkey conventions, colleagues' keyboards) while receiving no network dividend from the majority standard. They can rejoin QWERTY at any time, which is exactly why nothing is extracted from them: their cost is the price of deviating, not a transfer to another seat.
narrative_ontology:constraint_stakeholder(qwerty_persistence__lapsed_alternatives_reading, alternative_layout_adopters, payer,
    powerless, biographical, constrained, global).

% Manufacture keyboards and ship operating-system default layouts. They administer the standard without owning it: changing a default is cheap for them, but they face the installed base's expectations, so QWERTY stays the default and alternatives are shipped as options. Ordinary sales flow to them; nothing extra accrues from the layout's persistence.
narrative_ontology:constraint_stakeholder(qwerty_persistence__lapsed_alternatives_reading, keyboard_hardware_and_software_vendors, agenda_setter,
    institutional, generational, mobile, global).

% Teach and certify touch typing on QWERTY. Instructor skill, textbooks and testing equipment are all built around the layout, so a switch would strand their capital. They transmit the standard to each new cohort and have no mechanism to change it unilaterally.
narrative_ontology:constraint_stakeholder(qwerty_persistence__lapsed_alternatives_reading, typing_pedagogy_establishment, agenda_setter,
    organized, generational, constrained, national).

% Measure typing speed, error rates and strain across layouts, and dispute whether the measured differences are large, small, or artifacts of unequal training. They neither collect from the standard nor pay its costs; their seat sees both the efficiency claims for alternatives and the coordination argument for the incumbent.
narrative_ontology:constraint_stakeholder(qwerty_persistence__lapsed_alternatives_reading, ergonomics_and_hci_researchers, observer,
    analytical, generational, analytical, global).

% Type languages whose input methods are adapted onto QWERTY-derived key arrangements. They were not in the room when the Latin arrangement became the de facto default and bear the adaptation costs of a standard designed without their scripts in view. Localized layouts exist, but they inherit the same physical and software default base.
narrative_ontology:constraint_stakeholder(qwerty_persistence__lapsed_alternatives_reading, non_latin_script_typists, excluded,
    organized, biographical, constrained, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(qwerty_persistence__lapsed_alternatives_reading, diffuse).
narrative_ontology:fixing_cost_class(qwerty_persistence__lapsed_alternatives_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a genuine collective-action problem: every typist, trainer, employer and manufacturer needs one shared key arrangement so that typing skill, hardware, documentation and interoperation compose. Any single arrangement works; the value is in all parties using the same one.
% TRANSFER_FUNCTION: Moves compatibility and training investment around: each typist's training is made usable across machines and employers, and the cost of any deviation is borne by the deviating party. No rent is transferred to a controlling seat; the standard's surplus is spread across all users.
% ABSENT_VOICES: Non-Latin-script typists and would-be alternative-layout designers are structurally absent from the de facto standard-setting conversation (no one convenes it), and minority layout adopters are present but outvoted by network size. They would argue for fully configurable, language-adaptive defaults and for public testing of alternatives; their absence is why the standard's persistence can look unanimous from the inside.
% DISAPPEARANCE_RATIONALE: If QWERTY vanished overnight, millions of typists would lose muscle memory, training curricula and hardware would be stranded, and a new shared arrangement would have to be re-coordinated from scratch. The world would not be unchanged: the transition cost would be enormous even though the replacement would serve the same coordination function.
% FOUNDING_PROBLEM: Early typewriter makers and typists needed a common key arrangement so that typing skill and hardware could interoperate under the mechanical constraints of typebar geometry; later, keyboard users needed that same shared arrangement across an expanding installed base.
% FOUNDING_PROBLEM_CORROBORATION: Typewriter historians and economists of technology (notably the Liebowitz-Margolis critique) dispute what problem the layout actually solved and whether it was optimized for jams, for telegraph transcription, or for sales demonstrations; ergonomics researchers and alternative-layout advocates attest that the mechanical problem is dead while the coordination problem is live. The vendors who ship the standard attest only that it works; no party outside the user base has an interest in attesting either way, which is itself consistent with the diffuse-surplus reading.
narrative_ontology:disappearance_verdict(qwerty_persistence__lapsed_alternatives_reading, world_rearranges).
narrative_ontology:founding_problem_status(qwerty_persistence__lapsed_alternatives_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(qwerty_persistence__lapsed_alternatives_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(qwerty_persistence__lapsed_alternatives_reading, 'none', 1).
narrative_ontology:epsilon_provenance(qwerty_persistence__lapsed_alternatives_reading, 0.27, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(qwerty_persistence__lapsed_alternatives_reading_tests).
:- end_tests(qwerty_persistence__lapsed_alternatives_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.27) is authored from switching costs alone, per this reading: a trained typist's cost to leave is weeks of retraining plus lost interoperability, and no rent flows to any seat. Suppression (0.18) is low because alternatives are not blocked - anyone can remap a keyboard and Dvorak ships in every major operating system - what alternatives lack is network. Accessibility collapse (0.42) is moderate: the alternative is individually available but socially costly, so its effective accessibility collapses as correspondents, employers and tools remain on QWERTY. Resistance (0.34) is the steady stream of efficiency critique and layout-design effort that the standard absorbs without changing. Theater ratio (0.14) is low: the layout functions, and standardization documents mostly codify what practice already does. The temporal series run on one shared grid (1874-2024) and show slow, mild decline in extractiveness as remapping became free, with a mild rise in theater as formal standards activity outlived the mechanical constraints it originally addressed.
 *
 * PERSPECTIVAL GAP:
 *   From the mass-typist seat the arrangement is nearly symmetric: the training cost is real but the interoperability dividend is larger, so directionality should sit near the middle. From the minority-adopter seat the same structure looks one-sided: they pay retraining and compatibility costs and receive no network dividend from the majority standard, so directionality should sit higher there. From the vendor seat nothing is paid and nothing is extracted: they administer a default at near-zero cost, so directionality should sit near the beneficiary end even though they are not the seat that gains most. The engine computes these seat-wise differences from the declared power and exit data; this reading does not adjudicate them into a single verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declaration names only the user mass, deliberately: this reading's central claim is that the coordination surplus is diffuse, with no seat capturing it (gain_flow = diffuse, an affirmative all-seats check, not a default). Alternative-layout adopters are seated as payers but not declared victims, because no party extracts from them - their cost is the coordination cost of deviating from a standard they can rejoin at will. If the sibling reading's incumbent-defense mechanism were established, the vendor and manufacturer seats would move toward the target end of the derivation and a victim set would appear.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether QWERTY's persistence is a live coordination equilibrium or an atrophied one kept alive by inertia. This reading answers 'live': the function (interoperable typing) is exercised daily by everyone who types, so the theater ratio stays low and the mandate has not outlived its function. The rival hypothesis is mandatrophy - the mechanical problem that produced the layout is gone and the standard survives on sunk training. This reading acknowledges the sunk-training component (it is the whole of epsilon) but denies that the arrangement is purely inertial, because alternatives lapse for lack of coordination rather than lack of merit. The prohibitive fixing cost recorded here reflects the size of the coordination surplus, not a dead function: removing the standard would cost every participant retraining, while the demonstrated benefit of doing so is small and contested. If blinded trials showed large efficiency gains for alternatives that still fail to spread, the piton hypothesis would gain weight; that is recorded as an omega, not decided here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_contest_with_incumbent_preservation,
    'Is QWERTY''s persistence explained by coordination value (this reading) or by active incumbent defense of sunk capital (the sibling incumbent_preservation_reading)?',
    'Historical evidence on whether typewriter manufacturers and training institutions actively suppressed alternative adoption or merely failed to coordinate it; comparative study of standards where incumbents did and did not defend.',
    'If incumbent defense dominates, this story''s zero-victim structure is wrong: the beneficiary set would include manufacturers and a victim set would appear, raising extractiveness and suppression toward tangled_rope or snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_contest_with_incumbent_preservation, empirical, 'Kernel reading contest: coordination value versus incumbent preservation.').

omega_variable(
    switching_cost_magnitude,
    'What is the real cost of switching layouts for a trained typist, and how much of QWERTY''s persistence does it alone explain?',
    'Field studies of layout switchers measuring retraining time and productivity loss, plus ergonomic outcome studies under blinded conditions.',
    'If switching costs are low, persistence is under-explained by this reading and the sibling''s defense mechanism gains weight; if high, coordination alone suffices and the rope reading is complete.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(switching_cost_magnitude, empirical, 'Magnitude of switching costs, which determine epsilon under this reading.').

omega_variable(
    alternative_efficiency_measurement_validity,
    'Do the measured efficiency advantages of alternative layouts survive controlled comparison, and are they large enough that ''lapsed'' means ''worse'' rather than merely ''unadopted''?',
    'Blinded longitudinal typing trials with equal training across layouts, replicating the classic Navy comparisons.',
    'If alternatives are genuinely better yet lapse, this reading must explain why coordination value dominates efficiency; if they are not better, lapse is efficiency-driven and the coordination story is weaker than claimed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(alternative_efficiency_measurement_validity, empirical, 'Whether lapsed alternatives were better, worse, or equal.').

omega_variable(
    beneficiary_set_under_determination,
    'Is there any seat that captures rents from QWERTY''s persistence, or is the coordination surplus genuinely diffuse?',
    'Analysis of whether hardware vendors, training institutions or employers earn returns from the standard''s persistence exceeding what a switch would cost them.',
    'A concentrated capturer would reclassify this reading''s beneficiary structure and pull it toward its sibling; diffuse surplus confirms the no-beneficiary-set reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(beneficiary_set_under_determination, conceptual, 'Whether any seat captures the standard''s persistence.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(qwerty_persistence__lapsed_alternatives_reading, 1874, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qwer_tr_t1874, qwerty_persistence__lapsed_alternatives_reading, theater_ratio, 1874, 0.05).
narrative_ontology:measurement(qwer_tr_t1900, qwerty_persistence__lapsed_alternatives_reading, theater_ratio, 1900, 0.06).
narrative_ontology:measurement(qwer_tr_t1930, qwerty_persistence__lapsed_alternatives_reading, theater_ratio, 1930, 0.08).
narrative_ontology:measurement(qwer_tr_t1950, qwerty_persistence__lapsed_alternatives_reading, theater_ratio, 1950, 0.09).
narrative_ontology:measurement(qwer_tr_t1970, qwerty_persistence__lapsed_alternatives_reading, theater_ratio, 1970, 0.1).
narrative_ontology:measurement(qwer_tr_t1990, qwerty_persistence__lapsed_alternatives_reading, theater_ratio, 1990, 0.11).
narrative_ontology:measurement(qwer_tr_t2010, qwerty_persistence__lapsed_alternatives_reading, theater_ratio, 2010, 0.13).
narrative_ontology:measurement(qwer_tr_t2024, qwerty_persistence__lapsed_alternatives_reading, theater_ratio, 2024, 0.14).

% Extraction over time
narrative_ontology:measurement(qwer_be_t1874, qwerty_persistence__lapsed_alternatives_reading, base_extractiveness, 1874, 0.36).
narrative_ontology:measurement(qwer_be_t1900, qwerty_persistence__lapsed_alternatives_reading, base_extractiveness, 1900, 0.34).
narrative_ontology:measurement(qwer_be_t1930, qwerty_persistence__lapsed_alternatives_reading, base_extractiveness, 1930, 0.32).
narrative_ontology:measurement(qwer_be_t1950, qwerty_persistence__lapsed_alternatives_reading, base_extractiveness, 1950, 0.31).
narrative_ontology:measurement(qwer_be_t1970, qwerty_persistence__lapsed_alternatives_reading, base_extractiveness, 1970, 0.3).
narrative_ontology:measurement(qwer_be_t1990, qwerty_persistence__lapsed_alternatives_reading, base_extractiveness, 1990, 0.29).
narrative_ontology:measurement(qwer_be_t2010, qwerty_persistence__lapsed_alternatives_reading, base_extractiveness, 2010, 0.28).
narrative_ontology:measurement(qwer_be_t2024, qwerty_persistence__lapsed_alternatives_reading, base_extractiveness, 2024, 0.27).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(qwerty_persistence__lapsed_alternatives_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(qwerty_persistence__lapsed_alternatives_reading, information_standard).
narrative_ontology:affects_constraint(qwerty_persistence__lapsed_alternatives_reading, qwerty_persistence__incumbent_preservation_reading).

% DUAL FORMULATION NOTE:
% The QWERTY-persistence kernel decomposes into (at least) two readings with different epsilon and different beneficiary structure: lapsed_alternatives_reading (coordination value; diffuse surplus; epsilon from switching costs) and incumbent_preservation_reading (incumbent defense of sunk capital; concentrated beneficiary; higher epsilon). They must not be averaged: each is epsilon-invariant under its own reading, and the family link lets contamination from one propagate to the other rather than merging them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
