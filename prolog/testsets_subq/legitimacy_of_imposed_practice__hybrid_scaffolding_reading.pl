% ============================================================================
% CONSTRAINT STORY: legitimacy_of_imposed_practice__hybrid_scaffolding_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimacy_of_imposed_practice__hybrid_scaffolding_reading, []).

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
 *   constraint_id: legitimacy_of_imposed_practice__hybrid_scaffolding_reading
 *   human_readable: Scaffolded Imposition of Modernizing Public Practice
 *   domain: political_history/state_formation/cultural_imposition
 *
 * SUMMARY:
 *   This constraint is the hybrid-scaffolding reading of the kernel
 *   `legitimacy_of_imposed_practice`: a state imposes modernizing public
 *   practices (calendar, dress, forms of address) and tries to legitimize
 *   them by modeling the new practice among elites and by framing it as
 *   civilization, progress, or administrative rationality. The reading claims
 *   that mandate alone fails, organic adoption is slow, and scaffolded
 *   imposition achieves partial displacement: the new practice becomes
 *   dominant in public life while hybrid and private observance persists.
 *   This story is scoped to the scaffolded arrangement; the pure-decree
 *   calendar component is a contrast case, not part of this constraint's
 *   epsilon. Beneficiaries are the urban elites who convert the new markers
 *   into offices and standing; victims are the rural populations and clerical
 *   authorities who bear the fines, the coerced purchases, and the loss of
 *   jurisdiction. The metrics describe substantial, actively enforced,
 *   asymmetrically distributed extraction with a real coordination function,
 *   so the authored type is tangled rope rather than pure coordination or
 *   pure extraction.
 *
 * KEY AGENTS:
 *   - reformist_state_administration: agenda setter (institutional/constrained) â drafts, frames, and enforces the mandates; administers exemptions, fines, and honors
 *   - urban_westernizing_elites: primary beneficiary (organized/mobile) â the modeling scaffold; captures offices and status from the new markers
 *   - rural_populations: primary target (powerless/constrained) â bears fines, compulsory purchases, and exclusion from the scaffolding
 *   - traditional_religious_authorities: secondary target (organized/constrained) â loses jurisdiction over public markers and ritual time
 *   - external_diplomatic_powers: observer (powerful/arbitrage) â the external audience whose recognition the framing addresses
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, 0.6).
domain_priors:suppression_score(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, 0.72).
domain_priors:theater_ratio(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, tangled_rope).
narrative_ontology:human_readable(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, "Scaffolded Imposition of Modernizing Public Practice").
narrative_ontology:topic_domain(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, "political_history/state_formation/cultural_imposition").

domain_priors:requires_active_enforcement(legitimacy_of_imposed_practice__hybrid_scaffolding_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, 'e3ee3551-77c7-4bcd-b8cc-fb659d4f939b').
narrative_ontology:cs_kernel_codification('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', implicit).
narrative_ontology:cs_authority_grounding('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', practice).
narrative_ontology:cs_interpretation_layer_present('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b').
narrative_ontology:cs_reading_relation('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', legitimacy_of_imposed_practice__exogenous_override_reading, forecloses).
narrative_ontology:cs_reading_relation('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', legitimacy_of_imposed_practice__endogenous_climb_reading, influences).
narrative_ontology:cs_axiom('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', foundational, mandate_alone_insufficient_without_ideological_reinforcement).
narrative_ontology:cs_axiom_status(mandate_alone_insufficient_without_ideological_reinforcement, holdable).
narrative_ontology:cs_axiom_grounding('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', mandate_alone_insufficient_without_ideological_reinforcement, empirically_contingent).
narrative_ontology:cs_axiom('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', foundational, elite_modeling_generates_quasi_endogenous_pull).
narrative_ontology:cs_axiom_status(elite_modeling_generates_quasi_endogenous_pull, holdable).
narrative_ontology:cs_axiom_grounding('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', elite_modeling_generates_quasi_endogenous_pull, empirically_contingent).
narrative_ontology:cs_axiom('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', secondary, partial_displacement_is_adequate_legitimation).
narrative_ontology:cs_axiom_status(partial_displacement_is_adequate_legitimation, holdable).
narrative_ontology:cs_axiom_grounding('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', partial_displacement_is_adequate_legitimation, instrumental).
narrative_ontology:cs_reference_frame('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', scaffolded_legitimation_through_elite_modeling).
narrative_ontology:cs_drift_state('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', contemporary, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('e3ee3551-77c7-4bcd-b8cc-fb659d4f939b', '').
narrative_ontology:cs_kernel_id(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, legitimacy_of_imposed_practice).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, urban_westernizing_elites).
narrative_ontology:constraint_victim(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, rural_populations).
narrative_ontology:constraint_victim(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, traditional_religious_authorities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Drafts the calendar and dress mandates, defines the civilizing discourse that justifies them, and administers exemptions, fines, and honors. It presents the program as administrative rationalization and as a condition of standing with external powers. Its legitimacy becomes fused with the program's success, so acknowledging hybrid outcomes is costly.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, reformist_state_administration, agenda_setter,
    institutional, generational, constrained, national).

% Adopt the mandated markers early and display them in court, salon, school, and bureaucratic settings. They gain offices, diplomatic access, and social standing from the new standard, and they serve as the visible modeling scaffold the mandate depends on. Their adoption is partly sincere and partly strategic, and many keep prior observance in household and private settings.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, urban_westernizing_elites, beneficiary,
    organized, biographical, mobile, national).

% Bear fines, confiscation, compulsory purchases, and public penalties for retaining prior dress or calendar observance. They sit outside the schools, press, and salons that make up the scaffolding, so the ideological message reaches them mainly as coercion. Many settle into hybrid practice: mandated markers in public, prior practice at home.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, rural_populations, payer,
    powerless, biographical, constrained, local).

% Lose jurisdiction over public markers and ritual time. They resist through sermons, petitions, and occasional unrest; the state reads that resistance as backwardness, which reinforces its own framing. Some accommodate by reinterpreting the mandate, while others are exiled or silenced.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, traditional_religious_authorities, payer,
    organized, generational, constrained, regional).

% Judge the state's standing by its adoption of European markers and calendar; recognition, loans, and treaty access are extended or withheld accordingly. They do not administer the mandate, but they supply the external audience the ideological framing addresses.
narrative_ontology:constraint_stakeholder(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, external_diplomatic_powers, observer,
    powerful, generational, arbitrage, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, urban_westernizing_elites).
narrative_ontology:fixing_cost_class(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Aligns public timekeeping and status markers so that taxation, legal records, military mobilization, and diplomacy can use shared standards, and gives the state a public identity that external powers can recognize.
% TRANSFER_FUNCTION: Moves compliance costs (fines, forced purchases, lost ritual standing, and exclusion from office) from rural and clerical populations toward the state treasury and toward urban elites who convert the new markers into offices and status.
% ABSENT_VOICES: Rural households and lower clergy have no deliberative seat; their objections enter the record only through petitions and court files mediated by officials. If present, they would argue that the state's external credibility is being purchased with their labor and standing.
% DISAPPEARANCE_RATIONALE: Without the mandates and their enforcement, the administrative calendar would revert to competing local reckonings, diplomatic and commercial records would lose a shared standard, and the urban elite coalition that built its position on the new markers would lose its status anchor; hybrid practices would quickly become open practice again.
% FOUNDING_PROBLEM: Pre-modern states faced fragmented local timekeeping and unrecognizable public markers that raised the cost of taxation, military coordination, legal record-keeping, and diplomatic recognition.
% FOUNDING_PROBLEM_CORROBORATION: The reform administration attests that the problem is still live, citing external recognition and administrative efficiency. Outside the beneficiary set, provincial petition registers and clerical petitions document the costs, and comparative historians of state formation read the record as partial displacement with persistent hybrid practice. No direct attestation from rural populations enters the official record except through intermediaries.
narrative_ontology:disappearance_verdict(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, world_rearranges).
narrative_ontology:founding_problem_status(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimacy_of_imposed_practice__hybrid_scaffolding_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimacy_of_imposed_practice__hybrid_scaffolding_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.60: the transfer is real and concentrated on rural and clerical seats, but partial displacement leaves much practice intact and the calendar coordination genuinely lowers transaction costs across the administration. Suppression is 0.72: penalties, confiscation, exile, and the state's grip on office make noncompliance costly, though enforcement is uneven and local officials accommodate. Theater is 0.40: the civilizing discourse has real effects on elite adoption but increasingly outruns the reach of the scaffolding. Accessibility collapse is 0.40: private and hybrid alternatives persist and the ideological frame is contestable. Resistance is 0.65: petitions, riots, passive noncompliance, and clerical opposition recur. The measurement series run on one shared grid (0, 8, 16, 24, 32, 40): extraction rises with enforcement capacity, peaks as the program matures, and declines slightly as hybrid accommodation stabilizes; theater rises as the discourse institutionalizes and then plateaus; suppression shows an enforcement ratchet followed by decay as normalization and fiscal limits reduce the marginal return to coercion. The word scaffolding in the reading's name names a mechanism, not a sunset clause; the arrangement has no declared termination, so the authored type is tangled rope rather than scaffold.
 *
 * PERSPECTIVAL GAP:
 *   From the administration's seat the arrangement is a coordination achievement with a residual enforcement problem; from the urban elite seat it is an opportunity structure that converts markers into offices; from the rural seat it is a coerced transfer whose promised benefits are delivered through institutions one cannot access; from the clerical seat it is a jurisdictional loss dressed as reform. The engine computes these seat differences from power and exit data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Urban westernizing elites are declared beneficiaries: they collect status and offices and can move within the system, so their directionality sits near the beneficiary end. Rural populations and traditional religious authorities are declared victims and hold payer roles: they bear the costs and are constrained by geography, status, and the state's monopoly on office, so their directionality sits near the target end. The reform administration is the agenda setter rather than a declared beneficiary or victim; its relationship is mixed because its legitimacy depends on the program's perceived success. External diplomatic powers observe and can exit, so they are neither coordinated nor extracted from.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was shared administrative time and recognizable public markers. That problem is substantially solved for record-keeping and diplomacy while the arrangement persists as a marker of elite standing and as an instrument of provincial discipline. If the mandate is dead but the world would rearrange without it, that is the capture signature the R5 mismatch check reads. Tangled rope keeps both facts visible: the coordination function is real, and the asymmetric incidence of the costs is not explained by coordination alone.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between this hybrid-scaffolding reading and its sibling readings actually sit?',
    'Compare the three readings'' structural data: the exogenous reading locates legitimacy in decree authority, the endogenous reading in bottom-up internalization, and this reading in scaffolded elite modeling plus ideological framing.',
    'If the siblings differ only in emphasis, the kernel is one constraint with an observer axis; if they differ in beneficiary/victim structure and epsilon, they are separate constraints as modeled here.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer structure: this is one reading (hybrid_scaffolding_reading) of kernel legitimacy_of_imposed_practice; the readings differ on the mechanism of legitimation.').

omega_variable(
    internalization_depth,
    'Does ideological messaging produce genuine quasi-endogenous pull, or only strategic public compliance?',
    'Observe private practice after penalties lapse: if mandated markers persist, internalization is real; if practice reverts to hybrid or prior forms, the pull was shallow.',
    'Deep internalization would move the constraint toward rope; shallow compliance keeps it tangled rope for the elite seats and snare-like for the rural seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(internalization_depth, empirical, 'Whether the quasi-endogenous pull is internalization or public compliance.').

omega_variable(
    scaffolding_incidence,
    'Is the scaffolding (schools, press, elite honors) a genuine coordination investment or a transfer to urban elites?',
    'Trace the incidence of the scaffolding budget and the returns to elite status, comparing rural service provision with urban.',
    'If the scaffolding is mostly elite transfer, the beneficiary structure dominates the coordination function and the extraction reading strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scaffolding_incidence, empirical, 'Whether the scaffolding is coordination infrastructure or elite capture.').

omega_variable(
    domain_heterogeneity,
    'Is the epsilon of this constraint homogeneous across the domains it governs, such as calendar and dress?',
    'Measure compliance and enforcement cost separately by domain: the calendar mandate without scaffolding shows different extraction than the scaffolded dress mandate.',
    'If the domains differ substantially, the program is a family of constraints rather than one, and this story covers only the scaffolded component.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(domain_heterogeneity, conceptual, 'Whether the imposed-practice program is one constraint or a family across domains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(legi_tr_t8, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, theater_ratio, 8, 0.3).
narrative_ontology:measurement(legi_tr_t16, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, theater_ratio, 16, 0.38).
narrative_ontology:measurement(legi_tr_t24, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, theater_ratio, 24, 0.45).
narrative_ontology:measurement(legi_tr_t32, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, theater_ratio, 32, 0.43).
narrative_ontology:measurement(legi_tr_t40, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, theater_ratio, 40, 0.4).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(legi_be_t8, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, base_extractiveness, 8, 0.55).
narrative_ontology:measurement(legi_be_t16, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, base_extractiveness, 16, 0.62).
narrative_ontology:measurement(legi_be_t24, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, base_extractiveness, 24, 0.65).
narrative_ontology:measurement(legi_be_t32, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, base_extractiveness, 32, 0.63).
narrative_ontology:measurement(legi_be_t40, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, base_extractiveness, 40, 0.6).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t0, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(legi_su_t8, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, suppression_requirement, 8, 0.65).
narrative_ontology:measurement(legi_su_t16, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, suppression_requirement, 16, 0.78).
narrative_ontology:measurement(legi_su_t24, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, suppression_requirement, 24, 0.82).
narrative_ontology:measurement(legi_su_t32, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, suppression_requirement, 32, 0.76).
narrative_ontology:measurement(legi_su_t40, legitimacy_of_imposed_practice__hybrid_scaffolding_reading, suppression_requirement, 40, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, identity_coordination).
narrative_ontology:affects_constraint(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, legitimacy_of_imposed_practice__exogenous_override_reading).
narrative_ontology:affects_constraint(legitimacy_of_imposed_practice__hybrid_scaffolding_reading, legitimacy_of_imposed_practice__endogenous_climb_reading).

% DUAL FORMULATION NOTE:
% The kernel decomposes into three readings of the same legitimacy question: pure decree (exogenous), pure climb (endogenous), and hybrid scaffolding (this story). Each reading has its own epsilon, beneficiary/victim structure, and type; they are linked rather than merged because the readings disagree about the mechanism of legitimation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
