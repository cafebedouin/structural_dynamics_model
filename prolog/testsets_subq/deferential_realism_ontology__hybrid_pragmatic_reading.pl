% ============================================================================
% CONSTRAINT STORY: deferential_realism_ontology__hybrid_pragmatic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_deferential_realism_ontology__hybrid_pragmatic_reading, []).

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
 *   constraint_id: deferential_realism_ontology__hybrid_pragmatic_reading
 *   human_readable: Deferential Realism Constraint Typology (Hybrid Pragmatic Reading)
 *   domain: epistemology/normative_theory/institutional_design
 *
 * SUMMARY:
 *   The deferential realism constraint typology sorts arrangements into six
 *   types. Read through the hybrid pragmatic reading, the typology is
 *   stratified: a fixed core grounded in physical and coordination
 *   constraints whose classifications are stable across interpretive
 *   communities, and a contested periphery whose classifications depend on
 *   normative judgments about which beneficiaries are legitimate. The
 *   typology is carried by architects who adjudicate verdicts, analysts who
 *   apply it, policy actors who convert verdicts into interventions,
 *   institutions sorted on the periphery, critics excluded from the
 *   procedure, and meta-methodologists who measure agreement. This reading is
 *   authored as a tangled rope: genuine coordination (a shared diagnostic
 *   vocabulary with a stable core) runs through the same structure that
 *   concentrates verdict authority over the classified parties and requires
 *   active adjudication to hold. The claimed type is authored from the
 *   reading's structural position and the metrics from its observed
 *   operation; they are independent facts and the engine measures the
 *   divergence.
 *
 * KEY AGENTS:
 *   - framework_architects: agenda setter (institutional power / constrained exit) - administer the typology and collect the authority rent of verdicts
 *   - applied_analysts: primary beneficiary of the shared vocabulary (moderate / mobile) - gain comparability and can leave for rival frameworks
 *   - policy_reformers: beneficiary (organized / constrained) - convert verdicts into regulatory justification
 *   - peripherally_classified_institutions: primary target (institutional / constrained) - cannot exit being classified; their beneficiary legitimacy is judged by others
 *   - normative_critics: excluded (moderate / constrained) - contest the normative character of peripheral verdicts without a seat
 *   - meta_methodologists: analytical observer (analytical / analytical) - measure agreement across interpretive communities
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(deferential_realism_ontology__hybrid_pragmatic_reading, 0.52).
domain_priors:suppression_score(deferential_realism_ontology__hybrid_pragmatic_reading, 0.45).
domain_priors:theater_ratio(deferential_realism_ontology__hybrid_pragmatic_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(deferential_realism_ontology__hybrid_pragmatic_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(deferential_realism_ontology__hybrid_pragmatic_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(deferential_realism_ontology__hybrid_pragmatic_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(deferential_realism_ontology__hybrid_pragmatic_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(deferential_realism_ontology__hybrid_pragmatic_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(deferential_realism_ontology__hybrid_pragmatic_reading, tangled_rope).
narrative_ontology:human_readable(deferential_realism_ontology__hybrid_pragmatic_reading, "Deferential Realism Constraint Typology (Hybrid Pragmatic Reading)").
narrative_ontology:topic_domain(deferential_realism_ontology__hybrid_pragmatic_reading, "epistemology/normative_theory/institutional_design").

domain_priors:requires_active_enforcement(deferential_realism_ontology__hybrid_pragmatic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(deferential_realism_ontology__hybrid_pragmatic_reading, '1917f0cb-1c81-4db9-974f-269b8d269d80').
narrative_ontology:cs_kernel_codification('1917f0cb-1c81-4db9-974f-269b8d269d80', formalized).
narrative_ontology:cs_authority_grounding('1917f0cb-1c81-4db9-974f-269b8d269d80', practice).
narrative_ontology:cs_interpretation_layer_present('1917f0cb-1c81-4db9-974f-269b8d269d80').
narrative_ontology:cs_reading_relation('1917f0cb-1c81-4db9-974f-269b8d269d80', deferential_realism_ontology__immutable_diagnostic_reading, influences).
narrative_ontology:cs_reading_relation('1917f0cb-1c81-4db9-974f-269b8d269d80', deferential_realism_ontology__rhetorical_scaffold_reading, coexists_with).
narrative_ontology:cs_axiom('1917f0cb-1c81-4db9-974f-269b8d269d80', foundational, observational_core_fixed_by_physical_and_coordination_facts).
narrative_ontology:cs_axiom_status(observational_core_fixed_by_physical_and_coordination_facts, holdable).
narrative_ontology:cs_axiom_grounding('1917f0cb-1c81-4db9-974f-269b8d269d80', observational_core_fixed_by_physical_and_coordination_facts, empirically_contingent).
narrative_ontology:cs_axiom('1917f0cb-1c81-4db9-974f-269b8d269d80', foundational, peripheral_verdicts_require_beneficiary_legitimacy_judgment).
narrative_ontology:cs_axiom_status(peripheral_verdicts_require_beneficiary_legitimacy_judgment, holdable).
narrative_ontology:cs_axiom_grounding('1917f0cb-1c81-4db9-974f-269b8d269d80', peripheral_verdicts_require_beneficiary_legitimacy_judgment, deontological).
narrative_ontology:cs_reference_frame('1917f0cb-1c81-4db9-974f-269b8d269d80', stratified_typology_with_observational_core).
narrative_ontology:cs_drift_state('1917f0cb-1c81-4db9-974f-269b8d269d80', contemporary_meta_analytic_practice, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('1917f0cb-1c81-4db9-974f-269b8d269d80', '').
narrative_ontology:cs_kernel_id(deferential_realism_ontology__hybrid_pragmatic_reading, deferential_realism_ontology).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(deferential_realism_ontology__hybrid_pragmatic_reading, framework_architects).
narrative_ontology:constraint_beneficiary(deferential_realism_ontology__hybrid_pragmatic_reading, applied_analysts).
narrative_ontology:constraint_beneficiary(deferential_realism_ontology__hybrid_pragmatic_reading, policy_reformers).
narrative_ontology:constraint_victim(deferential_realism_ontology__hybrid_pragmatic_reading, peripherally_classified_institutions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Define the six-type vocabulary, write the structural criteria, and adjudicate disputed classifications. Their authority rests on the typology's technical presentation; they can revise definitions but are publicly committed to the framework's coherence, so exit from its commitments would cost them the standing the framework gives them. The authority rent of issuing verdicts accrues here.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__hybrid_pragmatic_reading, framework_architects, agenda_setter,
    institutional, generational, constrained, global).

% Use the vocabulary to diagnose arrangements in their own domains. They gain a shared language, comparability with analyses elsewhere, and a claim to rigor; they can move to rival frameworks (institutional economics, regulation theory, critical political economy) at the cost of losing this community's audience. The benefit is real but not concentrated, and their exit is relatively open.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__hybrid_pragmatic_reading, applied_analysts, beneficiary,
    moderate, biographical, mobile, national).

% Convert classification verdicts into justifications for intervention: a finding that an arrangement is pure extraction supports regulation, litigation, or legislation. They benefit from the typology's authority to translate a political judgment into a technical one, and they are constrained by which verdicts the analysts will certify.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__hybrid_pragmatic_reading, policy_reformers, beneficiary,
    organized, biographical, constrained, national).

% Their arrangements are sorted on the contested periphery: whether their beneficiaries count as legitimate determines whether the arrangement reads as coordination with unequal gains or as extraction. They cannot opt out of being classified; they can contest the beneficiary list, but the verdict is issued by the analysts. Legitimacy, careers, and regulatory exposure ride on the outcome.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__hybrid_pragmatic_reading, peripherally_classified_institutions, payer,
    institutional, generational, constrained, national).

% Argue that 'legitimate beneficiary' is itself a political determination and that peripheral verdicts encode the analyst's normative commitments. They are not seated in the classification procedure; their objections are treated as commentary on the framework rather than as inputs to the verdict.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__hybrid_pragmatic_reading, normative_critics, excluded,
    moderate, biographical, constrained, national).

% Study whether classifications agree across interpretive communities. They find the core stable and the periphery unstable; they neither collect from nor bear the costs of the verdicts, and their evidence is cited by both the architects and the critics.
narrative_ontology:constraint_stakeholder(deferential_realism_ontology__hybrid_pragmatic_reading, meta_methodologists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(deferential_realism_ontology__hybrid_pragmatic_reading, framework_architects).
narrative_ontology:fixing_cost_class(deferential_realism_ontology__hybrid_pragmatic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, comparable vocabulary for distinguishing arrangements that are physically or logically fixed from those that are pure coordination and those that mix coordination with extraction, so analysts across domains can describe heterogeneous constraints on common structural dimensions.
% TRANSFER_FUNCTION: Moves classificatory authority and legitimacy: analysts and architects convert normative judgments about which beneficiaries are legitimate into structural verdicts, which transfer legitimacy toward or away from the classified arrangement and its beneficiaries, and which policy actors then convert into regulatory justification.
% ABSENT_VOICES: The institutions sorted on the contested periphery have no seat at the verdict, and critics who hold that 'legitimate beneficiary' is a political determination are treated as commentary rather than input; both would contest the beneficiary list and the type verdict if the procedure had a place for them.
% DISAPPEARANCE_RATIONALE: For the fixed core, disappearance would change vocabulary only: the physical and coordination constraints classified there persist regardless. For the contested periphery, disappearance would rearrange who can claim what about the classified arrangements: verdicts that currently carry technical authority would revert to open political dispute. The parties dispute which region dominates, so the verdict is contested.
% FOUNDING_PROBLEM: Constraint analysis needed a way to distinguish genuine coordination from extraction in heterogeneous institutional arrangements without collapsing every case into either pure function or pure domination, and without losing comparability across domains.
% FOUNDING_PROBLEM_CORROBORATION: Meta-methodologists outside the beneficiary set attest the problem is live by measuring low inter-community agreement on peripheral classifications; normative critics attest it is live by arguing that beneficiary legitimacy remains unresolved. The architects attest it too, but their attestation is not independent of the framework's authority.
narrative_ontology:disappearance_verdict(deferential_realism_ontology__hybrid_pragmatic_reading, contested).
narrative_ontology:founding_problem_status(deferential_realism_ontology__hybrid_pragmatic_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(deferential_realism_ontology__hybrid_pragmatic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(deferential_realism_ontology__hybrid_pragmatic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(deferential_realism_ontology__hybrid_pragmatic_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(deferential_realism_ontology__hybrid_pragmatic_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(deferential_realism_ontology__hybrid_pragmatic_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(deferential_realism_ontology__hybrid_pragmatic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.52: the core genuinely coordinates, but peripheral verdicts carry legitimacy, regulatory, and career consequences for classified parties, and the authority to issue them is concentrated. Suppression is 0.45 (medium): the vocabulary's authority is maintained through adjudication, publication gatekeeping, and the technical framing of normative judgments, while rival frameworks remain available. Theater is 0.30: the diagnostic work is real, but part of the taxonomic activity is ceremonial relative to the contested judgments it formalizes. Accessibility collapse 0.42 and resistance 0.50 reflect an openly contested periphery: alternatives persist and dissenters actively contest peripheral verdicts. The temporal series run on one shared grid so every metric is authored at every time point.
 *
 * PERSPECTIVAL GAP:
 *   From the architects' seat the typology is coordination they built and maintain, and the periphery's contest is a sign of intellectual honesty. From the classified institutions' seat the same procedure is an unaccountable verdict: their beneficiaries are judged legitimate or extractive by parties they cannot cross-examine. From the excluded critics' seat the procedure's technical framing is the extraction. The engine computes these divergences from power, exit, and role; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Architects sit near the beneficiary end: they hold adjudication authority and collect the authority rent, with constrained exit into the framework's commitments. Applied analysts also sit beneficiary-side but more weakly: they gain comparability and credibility with mobile exit to rival frameworks. Policy reformers benefit but are constrained, since they depend on verdicts the analysts will certify. Classified institutions sit near the target end: constrained exit, generational exposure, and no control over the beneficiary judgment that determines their verdict. Critics are excluded rather than placed: they bear the cost of exclusion without a seat that would register it. Meta-methodologists sit analytical: they neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem of separating coordination from extraction remains live, so mandatrophy is not declared. The risk this framework faces is peripheral mandatrophy: technical adjudication persisting after the normative character of the judgment is exposed, with the verdict procedure maintained because the architects' authority depends on it. This is not authored as a piton because the core coordination function is real and the beneficiaries actively maintain it; it is a tangled rope whose extraction sits in the periphery. Fixing cost is prohibitive because the fix - seating classified parties and marking verdicts as normative - would move classification disputes into a forum the architects do not control, while the benefit of fixing is diffuse.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_and_sibling_delta,
    'This constraint is the hybrid_pragmatic_reading of the deferential_realism_ontology kernel; what would each sibling reading change structurally if adopted?',
    'Compare the three compiled readings on the shared referent. Adopting the immutable_diagnostic_reading would make peripheral epsilon observational and correctable, collapsing the normative-judgment dependency into measurement error. Adopting the rhetorical_scaffold_reading would make the whole typology''s epsilon normative, collapsing the fixed core into persuasive vocabulary. Inter-community agreement data on core and peripheral classifications locates where the disagreement actually sits.',
    'If the sibling readings differ only in epsilon magnitude on the same referent, the kernel is one constraint read three ways; if they differ in beneficiary or victim structure, they are different constraints and must stay separate stories linked by network edges.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_and_sibling_delta, conceptual, 'Structural delta between this reading and its sibling readings of the ontology kernel.').

omega_variable(
    periphery_boundary_location,
    'Where exactly does the observational core end and the normatively judged periphery begin?',
    'Measure inter-community agreement per type: high agreement on mountains and ropes, disagreement on tangled ropes and snares, with targeted contestation of core classifications by motivated communities to test whether core stability is observational or merely uncontested.',
    'If agreement is high even on the periphery, the boundary moves outward and this reading converges on the immutable diagnostic reading; if it collapses for the core, it converges on the rhetorical scaffold reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(periphery_boundary_location, empirical, 'Location of the boundary between observational core and normatively judged periphery.').

omega_variable(
    core_stability_cause,
    'Is the core''s stability across interpretive communities evidence of observational grounding, or merely of disinterest in contesting it?',
    'Targeted contestation attempts on mountain and rope classifications by communities with incentives to dispute them; if contested and still stable, the core is observational.',
    'If the core is stable only by neglect, the fixed-core premise weakens and this reading drifts toward the rhetorical scaffold reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(core_stability_cause, empirical, 'Whether core stability reflects observational grounding or neglect.').

omega_variable(
    legitimate_beneficiary_standing,
    'Who has standing to determine whether a beneficiary is legitimate when a peripheral verdict is issued?',
    'Seat the classified parties in the classification procedure and compare verdicts with analyst-only determination.',
    'If verdicts change when classified parties are seated, the periphery''s extraction is procedural (excluded voice) rather than merely interpretive, and the suppression measure is a lower bound.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(legitimate_beneficiary_standing, preference, 'Standing to determine beneficiary legitimacy in peripheral verdicts.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(deferential_realism_ontology__hybrid_pragmatic_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(defe_tr_t0, deferential_realism_ontology__hybrid_pragmatic_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(defe_tr_t4, deferential_realism_ontology__hybrid_pragmatic_reading, theater_ratio, 4, 0.15).
narrative_ontology:measurement(defe_tr_t8, deferential_realism_ontology__hybrid_pragmatic_reading, theater_ratio, 8, 0.19).
narrative_ontology:measurement(defe_tr_t12, deferential_realism_ontology__hybrid_pragmatic_reading, theater_ratio, 12, 0.22).
narrative_ontology:measurement(defe_tr_t16, deferential_realism_ontology__hybrid_pragmatic_reading, theater_ratio, 16, 0.25).
narrative_ontology:measurement(defe_tr_t20, deferential_realism_ontology__hybrid_pragmatic_reading, theater_ratio, 20, 0.28).
narrative_ontology:measurement(defe_tr_t24, deferential_realism_ontology__hybrid_pragmatic_reading, theater_ratio, 24, 0.3).

% Extraction over time
narrative_ontology:measurement(defe_be_t0, deferential_realism_ontology__hybrid_pragmatic_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(defe_be_t4, deferential_realism_ontology__hybrid_pragmatic_reading, base_extractiveness, 4, 0.33).
narrative_ontology:measurement(defe_be_t8, deferential_realism_ontology__hybrid_pragmatic_reading, base_extractiveness, 8, 0.38).
narrative_ontology:measurement(defe_be_t12, deferential_realism_ontology__hybrid_pragmatic_reading, base_extractiveness, 12, 0.42).
narrative_ontology:measurement(defe_be_t16, deferential_realism_ontology__hybrid_pragmatic_reading, base_extractiveness, 16, 0.46).
narrative_ontology:measurement(defe_be_t20, deferential_realism_ontology__hybrid_pragmatic_reading, base_extractiveness, 20, 0.49).
narrative_ontology:measurement(defe_be_t24, deferential_realism_ontology__hybrid_pragmatic_reading, base_extractiveness, 24, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(defe_su_t0, deferential_realism_ontology__hybrid_pragmatic_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(defe_su_t4, deferential_realism_ontology__hybrid_pragmatic_reading, suppression_requirement, 4, 0.33).
narrative_ontology:measurement(defe_su_t8, deferential_realism_ontology__hybrid_pragmatic_reading, suppression_requirement, 8, 0.36).
narrative_ontology:measurement(defe_su_t12, deferential_realism_ontology__hybrid_pragmatic_reading, suppression_requirement, 12, 0.39).
narrative_ontology:measurement(defe_su_t16, deferential_realism_ontology__hybrid_pragmatic_reading, suppression_requirement, 16, 0.41).
narrative_ontology:measurement(defe_su_t20, deferential_realism_ontology__hybrid_pragmatic_reading, suppression_requirement, 20, 0.43).
narrative_ontology:measurement(defe_su_t24, deferential_realism_ontology__hybrid_pragmatic_reading, suppression_requirement, 24, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(deferential_realism_ontology__hybrid_pragmatic_reading, information_standard).
narrative_ontology:affects_constraint(deferential_realism_ontology__hybrid_pragmatic_reading, deferential_realism_ontology__immutable_diagnostic_reading).
narrative_ontology:affects_constraint(deferential_realism_ontology__hybrid_pragmatic_reading, deferential_realism_ontology__rhetorical_scaffold_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the deferential_realism_ontology kernel. All three readings share the same referent - the standing typology - but author different epsilon by their own lights: the immutable diagnostic reading treats peripheral epsilon as observational, the rhetorical scaffold reading treats the whole typology's epsilon as normative, and this hybrid pragmatic reading splits epsilon by region (observational core, constructed periphery). The readings are separate stories because their epsilon values and beneficiary structures differ; they are linked here rather than merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
