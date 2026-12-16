% ============================================================================
% CONSTRAINT STORY: imposition_mechanism_kernel__exogenous_override_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_imposition_mechanism_kernel__exogenous_override_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: imposition_mechanism_kernel__exogenous_override_reading
 *   human_readable: Coercive Imposition of Norms and Violence-Grounded Legitimacy
 *   domain: sociological/political/historical
 *
 * SUMMARY:
 *   This constraint is one reading of the imposition-mechanism kernel: how a
 *   new normative order comes to bind a population. Under the
 *   exogenous-override reading, the order binds because a coercive apparatus
 *   imposes it and can punish refusal; whatever acceptance later appears is
 *   downstream of enforcement rather than its source, and the legitimacy
 *   claimed is grounded in the monopoly on violence rather than in cultural
 *   consent. It is the Weberian-Tillyan account of state formation in its
 *   sharpest form: the state is a protection arrangement whose authority
 *   rests on force, and whose normative claims are administered by the same
 *   apparatus that administers the force. The seats the arrangement actually
 *   creates are an apparatus, a ruling coalition, the officials who apply the
 *   norms, ordinary subjects, dissenting subjects whose norms are overridden,
 *   displaced cultural authorities, and outside analysts. Metrics are
 *   authored from the reading's own picture and not tuned to a category:
 *   substantial extraction, high suppression, moderate and rising theater,
 *   and real but subordinated resistance.
 *
 * KEY AGENTS:
 *   - coercive_state_apparatus: institutional power, arbitrage position - administers and enforces the imposed order
 *   - ruling_coalition: powerful, mobile - collects the surplus the order distributes
 *   - enforcement_officials: organized, constrained - apply the norms and bear their costs
 *   - ordinary_subjects: moderate, constrained - receive order and pay compliance
 *   - dissenting_subjects: powerless, trapped - their own norms are overridden
 *   - traditional_cultural_authority: organized, constrained - displaced and excluded from rule-making
 *   - comparative_historical_sociologists: analytical - read the mechanism from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(imposition_mechanism_kernel__exogenous_override_reading, 0.68).
domain_priors:suppression_score(imposition_mechanism_kernel__exogenous_override_reading, 0.85).
domain_priors:theater_ratio(imposition_mechanism_kernel__exogenous_override_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(imposition_mechanism_kernel__exogenous_override_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(imposition_mechanism_kernel__exogenous_override_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(imposition_mechanism_kernel__exogenous_override_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(imposition_mechanism_kernel__exogenous_override_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(imposition_mechanism_kernel__exogenous_override_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(imposition_mechanism_kernel__exogenous_override_reading, tangled_rope).
narrative_ontology:human_readable(imposition_mechanism_kernel__exogenous_override_reading, "Coercive Imposition of Norms and Violence-Grounded Legitimacy").
narrative_ontology:topic_domain(imposition_mechanism_kernel__exogenous_override_reading, "sociological/political/historical").

domain_priors:requires_active_enforcement(imposition_mechanism_kernel__exogenous_override_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(imposition_mechanism_kernel__exogenous_override_reading, 'c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5').
narrative_ontology:cs_kernel_codification('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', formalized).
narrative_ontology:cs_authority_grounding('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', extraction).
narrative_ontology:cs_interpretation_layer_present('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5').
narrative_ontology:cs_reading_relation('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', imposition_mechanism_kernel__endogenous_climb_reading, forecloses).
narrative_ontology:cs_reading_relation('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', imposition_mechanism_kernel__hybrid_legitimation_reading, coexists_with).
narrative_ontology:cs_axiom('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', foundational, coercive_monopoly_grounds_normative_order).
narrative_ontology:cs_axiom_status(coercive_monopoly_grounds_normative_order, holdable).
narrative_ontology:cs_axiom_grounding('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', coercive_monopoly_grounds_normative_order, empirically_contingent).
narrative_ontology:cs_axiom('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', secondary, compliance_is_conditional_on_monitoring).
narrative_ontology:cs_axiom_status(compliance_is_conditional_on_monitoring, holdable).
narrative_ontology:cs_axiom_grounding('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', compliance_is_conditional_on_monitoring, empirically_contingent).
narrative_ontology:cs_reference_frame('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', coercive_imposition_baseline).
narrative_ontology:cs_drift_state('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', contemporary_consent_discourse, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('c9ea90e4-00a6-4dd1-bceb-edd7fcd5d9d5', '').
narrative_ontology:cs_kernel_id(imposition_mechanism_kernel__exogenous_override_reading, imposition_mechanism_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(imposition_mechanism_kernel__exogenous_override_reading, ruling_coalition).
narrative_ontology:constraint_beneficiary(imposition_mechanism_kernel__exogenous_override_reading, ordinary_subjects).
narrative_ontology:constraint_victim(imposition_mechanism_kernel__exogenous_override_reading, dissenting_subjects).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(imposition_mechanism_kernel__exogenous_override_reading, enforcement_officials).
narrative_ontology:constraint_victim(imposition_mechanism_kernel__exogenous_override_reading, ordinary_subjects).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The administrative, judicial and military machine that writes the rules, staffs the courts, polices the population and punishes refusal. It pays the costs of enforcement and receives the compliance, tax and labor that enforcement makes collectable. Its position is arbitrage rather than exit: it can change the legal form, the level of enforcement or the jurisdiction's internal allocation without leaving the field.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__exogenous_override_reading, coercive_state_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).

% The political elite whose tenure depends on the normative order the apparatus enforces. It collects the surplus (office, land, contracts, patronage) that state-enforced norms distribute to those who wrote them. Its members can move assets and households across jurisdictions, so they receive the order's benefits while bearing little of its costs.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__exogenous_override_reading, ruling_coalition, beneficiary,
    powerful, biographical, mobile, national).

% Police, judges, clerks, soldiers and clergy who apply the imposed norms to other people. They are salaried and disciplined, they bear the moral and physical cost of coercing neighbors, and they are themselves subject to the hierarchy they enforce. Leaving the career does not leave the jurisdiction or the rules.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__exogenous_override_reading, enforcement_officials, agenda_setter,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(imposition_mechanism_kernel__exogenous_override_reading, enforcement_officials, payer).

% People who live inside the territory and mostly comply. They receive the order the arrangement produces (predictable rules, courts, some protection from private violence) and they pay for it (tax, conscription, restrictions on practice, the effort of compliance). Their option set is bounded by what the state permits; changing jurisdiction is possible for some and out of reach for most.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__exogenous_override_reading, ordinary_subjects, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(imposition_mechanism_kernel__exogenous_override_reading, ordinary_subjects, payer).

% People whose own norms, religion, language or customary law are overridden by the imposed order. They are watched, fined, jailed or worse when they keep doing what they were doing before. They cannot leave the territory, and they cannot abandon the norm without abandoning their community, which is what makes the position trapped rather than merely constrained.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__exogenous_override_reading, dissenting_subjects, payer,
    powerless, biographical, trapped, national).

% Clergy, elders, guilds and local notables whose norms the imposed order displaces. They have something to say about what makes an order legitimate, and they sometimes say it, but they are not in the room where the rules are made; they are either folded into ceremonial roles or removed. Their standing is organized, but their access is constrained.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__exogenous_override_reading, traditional_cultural_authority, excluded,
    organized, generational, constrained, national).

% Analysts who compare state-formation cases and read the arrangement from outside. They take no surplus and bear no compliance cost from this particular state. They assess the mechanism against the historical record of European absolutism, imperial China, post-colonial states and stateless societies, and they disagree with one another about which reading the record supports.
narrative_ontology:constraint_stakeholder(imposition_mechanism_kernel__exogenous_override_reading, comparative_historical_sociologists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(imposition_mechanism_kernel__exogenous_override_reading, ruling_coalition).
narrative_ontology:fixing_cost_class(imposition_mechanism_kernel__exogenous_override_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides impersonal, territory-wide rules and their adjudication where no shared kinship or customary authority reaches: protection from private violence, enforcement of contracts between strangers, and a single decision procedure for disputes. Any large-scale society has to solve this somehow.
% TRANSFER_FUNCTION: Moves compliance, tax, labor and deference from the subject population to the ruling coalition and the apparatus, and moves normative authority from traditional cultural authorities to the state. The transfer is legible as the gap between what enforcement costs and what it collects.
% ABSENT_VOICES: Dissenting subjects and displaced cultural authorities would argue that the norm was not accepted but defeated, and that consent is inferred after the fact from silence. They are present in the population but absent from the record of legitimation, so the apparent consensus around the imposed order should be read with that provenance in mind.
% DISAPPEARANCE_RATIONALE: If the monopoly on violence vanished overnight, everything organized around it would reorganize within days: tax collection, courts, property titles, contracts, borders, schools, and the imposed norms themselves would be renegotiated by whoever could field force. Historical state collapses and stateless-society comparisons show the rearrangement is rapid and violent, not frictionless. Some norms would survive because people had internalized them; which ones is exactly the open question recorded in the compliance_without_monitoring omega.
% FOUNDING_PROBLEM: Normative fragmentation and insecurity: private vengeance, incompatible customary jurisdictions, and the absence of any adjudicator whose decisions bind strangers across a large territory.
% FOUNDING_PROBLEM_CORROBORATION: State officials and much of historical sociology (the war-making/state-making tradition) attest the problem as real and recurrent, citing civil war and raiding after collapse. Dissident and post-colonial historians attest a different reading: pacification is also the production of the disorder it claims to solve, since the same apparatus makes war and sells protection, and the security is not neutral between groups. No source outside the benefiting parties resolves the dispute.
narrative_ontology:disappearance_verdict(imposition_mechanism_kernel__exogenous_override_reading, world_rearranges).
narrative_ontology:founding_problem_status(imposition_mechanism_kernel__exogenous_override_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(imposition_mechanism_kernel__exogenous_override_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(imposition_mechanism_kernel__exogenous_override_reading, 'none', 1).
narrative_ontology:epsilon_provenance(imposition_mechanism_kernel__exogenous_override_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(imposition_mechanism_kernel__exogenous_override_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(imposition_mechanism_kernel__exogenous_override_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(imposition_mechanism_kernel__exogenous_override_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The scores follow the reading's own structure. Extractiveness is high (0.68) because the transfer is not incidental: tax, labor, deference and normative conformity move from subjects to the coalition and apparatus, and the rate is set by those who receive it. Suppression is higher (0.85) because persistence depends on active monitoring and punishment rather than on participants preferring the arrangement; the temporal series shows both rising across the interval as the apparatus professionalizes. Theater is moderate (0.42) and rising: the ceremonial, legal and symbolic work of legitimation grows faster than the enforcement capacity it justifies, which is the drift the measurements are meant to expose, but enforcement is not merely theatrical, so the ratio stays far below the range where the arrangement would be mostly performance. Accessibility collapse (0.62) is substantial but incomplete: internal exit is impossible for most, external exit is possible for some, and normative alternatives survive underground. Resistance (0.55) is real and persistent rather than vestigial. All three temporal metrics share one time grid (0, 5, 10, 15, 20, 25, 30), so no value is back-filled from a different series.
 *
 * PERSPECTIVAL GAP:
 *   The agenda-setter seat and the payer seat should compute differently, and the structural data are built to let them. From the apparatus, the arrangement is order provision under difficult conditions: rules are made, disputes settled, violence between subjects reduced. From the dissenting seat, the same acts are the price of keeping a norm that was never accepted, and the order is someone else's order imposed on a community that had its own. Ordinary subjects sit in between and are the most interesting seat: they receive real coordination and pay real costs, so treating them as pure beneficiaries would misdescribe them. The gap is not a disagreement about the facts; it is the same facts landing differently depending on where a seat stands relative to the force.
 *
 * DIRECTIONALITY LOGIC:
 *   The ruling coalition is the structural beneficiary: it collects the surplus and can move across jurisdictions (mobile). Ordinary subjects are declared beneficiaries because the coordination function reaches them, but their exit is constrained and they carry compliance costs, so their netted direction is closer to symmetric than the array alone suggests - an open question recorded in the omegas rather than resolved by an override. Dissenting subjects are the target seat: their own norms are overridden, they cannot leave the jurisdiction, and they are monitored, so d sits near the full-target end. The apparatus itself is not a pure beneficiary: it administers and pays for enforcement, and its arbitrage position lets it change legal form rather than leave. An explicit override therefore places the institutional seat at d = 0.30, correcting a derivation that would read an administrator with no declared victim or beneficiary role as closer to full subsidy than the enforcement costs warrant.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination with extraction riding on it (tangled rope) or extraction with a coordination story as cover (snare), and the difference matters for what reform could achieve. The evidence for the coordination component is the impersonal order: contracts between strangers, courts, pacification that even dissidents rely on when they are not the target. The evidence for the extraction component is that persistence depends on monitoring and punishment, that exits are suppressed, and that the beneficiaries set the rate. Tangled rope records both rather than resolving the dispute by fiat. A piton verdict would be wrong because the apparatus is not inert - it actively renews itself. A pure rope verdict would be wrong because the coordination is not what keeps the arrangement in place. The genealogy interview (founding_problem_status = contested) is deliberately left unresolved: the founding problem of insecurity is attested by the record of state collapse, and its manufacture by the same apparatus is attested by dissident and post-colonial accounts.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Is the binding force of new norms best read as exogenous override (this reading), endogenous climb, or hybrid symbolic transfer?',
    'Compare compliance trajectories across cases where the mandate preceded versus followed popular acceptance. The sibling stories imposition_mechanism_kernel__endogenous_climb_reading and imposition_mechanism_kernel__hybrid_legitimation_reading carry the alternative structural accounts of the same kernel.',
    'If the hybrid reading were adopted, part of the measured cost would be reattributed to symbolic authority transfer and institutional incentives rather than to coercive enforcement, lowering the suppression attributed to violence. If the climb reading were adopted, the direction of causation between acceptance and mandate would reverse, and the dissenting seat''s costs would be scored as transitional rather than structural.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Which reading of the imposition mechanism the evidence supports; the disagreement is located at the source-of-legitimacy premise, not at the enforcement facts.').

omega_variable(
    compliance_without_monitoring,
    'Does compliance survive the withdrawal of state monitoring?',
    'Natural experiments where enforcement capacity collapses (state collapse, occupation transitions, policing withdrawal) and observe whether the imposed norms persist in behavior.',
    'If compliance persists without monitoring, internalization is doing work this reading attributes to coercion, and effective extraction is lower than the base metrics suggest. If compliance collapses, the exogenous-override reading is supported and suppression is the dominant mechanism.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(compliance_without_monitoring, empirical, 'Whether imposed norms became accepted or were merely monitored.').

omega_variable(
    legitimacy_measurement_basis,
    'Is legitimacy measured by expressed belief, by delegation behavior, or by compliance under monitoring?',
    'Triangulate survey belief measures against behavioral compliance and against stated normative endorsement in settings where the costs of each differ.',
    'Different bases yield different suppression and extraction estimates: expressed-belief measures would understate coercion if consent is cheap talk, while behavioral measures would overstate it if internalized norms also drive behavior.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(legitimacy_measurement_basis, conceptual, 'Which observable counts as legitimacy, and whether the choice changes the classification.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(imposition_mechanism_kernel__exogenous_override_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(impo_tr_t0, imposition_mechanism_kernel__exogenous_override_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(impo_tr_t5, imposition_mechanism_kernel__exogenous_override_reading, theater_ratio, 5, 0.15).
narrative_ontology:measurement(impo_tr_t10, imposition_mechanism_kernel__exogenous_override_reading, theater_ratio, 10, 0.21).
narrative_ontology:measurement(impo_tr_t15, imposition_mechanism_kernel__exogenous_override_reading, theater_ratio, 15, 0.27).
narrative_ontology:measurement(impo_tr_t20, imposition_mechanism_kernel__exogenous_override_reading, theater_ratio, 20, 0.33).
narrative_ontology:measurement(impo_tr_t25, imposition_mechanism_kernel__exogenous_override_reading, theater_ratio, 25, 0.38).
narrative_ontology:measurement(impo_tr_t30, imposition_mechanism_kernel__exogenous_override_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(impo_be_t0, imposition_mechanism_kernel__exogenous_override_reading, base_extractiveness, 0, 0.48).
narrative_ontology:measurement(impo_be_t5, imposition_mechanism_kernel__exogenous_override_reading, base_extractiveness, 5, 0.52).
narrative_ontology:measurement(impo_be_t10, imposition_mechanism_kernel__exogenous_override_reading, base_extractiveness, 10, 0.57).
narrative_ontology:measurement(impo_be_t15, imposition_mechanism_kernel__exogenous_override_reading, base_extractiveness, 15, 0.61).
narrative_ontology:measurement(impo_be_t20, imposition_mechanism_kernel__exogenous_override_reading, base_extractiveness, 20, 0.64).
narrative_ontology:measurement(impo_be_t25, imposition_mechanism_kernel__exogenous_override_reading, base_extractiveness, 25, 0.66).
narrative_ontology:measurement(impo_be_t30, imposition_mechanism_kernel__exogenous_override_reading, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(impo_su_t0, imposition_mechanism_kernel__exogenous_override_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(impo_su_t5, imposition_mechanism_kernel__exogenous_override_reading, suppression_requirement, 5, 0.62).
narrative_ontology:measurement(impo_su_t10, imposition_mechanism_kernel__exogenous_override_reading, suppression_requirement, 10, 0.69).
narrative_ontology:measurement(impo_su_t15, imposition_mechanism_kernel__exogenous_override_reading, suppression_requirement, 15, 0.75).
narrative_ontology:measurement(impo_su_t20, imposition_mechanism_kernel__exogenous_override_reading, suppression_requirement, 20, 0.8).
narrative_ontology:measurement(impo_su_t25, imposition_mechanism_kernel__exogenous_override_reading, suppression_requirement, 25, 0.83).
narrative_ontology:measurement(impo_su_t30, imposition_mechanism_kernel__exogenous_override_reading, suppression_requirement, 30, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(imposition_mechanism_kernel__exogenous_override_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(imposition_mechanism_kernel__exogenous_override_reading, imposition_mechanism_kernel__endogenous_climb_reading).
narrative_ontology:affects_constraint(imposition_mechanism_kernel__exogenous_override_reading, imposition_mechanism_kernel__hybrid_legitimation_reading).

% DUAL FORMULATION NOTE:
% The imposition_mechanism_kernel is decomposed into three readings, each authored as a separate constraint with its own extractiveness, stakeholders and type, because the readings disagree about the source of binding force and therefore about who bears what. This story is the exogenous_override_reading. It links to the climb and hybrid readings because they are competing accounts of the same mechanism and because evidence for one is routinely cited on behalf of another (the climb reading cites cases of acceptance preceding mandate; this reading cites cases where the mandate came first and acceptance followed).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(imposition_mechanism_kernel__exogenous_override_reading, institutional, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
