% ============================================================================
% CONSTRAINT STORY: human_dignity_ai_governance__pluralist_pragmatic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_human_dignity_ai_governance__pluralist_pragmatic_reading, []).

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
 *   constraint_id: human_dignity_ai_governance__pluralist_pragmatic_reading
 *   human_readable: Pluralist-Pragmatic Reading of Human Dignity in AI Governance
 *   domain: theological_ethics/technology_governance/political_economy
 *
 * SUMMARY:
 *   A multilateral AI-governance framework claims legitimacy not from a
 *   shared conception of human dignity but from an overlapping consensus
 *   among traditions that disagree about what dignity is. The constraint is
 *   the negotiated standards regime itself: treaty text, multi-stakeholder
 *   consultations, and technical criteria that translate dignity-respecting
 *   AI into auditable requirements. This story is the pluralist-pragmatic
 *   reading: it treats dignity as a contested commitment, protects the
 *   procedural neutrality of the framework, and accepts the risk that
 *   consensus converges on the least ambitious common denominator. It is
 *   authored as tangled rope - a genuine coordination function (a
 *   cross-tradition language for safety, transparency, and accountability)
 *   running through an asymmetric structure (geopolitical weight and
 *   technical translation determine whose concerns become criteria). The
 *   claimed type and the metrics are independent authored facts: the metrics
 *   describe the arrangement's operation, not the reading's aspiration.
 *
 * KEY AGENTS:
 *   - multilateral_treaty_secretariat: agenda setter (institutional/constrained) - administers the consensus process and depends on the largest states signing
 *   - geopolitically_dominant_state_negotiators: beneficiary (powerful/arbitrage) - shape the consensus language while keeping regulatory sovereignty
 *   - technical_standards_bodies: agenda setter + beneficiary (organized/mobile) - translate abstract dignity into auditable criteria
 *   - frontier_ai_developers: payer + beneficiary (powerful/mobile) - bear compliance cost and gain from entry barriers
 *   - ai_affected_populations: payer (powerless/trapped) - live under the negotiated minimum with no exit from automated decisions
 *   - diverse_communities_retaining_autonomy: beneficiary (organized/constrained) - keep their normative vocabulary plus a baseline floor
 *   - tradition_holders_without_geopolitical_weight: payer (powerless/trapped) - unrepresented and untranslatable traditions
 *   - translator_civil_society_intermediaries: observer + beneficiary (moderate/constrained) - broker concerns into the text on terms the secretariat accepts
 *   - future_generation_dependents: excluded (powerless/trapped) - inherit the standards without a seat
 *   - comparative_ethics_scholars: analytical observer (analytical/analytical) - document what is lost in translation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(human_dignity_ai_governance__pluralist_pragmatic_reading, 0.5).
domain_priors:suppression_score(human_dignity_ai_governance__pluralist_pragmatic_reading, 0.38).
domain_priors:theater_ratio(human_dignity_ai_governance__pluralist_pragmatic_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(human_dignity_ai_governance__pluralist_pragmatic_reading, extractiveness, 0.5).
narrative_ontology:constraint_metric(human_dignity_ai_governance__pluralist_pragmatic_reading, suppression_requirement, 0.38).
narrative_ontology:constraint_metric(human_dignity_ai_governance__pluralist_pragmatic_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(human_dignity_ai_governance__pluralist_pragmatic_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(human_dignity_ai_governance__pluralist_pragmatic_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(human_dignity_ai_governance__pluralist_pragmatic_reading, tangled_rope).
narrative_ontology:human_readable(human_dignity_ai_governance__pluralist_pragmatic_reading, "Pluralist-Pragmatic Reading of Human Dignity in AI Governance").
narrative_ontology:topic_domain(human_dignity_ai_governance__pluralist_pragmatic_reading, "theological_ethics/technology_governance/political_economy").

domain_priors:requires_active_enforcement(human_dignity_ai_governance__pluralist_pragmatic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(human_dignity_ai_governance__pluralist_pragmatic_reading, '02d21e62-3f64-4d64-a0d2-03b6e28d45bb').
narrative_ontology:cs_kernel_codification('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', distributed).
narrative_ontology:cs_authority_grounding('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', practice).
narrative_ontology:cs_interpretation_layer_present('02d21e62-3f64-4d64-a0d2-03b6e28d45bb').
narrative_ontology:cs_reading_relation('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', human_dignity_ai_governance__magisterial_integralist_reading, forecloses).
narrative_ontology:cs_reading_relation('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', human_dignity_ai_governance__secular_humanist_reading, coexists_with).
narrative_ontology:cs_reading_relation('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', human_dignity_ai_governance__techno_optimist_reading, influences).
narrative_ontology:cs_axiom('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', foundational, no_comprehensive_doctrine_as_governance_basis).
narrative_ontology:cs_axiom_status(no_comprehensive_doctrine_as_governance_basis, holdable).
narrative_ontology:cs_axiom_grounding('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', no_comprehensive_doctrine_as_governance_basis, deontological).
narrative_ontology:cs_axiom('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', foundational, overlapping_consensus_suffices_for_legitimacy).
narrative_ontology:cs_axiom_status(overlapping_consensus_suffices_for_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', overlapping_consensus_suffices_for_legitimacy, conventional).
narrative_ontology:cs_axiom('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', secondary, minimum_standards_must_be_cross_tradition_justifiable).
narrative_ontology:cs_axiom_status(minimum_standards_must_be_cross_tradition_justifiable, holdable).
narrative_ontology:cs_axiom_grounding('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', minimum_standards_must_be_cross_tradition_justifiable, instrumental).
narrative_ontology:cs_reference_frame('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', overlapping_consensus_procedural_neutrality).
narrative_ontology:cs_drift_state('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', contemporary_ai_governance_regime, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('02d21e62-3f64-4d64-a0d2-03b6e28d45bb', '').
narrative_ontology:cs_kernel_id(human_dignity_ai_governance__pluralist_pragmatic_reading, human_dignity_ai_governance).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(human_dignity_ai_governance__pluralist_pragmatic_reading, diverse_communities_retaining_autonomy).
narrative_ontology:constraint_beneficiary(human_dignity_ai_governance__pluralist_pragmatic_reading, geopolitically_dominant_state_negotiators).
narrative_ontology:constraint_beneficiary(human_dignity_ai_governance__pluralist_pragmatic_reading, technical_standards_bodies).
narrative_ontology:constraint_victim(human_dignity_ai_governance__pluralist_pragmatic_reading, tradition_holders_without_geopolitical_weight).
narrative_ontology:constraint_victim(human_dignity_ai_governance__pluralist_pragmatic_reading, ai_affected_populations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(human_dignity_ai_governance__pluralist_pragmatic_reading, frontier_ai_developers).
narrative_ontology:constraint_beneficiary(human_dignity_ai_governance__pluralist_pragmatic_reading, translator_civil_society_intermediaries).
narrative_ontology:constraint_victim(human_dignity_ai_governance__pluralist_pragmatic_reading, frontier_ai_developers).
narrative_ontology:constraint_vindicates(human_dignity_ai_governance__pluralist_pragmatic_reading, overlapping_consensus_as_legitimacy_source).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Drafts the negotiating text, manages the consultation calendar, and certifies which objections have been considered. Its institutional survival depends on producing an agreement that the largest states will sign, so the text it shepherds tends to encode the intersection of the negotiators' preferences rather than the union of the traditions' concerns. Exit for the secretariat means losing its mandate entirely; it has no independent base outside the process.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, multilateral_treaty_secretariat, agenda_setter,
    institutional, generational, constrained, global).

% Set the agenda and the financing, and can walk away from any framework that binds them more tightly than their domestic law. Their doctrinal vocabulary becomes the reference language in which overlapping consensus is expressed, and their AI firms are the ones the standards are calibrated to permit. They collect the legitimacy of a multilateral process without surrendering regulatory sovereignty.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, geopolitically_dominant_state_negotiators, beneficiary,
    powerful, generational, arbitrage, global).

% Translate the treaty's abstract dignity language into auditable criteria, benchmarks, and conformity assessments. Their professional authority and fee income grow with each operationalization step; they decide which traditions' concerns become measurable indicators and which remain unquantified preamble.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, technical_standards_bodies, agenda_setter,
    organized, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(human_dignity_ai_governance__pluralist_pragmatic_reading, technical_standards_bodies, beneficiary).

% Bear the compliance, documentation, and audit costs of the minimum standards, but sit at the table through standards participation and can relocate training or deployment across jurisdictions. The standards are drawn to a level they can absorb and smaller competitors cannot, so the compliance burden functions partly as a barrier to entry from which they benefit.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, frontier_ai_developers, payer,
    powerful, biographical, mobile, global).
narrative_ontology:stakeholder_secondary_role(human_dignity_ai_governance__pluralist_pragmatic_reading, frontier_ai_developers, beneficiary).

% Live under systems built to the negotiated minimum. They cannot withdraw from automated decisions about credit, welfare, migration, or medical triage, and the consensus process leaves their substantive protections at the floor the least-constrained tradition will accept. Their voice enters the process only through intermediaries.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, ai_affected_populations, payer,
    powerless, biographical, trapped, global).

% Gain a governance framework that does not require them to adopt any single tradition's metaphysics in order to be protected. They keep their own normative vocabulary while securing baseline guarantees, but their autonomy is bounded by whatever the consensus floor permits and by their capacity to litigate inside domestic systems.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, diverse_communities_retaining_autonomy, beneficiary,
    organized, generational, constrained, national).

% Hold normative views about dignity that are not represented by any state in the negotiating room and are not translatable into the technical metrics the standards bodies use. They must live under standards they had no part in authoring, and their objections are recorded as consultation input rather than as conditions of legitimacy. Exit would mean abandoning the framework entirely, which forfeits even the floor protections.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, tradition_holders_without_geopolitical_weight, payer,
    powerless, generational, trapped, global).

% Broker between marginalized traditions and the negotiating text, earning professional standing, grants, and speaking slots from the translation function. They genuinely carry concerns into the process, but their standing depends on being acceptable to the secretariat, which shapes which voices arrive and how they are phrased.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, translator_civil_society_intermediaries, observer,
    moderate, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(human_dignity_ai_governance__pluralist_pragmatic_reading, translator_civil_society_intermediaries, beneficiary).

% Will inherit both the standards and the models trained under them, but have no seat, no legal personality in the process, and no ability to contest the consensus their ancestors ratified. The frameworks set review and sunset clauses that they must live with before they can speak.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, future_generation_dependents, excluded,
    powerless, civilizational, trapped, global).

% Study the framework from outside any negotiating seat: they compare how different traditions' dignity concepts survive translation into the text, and can document whether the overlap is a genuine agreement or a linguistic residue after incompatible claims were pruned.
narrative_ontology:constraint_stakeholder(human_dignity_ai_governance__pluralist_pragmatic_reading, comparative_ethics_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(human_dignity_ai_governance__pluralist_pragmatic_reading, geopolitically_dominant_state_negotiators).
narrative_ontology:fixing_cost_class(human_dignity_ai_governance__pluralist_pragmatic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single cross-tradition vocabulary and a shared procedural venue in which states, firms, and communities that do not share a metaphysics can still agree on minimum AI safety, transparency, and accountability obligations, and can coordinate on who audits whom.
% TRANSFER_FUNCTION: Moves compliance cost and interpretive authority: AI developers and affected populations bear the cost of meeting standards; the power to define what dignity-compliant means flows to the states and standards bodies that write the criteria, while the legitimacy of multilateral agreement flows to participating states.
% ABSENT_VOICES: Tradition holders whose states are not at the table, stateless and indigenous communities, affected populations of the global South, future generations, and non-human dependents are either absent or represented only by intermediaries. They would contest the premise that the consensus floor is protective rather than ratificatory, and would ask who decided which concerns were not yet ripe for consensus.
% DISAPPEARANCE_RATIONALE: If the negotiated framework vanished overnight, standards bodies would continue to issue private or regional criteria, dominant states would impose their own regulatory preferences extraterritorially, and the communities it protects would lose even the floor guarantees and the recorded objections that give them future leverage. The consultation apparatus, the treaty secretariat, and the translation industry around it would reorganize around whatever forum filled the gap.
% FOUNDING_PROBLEM: After AI systems began making or shaping high-stakes decisions across jurisdictions with incompatible moral and legal traditions, there was no shared language in which a regulator in one tradition could justify constraints to firms and users in another, and no procedural way to distinguish a legitimate cross-traditional standard from one tradition's doctrine imposed on the rest.
% FOUNDING_PROBLEM_CORROBORATION: Corroborated from outside the beneficiary set: comparative ethics scholars document the persistence of untranslatable dignity claims; standards-body participation records show continuing disputes over which concepts qualify as metrics; states that are not dominant in the process have publicly filed objections that the framework is not yet legitimate. The dominant states and standards bodies themselves attest the problem is live, but their attestation is not independent evidence.
narrative_ontology:disappearance_verdict(human_dignity_ai_governance__pluralist_pragmatic_reading, world_rearranges).
narrative_ontology:founding_problem_status(human_dignity_ai_governance__pluralist_pragmatic_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(human_dignity_ai_governance__pluralist_pragmatic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(human_dignity_ai_governance__pluralist_pragmatic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(human_dignity_ai_governance__pluralist_pragmatic_reading, 0.5, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(human_dignity_ai_governance__pluralist_pragmatic_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(human_dignity_ai_governance__pluralist_pragmatic_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(human_dignity_ai_governance__pluralist_pragmatic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness 0.50: the framework transfers interpretive authority and compliance burden without providing proportionate protection to those who bear it. Suppression 0.38: coercion is mostly procedural rather than physical - objections are recorded and set aside rather than forbidden, but exit from the framework forfeits floor protections. Theater ratio 0.42 and rising over the interval: consultation grows faster than any outcome it produces, and the vocabulary of dignity is increasingly used to certify standards that were settled elsewhere. Accessibility collapse 0.40: alternatives (regional regimes, private standards, refusal) remain partly available, which is why the arrangement must keep consulting. Resistance 0.45: objections from unrepresented states and traditions, plus civil-society contestation, are a continuous real feature rather than noise. The measurement series share one time grid (0, 6, 12, 18, 24, 30) so no metric is sampled on a different clock; endpoint values coincide with the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the secretariat and dominant-state seats the framework is a hard-won coordination achievement that prevents a regulatory race to the bottom and gives every tradition a chair. From the tradition-holder and affected-population seats the same framework is a procedure that records their objections while ratifying the standards of those who could already write them. The same treaty text is coordination from above and extraction from below; the engine computes both seats from one structural record rather than averaging them into a single verdict.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: diverse communities that retain their own normative vocabulary while receiving baseline protection; dominant state negotiators, whose regulatory preferences become the reference language of consensus and who keep sovereignty; standards bodies, whose authority and revenue grow with each operationalization step. Victims: tradition holders without geopolitical weight, whose dignity claims are neither represented in the room nor measurable by the criteria, and AI-affected populations, who live under the negotiated minimum with no exit from automated decisions. From the beneficiary seats d is low because the constraint subsidizes them with legitimacy and authority; from the victim seats d is high because the constraint extracts compliance and interpretive submission, and those agents are trapped or constrained. The institutional seat (secretariat) is overridden to d = 0.45: the derivation would place institutional actors near the agenda-setter end, but the secretariat does not collect the extraction and is mandate-dependent on its member states, so it is roughly symmetric rather than a beneficiary.
 *
 * MANDATROPHY ANALYSIS:
 *   The failure mode here is not mistaking extraction for coordination but mistaking procedural inclusion for substantive protection. Because the framework genuinely solves a coordination problem (a shared vocabulary across traditions), a classifier reading only the coordination function would certify rope and miss the asymmetric transfer of interpretive authority. Conversely, a classifier reading only the victim set would certify snare and miss that included communities really do receive floor protections they would otherwise lack. The tangled-rope structure - coordination plus asymmetric extraction plus active enforcement - keeps both facts visible, and the omegas keep the open question open: whether the consensus is a protective floor or a ratificatory ceiling is not settled by the evidence.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of kernel human_dignity_ai_governance; where does the disagreement among readings actually sit, and what would a sibling reading change structurally?',
    'Compare with the sibling readings: magisterial_integralist (authority in the Magisterium and ontological imago Dei), secular_humanist (authority in democratic deliberation and universal rational autonomy), techno_optimist (authority in individual choice and technological augmentation). The disagreement is located on the authority axis and on the beneficiary/victim structure, not on the existence of a coordination problem.',
    'If the kernel''s real dispute is authority rather than the content of dignity, then this reading''s moderate extractiveness is a property of negotiated-neutrality arrangements generally, not of the pluralist reading specifically - sibling readings would produce different victim sets from the same kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the kernel disagreement is located and what a sibling reading would change.').

omega_variable(
    consensus_floor_or_ceiling,
    'Is the overlapping consensus a protective floor below which no tradition can fall, or a ceiling that ratifies the least-constrained tradition''s standards?',
    'Compare the negotiated minimum against the protections each participating tradition would have demanded alone; examine whether objections from low-power traditions changed any criterion or only the preamble.',
    'If ceiling, the extractiveness score should be read as higher than the authored value and the affected-population victims move toward the full-target end; if floor, the tangled-rope claim is closer to rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(consensus_floor_or_ceiling, empirical, 'Whether consensus raises a floor or imposes a ceiling.').

omega_variable(
    neutrality_as_comprehensive_doctrine,
    'Does the requirement that governance privilege no metaphysical foundation itself privilege a particular procedural-liberal comprehensive doctrine?',
    'Examine whether traditions that reject the separation of public reason from doctrinal authority can participate on equal terms, or whether the procedural rules already exclude them before negotiation begins.',
    'If procedure is itself doctrinal, the victim set should include traditions excluded by the rules of engagement rather than by the outcome, and the framework''s coordination function is smaller than claimed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(neutrality_as_comprehensive_doctrine, conceptual, 'Whether procedural neutrality is itself one comprehensive doctrine among others.').

omega_variable(
    geopolitical_power_in_consensus,
    'How much of the overlapping-consensus content tracks the preferences of dominant states and their AI firms rather than the actual overlap of traditions?',
    'Compare draft texts across negotiation rounds to identify which proposals entered and which were shelved, matched against state power and standards-body membership.',
    'High tracking would move extractiveness upward and confirm geopolitically_dominant_state_negotiators as the receipt seat; low tracking would support the rope-like coordination account.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(geopolitical_power_in_consensus, empirical, 'Whether consensus content is power-shaped.').

omega_variable(
    standards_translation_capture,
    'How much interpretive discretion do technical standards bodies exercise between the treaty''s abstract dignity language and the auditable criteria firms actually face?',
    'Trace individual treaty clauses into technical standards and count the decisions made without further political authorization; interview staff on how unquantified concerns are handled.',
    'High discretion would establish the standards bodies as a second receipt seat and raise the suppression estimate, since unmeasured concerns become unenforceable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(standards_translation_capture, empirical, 'The size of the standards bodies'' translation discretion.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(human_dignity_ai_governance__pluralist_pragmatic_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(huma_tr_t0, human_dignity_ai_governance__pluralist_pragmatic_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(huma_tr_t6, human_dignity_ai_governance__pluralist_pragmatic_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(huma_tr_t12, human_dignity_ai_governance__pluralist_pragmatic_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(huma_tr_t18, human_dignity_ai_governance__pluralist_pragmatic_reading, theater_ratio, 18, 0.35).
narrative_ontology:measurement(huma_tr_t24, human_dignity_ai_governance__pluralist_pragmatic_reading, theater_ratio, 24, 0.39).
narrative_ontology:measurement(huma_tr_t30, human_dignity_ai_governance__pluralist_pragmatic_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(huma_be_t0, human_dignity_ai_governance__pluralist_pragmatic_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(huma_be_t6, human_dignity_ai_governance__pluralist_pragmatic_reading, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(huma_be_t12, human_dignity_ai_governance__pluralist_pragmatic_reading, base_extractiveness, 12, 0.45).
narrative_ontology:measurement(huma_be_t18, human_dignity_ai_governance__pluralist_pragmatic_reading, base_extractiveness, 18, 0.47).
narrative_ontology:measurement(huma_be_t24, human_dignity_ai_governance__pluralist_pragmatic_reading, base_extractiveness, 24, 0.49).
narrative_ontology:measurement(huma_be_t30, human_dignity_ai_governance__pluralist_pragmatic_reading, base_extractiveness, 30, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(huma_su_t0, human_dignity_ai_governance__pluralist_pragmatic_reading, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(huma_su_t6, human_dignity_ai_governance__pluralist_pragmatic_reading, suppression_requirement, 6, 0.29).
narrative_ontology:measurement(huma_su_t12, human_dignity_ai_governance__pluralist_pragmatic_reading, suppression_requirement, 12, 0.32).
narrative_ontology:measurement(huma_su_t18, human_dignity_ai_governance__pluralist_pragmatic_reading, suppression_requirement, 18, 0.34).
narrative_ontology:measurement(huma_su_t24, human_dignity_ai_governance__pluralist_pragmatic_reading, suppression_requirement, 24, 0.36).
narrative_ontology:measurement(huma_su_t30, human_dignity_ai_governance__pluralist_pragmatic_reading, suppression_requirement, 30, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(human_dignity_ai_governance__pluralist_pragmatic_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(human_dignity_ai_governance__pluralist_pragmatic_reading, human_dignity_ai_governance__magisterial_integralist_reading).
narrative_ontology:affects_constraint(human_dignity_ai_governance__pluralist_pragmatic_reading, human_dignity_ai_governance__secular_humanist_reading).
narrative_ontology:affects_constraint(human_dignity_ai_governance__pluralist_pragmatic_reading, human_dignity_ai_governance__techno_optimist_reading).

% DUAL FORMULATION NOTE:
% The human_dignity_ai_governance kernel decomposes into four readings that share a referent (the standing AI-governance arrangement) but differ in what they take dignity to be and who they treat as authoritative interpreters. This reading (pluralist pragmatic) links to all siblings because each supplies one of the comprehensive doctrines whose overlap or conflict the procedural account must handle; the epsilon values differ because the readings disagree about who bears the costs of the arrangement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(human_dignity_ai_governance__pluralist_pragmatic_reading, institutional, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
