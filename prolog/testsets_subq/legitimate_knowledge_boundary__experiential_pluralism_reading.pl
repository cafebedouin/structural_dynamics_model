% ============================================================================
% CONSTRAINT STORY: legitimate_knowledge_boundary__experiential_pluralism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimate_knowledge_boundary__experiential_pluralism_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: legitimate_knowledge_boundary__experiential_pluralism_reading
 *   human_readable: Experiential Pluralism Reading of the Legitimate Knowledge Boundary
 *   domain: epistemology/science_and_technology_studies/political_theory
 *
 * SUMMARY:
 *   This story is about the standing arrangement that decides what counts as
 *   legitimate knowledge: the interlocking apparatus of peer review,
 *   professional credentialing, funding panels, evidence hierarchies, and
 *   legal and clinical admissibility standards that certifies claims and
 *   allocates epistemic authority. Read from the experiential-pluralism seat,
 *   the apparatus solves a real problem and does so in a way that converts
 *   the knowledge of people who live the conditions into raw material whose
 *   interpretation is reserved for the certified. The reading holds that
 *   lived experience and community validation are warrant sources in their
 *   own right and that methodological standards are instrumental tools rather
 *   than constitutive criteria of legitimacy. The metrics are authored from
 *   that seat: the same arrangement that looks like quality control from
 *   inside the credentialing institutions looks like a gate that admits
 *   testimony only in forms its holders cannot contest.
 *
 * KEY AGENTS:
 *   - academic_publishing_establishment: Primary beneficiary and agenda setter (institutional/arbitrage) â certifies claims, sets admissible formats, collects the fees and prestige of certification
 *   - credentialed_expert_communities: Beneficiary and secondary agenda setter (institutional/mobile) â hold the licenses that make their judgment authoritative in courts, clinics, and agencies
 *   - research_funding_agencies: Beneficiary (institutional/constrained) â allocate research money through methodological review and gain an auditable basis for doing so
 *   - lived_experience_communities: Primary payer (moderate/constrained) â supply accounts of conditions that enter the record as data, not as interpretation
 *   - indigenous_knowledge_holders: Payer (organized/identity_locked) â knowledge sought while authority to interpret it is denied; exit would cost them their own epistemic identity
 *   - citizen_science_collectives: Payer and secondary beneficiary (moderate/mobile) â supply observation and labor, gain tools and community, not authority
 *   - evidence_synthesis_bodies: Agenda setter (institutional/constrained) â convert research into guidelines and admissibility standards they did not originate
 *   - community_health_workers: Excluded (moderate/constrained) â translate between services and communities; invited to consult, not to weight evidence
 *   - sts_and_participatory_methods_scholars: Analytical observer (moderate/analytical) â describe the boundary and build methods for drawing it differently
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimate_knowledge_boundary__experiential_pluralism_reading, 0.6).
domain_priors:suppression_score(legitimate_knowledge_boundary__experiential_pluralism_reading, 0.7).
domain_priors:theater_ratio(legitimate_knowledge_boundary__experiential_pluralism_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__experiential_pluralism_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__experiential_pluralism_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__experiential_pluralism_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__experiential_pluralism_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__experiential_pluralism_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimate_knowledge_boundary__experiential_pluralism_reading, tangled_rope).
narrative_ontology:human_readable(legitimate_knowledge_boundary__experiential_pluralism_reading, "Experiential Pluralism Reading of the Legitimate Knowledge Boundary").
narrative_ontology:topic_domain(legitimate_knowledge_boundary__experiential_pluralism_reading, "epistemology/science_and_technology_studies/political_theory").

domain_priors:requires_active_enforcement(legitimate_knowledge_boundary__experiential_pluralism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimate_knowledge_boundary__experiential_pluralism_reading, '7a004f26-4bd2-4dfc-a0ba-877b872a84f1').
narrative_ontology:cs_kernel_codification('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', distributed).
narrative_ontology:cs_authority_grounding('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', extraction).
narrative_ontology:cs_interpretation_layer_present('7a004f26-4bd2-4dfc-a0ba-877b872a84f1').
narrative_ontology:cs_reading_relation('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', legitimate_knowledge_boundary__credentialed_expertise_reading, influences).
narrative_ontology:cs_reading_relation('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', legitimate_knowledge_boundary__hybrid_coproduction_reading, coexists_with).
narrative_ontology:cs_axiom('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', foundational, experiential_warrant_is_authoritative).
narrative_ontology:cs_axiom_status(experiential_warrant_is_authoritative, holdable).
narrative_ontology:cs_axiom_grounding('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', experiential_warrant_is_authoritative, deontological).
narrative_ontology:cs_axiom('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', foundational, method_is_a_tool_not_a_criterion).
narrative_ontology:cs_axiom_status(method_is_a_tool_not_a_criterion, holdable).
narrative_ontology:cs_axiom_grounding('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', method_is_a_tool_not_a_criterion, instrumental).
narrative_ontology:cs_axiom('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', secondary, experiential_knowledge_requires_expert_translation).
narrative_ontology:cs_axiom_status(experiential_knowledge_requires_expert_translation, overridden).
narrative_ontology:cs_axiom_grounding('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', experiential_knowledge_requires_expert_translation, conventional).
narrative_ontology:cs_reference_frame('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', plural_warrant_commons).
narrative_ontology:cs_drift_state('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', contemporary_metricized_evidence_regime, gap(repudiation_pressure, substantial, false)).
narrative_ontology:cs_created_at('7a004f26-4bd2-4dfc-a0ba-877b872a84f1', '').
narrative_ontology:cs_kernel_id(legitimate_knowledge_boundary__experiential_pluralism_reading, legitimate_knowledge_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__experiential_pluralism_reading, academic_publishing_establishment).
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__experiential_pluralism_reading, credentialed_expert_communities).
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__experiential_pluralism_reading, research_funding_agencies).
narrative_ontology:constraint_victim(legitimate_knowledge_boundary__experiential_pluralism_reading, lived_experience_communities).
narrative_ontology:constraint_victim(legitimate_knowledge_boundary__experiential_pluralism_reading, indigenous_knowledge_holders).
narrative_ontology:constraint_victim(legitimate_knowledge_boundary__experiential_pluralism_reading, citizen_science_collectives).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__experiential_pluralism_reading, citizen_science_collectives).
narrative_ontology:constraint_vindicates(legitimate_knowledge_boundary__experiential_pluralism_reading, nothing_about_us_without_us_principle).
narrative_ontology:constraint_vindicates(legitimate_knowledge_boundary__experiential_pluralism_reading, situated_knowledge_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Operates the journals, editorial boards, and peer-review machinery that certify what counts as a knowledge claim. It decides admissibility, sets the formats evidence must take, and collects submission fees, subscriptions, and the prestige that follows certification. Its position is portable across disciplines and business models: it can license a new standard without losing authority, because its authority is over the boundary rather than inside any one field.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__experiential_pluralism_reading, academic_publishing_establishment, agenda_setter,
    institutional, generational, arbitrage, global).

% Hold the licenses, degrees, and professional standing that make their judgment authoritative in courts, clinics, and agencies. They sit on the panels that decide what evidence is admissible and can move between universities, agencies, and industry without losing standing. Their collective authority depends on the boundary staying where it is, though individual members can dissent without losing their seat.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__experiential_pluralism_reading, credentialed_expert_communities, beneficiary,
    institutional, biographical, mobile, national).
narrative_ontology:stakeholder_secondary_role(legitimate_knowledge_boundary__experiential_pluralism_reading, credentialed_expert_communities, agenda_setter).

% Allocate the money that makes standardized research possible and use methodological review to decide who receives it. They gain a defensible, auditable basis for allocation from the arrangement, but they are constrained by political oversight and by the disciplinary panels they rely on, so they cannot easily redraw the boundary alone.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__experiential_pluralism_reading, research_funding_agencies, beneficiary,
    institutional, generational, constrained, national).

% Live with the conditions that research studies and carry knowledge of them that is routinely classed as anecdote. Their accounts enter the record as data, but they rarely sit where the record is interpreted. Exit is constrained: they can refuse participation, work through community venues, or adopt the vocabulary of the standardized formats, but they cannot certify what they know in their own terms.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__experiential_pluralism_reading, lived_experience_communities, payer,
    moderate, biographical, constrained, regional).

% Hold knowledge systems embedded in community, land, and obligation. Their knowledge is sought for environmental, medical, and climate purposes while their authority to interpret it is denied, and the separation of a datum from a relative is not one they can accept without loss. Exit is not available in the ordinary sense: the knowledge is not separable from who holds it, so accepting the boundary means accepting its terms for themselves.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__experiential_pluralism_reading, indigenous_knowledge_holders, payer,
    organized, generational, identity_locked, regional).

% Produce observations, monitoring data, and labor that professional science depends on. They gain tools, community, and occasionally authorship, but the questions and the interpretation stay with credentialed partners. Their exit is genuinely mobile: they can move between projects and platforms, which is why their critique is often voiced and rarely binding.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__experiential_pluralism_reading, citizen_science_collectives, payer,
    moderate, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(legitimate_knowledge_boundary__experiential_pluralism_reading, citizen_science_collectives, beneficiary).

% Convert research into guidelines, health-technology assessments, and admissibility standards. They decide which study designs count and at what weight, and they are constrained by an evidence base they did not create and by political and commercial pressure on their recommendations. Their authority is real but derivative: they administer a boundary they did not set.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__experiential_pluralism_reading, evidence_synthesis_bodies, agenda_setter,
    institutional, generational, constrained, national).

% Do the care work that translates between services and communities, using knowledge formed in that translation. They are invited to consultations but not to the tables where evidence is weighted, and their testimony is treated as delivery experience rather than as knowledge. They would object that the boundary is drawn over their work rather than with them.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__experiential_pluralism_reading, community_health_workers, excluded,
    moderate, biographical, constrained, local).

% Analyze how the boundary is drawn and develop participatory methods for drawing it differently. They neither certify evidence nor bear the consequences of exclusion the way the communities do, though many are committed to those communities. Their exit is analytical: they can describe the arrangement from outside without being subject to its admissibility rules.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__experiential_pluralism_reading, sts_and_participatory_methods_scholars, observer,
    moderate, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimate_knowledge_boundary__experiential_pluralism_reading, academic_publishing_establishment).
narrative_ontology:fixing_cost_class(legitimate_knowledge_boundary__experiential_pluralism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes knowledge checkable and cumulative among strangers: shared evidentiary standards, replication, and error correction let people trust findings they cannot personally verify, and let claims be contested with reasons rather than with status alone.
% TRANSFER_FUNCTION: Moves epistemic authority, credibility, funding, publication access, and policy influence toward institutionally credentialed producers of standardized evidence; moves data, labor, and lived accounts from experiential communities into that pipeline; and returns interpretation, guideline authority, and professional standing to the credentialed seats rather than to the people who supplied the conditions.
% ABSENT_VOICES: Members of affected communities who are not seated where evidence is weighted, community health workers whose knowledge is treated as delivery experience rather than as knowledge, and holders of knowledge that cannot be expressed in standardized categories. They would object that the boundary is drawn over them rather than with them; they appear in the record as data and are absent as adjudicators.
% DISAPPEARANCE_RATIONALE: Evidence hierarchies, publication and funding flows, clinical and legal admissibility, and guideline authority would all reorganize: community-validated knowledge would become admissible without methodological translation, credential-based authority would lose its gatekeeping monopoly, and the institutions that certify knowledge would have to negotiate legitimacy with the communities they study rather than administer it for them.
% FOUNDING_PROBLEM: How to adjudicate competing knowledge claims among strangers: a shared evidentiary standard that makes findings checkable and cumulative so that trust need not rest on personal acquaintance.
% FOUNDING_PROBLEM_CORROBORATION: Independent historians and sociologists of science, patient-led research networks, and indigenous knowledge scholars attest that the trust-at-scale problem is real but that the arrangement has shifted toward administering who is authorized to speak. Replication-crisis methodologists inside the credentialed set corroborate that quality-control claims are partly performative. The publishing and credentialing seats attest that the problem remains live and that only credentialed review can address it; no beneficiary attests that the boundary is necessary in its present form.
narrative_ontology:disappearance_verdict(legitimate_knowledge_boundary__experiential_pluralism_reading, world_rearranges).
narrative_ontology:founding_problem_status(legitimate_knowledge_boundary__experiential_pluralism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimate_knowledge_boundary__experiential_pluralism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimate_knowledge_boundary__experiential_pluralism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimate_knowledge_boundary__experiential_pluralism_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimate_knowledge_boundary__experiential_pluralism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimate_knowledge_boundary__experiential_pluralism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimate_knowledge_boundary__experiential_pluralism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.60: authority, funding, interpretation, and prestige flow toward the certified while data, labor, and lived accounts flow from the communities, but the arrangement also delivers usable knowledge to the governed and community venues partially bypass it, so it is not authored at the ceiling. Suppression is 0.70: credential requirements, paywalls, admissibility rules in courts and clinics, and the classification of testimony as anecdote keep alternatives out of the authoritative channel; it is not higher because alternative venues exist and open-science reforms have widened some doors. Suppression is a raw structural property and is not scaled by scope; only extractiveness is scaled, by directionality and scope, in the engine's computation. Theater is 0.42: peer review does real error-checking and also ritualizes it, community consultation is frequently performed without transferring decision authority, and rigor declarations substitute for replication. Accessibility collapse is 0.52: understanding that the boundary is contingent does not free anyone from it, but community validation remains a going concern outside the authoritative channel. Resistance is 0.60: patient-led research, indigenous data sovereignty movements, citizen science, STS, mad studies, and participatory action research all contest the boundary, and the three payer seats have coalition potential that individual members lack. The measurement series run on one shared six-point grid so every metric is authored at every examined time point; the interval indexes the expansion of the credentialed evidence regime from the mid-twentieth century to the present.
 *
 * PERSPECTIVAL GAP:
 *   The institutional seats and the payer seats should compute differently. From the publishing and credentialing seat the boundary is a hard-won standard that protects the public from charlatans and confers responsibility on those who speak. From the experiential seat the same standard is a gate that admits knowledge of one's own conditions only after it has been translated into a format someone else controls. Same constraint, opposite valence, and the difference tracks exit options rather than power alone: credentialed communities are mobile across institutions, indigenous holders are identity-locked, and citizen scientists are mobile but not authoritative.
 *
 * DIRECTIONALITY LOGIC:
 *   The three beneficiary seats sit near the beneficiary end of d: they collect authority, fees, careers, and defensible allocation rules from the arrangement and can move within it. The three payer seats sit near the target end: lived-experience communities pay in exclusion from interpretation with constrained exit; indigenous knowledge holders sit closest to full-target because their knowledge is sought while their authority is denied and exit would cost them their own epistemic identity; citizen scientists sit less far because their exit is genuinely mobile. Evidence synthesis bodies sit near the middle: they administer the boundary and are constrained by the evidence base, political oversight, and commercial pressure, so they neither capture the gains nor bear the exclusion. No directionality overrides are authored because the structural derivation from beneficiary/victim declarations plus exit options already expresses these relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was to make knowledge checkable among strangers, and that mandate is not dead: the trust-at-scale problem is still live, which is why the disposition is contested rather than resolved. What has happened is that the arrangement's current form has outgrown the mandate: credential monopolies, publication rents, and admissibility rules now also serve to maintain who is authorized to speak. Classifying it as a tangled rope rather than a snare preserves the genuine coordination that remains; classifying it as a tangled rope rather than a rope preserves the asymmetry between those who administer the boundary and those whose knowledge is admitted only through it. The R5 mismatch check is not triggered: founding_problem_status is contested, not dead, alongside a world_rearranges verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    experiential_validation_error_control,
    'Does community validation provide error control comparable to methodological standards, or does it reproduce consensus bias and unaccountable authority?',
    'Comparative study of community-led and methodologically standardized knowledge production: documented error rates, correction episodes, and records of internal disagreement resolution in each.',
    'If community validation shows comparable error control, the coordination component of the arrangement is smaller than the credentialed account claims and the measured extraction is attributable to gatekeeping; if not, part of the suppression is protective rather than extractive and the reading''s extractiveness should be revised downward.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(experiential_validation_error_control, empirical, 'Error control under experiential versus methodological validation.').

omega_variable(
    kernel_referent_underdetermination,
    'Does the kernel name the boundary-drawing practice itself or the standing credentialed arrangement that currently draws it? This story reads the second framing.',
    'Cross-reading comparison within the kernel: if all readings'' Îµ values converge on the arrangement rather than on the practice, the referent framing is confirmed; if they diverge under the practice framing, the kernel needs re-decomposition.',
    'If the kernel is better framed as the practice, this reading''s extractiveness is over-attributed to boundary-drawing as such; if as the arrangement, the high Îµ is a statement about who currently holds the boundary rather than about the necessity of boundaries.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_referent_underdetermination, conceptual, 'Which referent the kernel names: the practice of boundary-drawing or the arrangement that currently draws it.').

omega_variable(
    suppression_structural_vs_internalized,
    'Is the suppression experienced by experiential knowers structural (gatekeeping, admissibility rules, funding concentration) or internalized (deference, self-discounting, epistemic humiliation)?',
    'Post-access trajectory: compare communities that gained seats in authoritative venues against those that did not; if deference and self-discounting persist after gates are removed, the suppression is partly internalized.',
    'If internalized, the effective suppression is higher than the structural measure suggests and access reforms alone will not change the distribution; if structural, seat reforms would substantially reduce it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_vs_internalized, empirical, 'Structural versus internalized suppression in the knowledge boundary.').

omega_variable(
    gatekeeping_rent_vs_coordination_cost,
    'How much of what the gatekeeping seats collect covers the genuine cost of review, synthesis, and error correction, and how much is rent?',
    'Cost-structure analysis of publishing, review, and guideline production against the compensation and prestige captured by the gatekeeping seats, plus open-access and community-review natural experiments.',
    'A wide gap supports a stronger extraction reading of the arrangement; a narrow gap supports the coordination account and lowers the effective extraction attributable to capture.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gatekeeping_rent_vs_coordination_cost, empirical, 'Whether gatekeeping receipts cover coordination cost or capture rent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimate_knowledge_boundary__experiential_pluralism_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimate_knowledge_boundary__experiential_pluralism_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(legi_tr_t6, legitimate_knowledge_boundary__experiential_pluralism_reading, theater_ratio, 6, 0.25).
narrative_ontology:measurement(legi_tr_t12, legitimate_knowledge_boundary__experiential_pluralism_reading, theater_ratio, 12, 0.3).
narrative_ontology:measurement(legi_tr_t18, legitimate_knowledge_boundary__experiential_pluralism_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(legi_tr_t24, legitimate_knowledge_boundary__experiential_pluralism_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(legi_tr_t30, legitimate_knowledge_boundary__experiential_pluralism_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimate_knowledge_boundary__experiential_pluralism_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(legi_be_t6, legitimate_knowledge_boundary__experiential_pluralism_reading, base_extractiveness, 6, 0.47).
narrative_ontology:measurement(legi_be_t12, legitimate_knowledge_boundary__experiential_pluralism_reading, base_extractiveness, 12, 0.52).
narrative_ontology:measurement(legi_be_t18, legitimate_knowledge_boundary__experiential_pluralism_reading, base_extractiveness, 18, 0.56).
narrative_ontology:measurement(legi_be_t24, legitimate_knowledge_boundary__experiential_pluralism_reading, base_extractiveness, 24, 0.58).
narrative_ontology:measurement(legi_be_t30, legitimate_knowledge_boundary__experiential_pluralism_reading, base_extractiveness, 30, 0.6).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(legitimate_knowledge_boundary__experiential_pluralism_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimate_knowledge_boundary__experiential_pluralism_reading, identity_coordination).
narrative_ontology:affects_constraint(legitimate_knowledge_boundary__experiential_pluralism_reading, legitimate_knowledge_boundary__credentialed_expertise_reading).
narrative_ontology:affects_constraint(legitimate_knowledge_boundary__experiential_pluralism_reading, legitimate_knowledge_boundary__hybrid_coproduction_reading).

% DUAL FORMULATION NOTE:
% The legitimate_knowledge_boundary kernel is decomposed into three readings because the same standing arrangement yields different Îµ depending on which warrant sources the observer treats as authoritative: one reading grounds legitimacy in credentialed methodological validation, one in experiential and community warrant, one in their co-produced integration. They share the referent (the boundary-drawing arrangement) but not the Îµ.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
