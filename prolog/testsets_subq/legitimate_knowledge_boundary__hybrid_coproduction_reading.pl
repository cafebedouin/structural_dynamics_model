% ============================================================================
% CONSTRAINT STORY: legitimate_knowledge_boundary__hybrid_coproduction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimate_knowledge_boundary__hybrid_coproduction_reading, []).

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
 *   constraint_id: legitimate_knowledge_boundary__hybrid_coproduction_reading
 *   human_readable: Hybrid Co-Production Standard of Epistemic Legitimacy
 *   domain: epistemology/science and technology studies/political theory
 *
 * SUMMARY:
 *   The legitimate_knowledge_boundary kernel is the contested question of
 *   what makes a knowledge claim count. This story instantiates one reading
 *   of it: the hybrid co-production reading, which holds that legitimate
 *   knowledge requires methodological rigor AND experiential validity,
 *   integrated through co-production processes. Under this reading the
 *   dual-validation standard is a genuine coordination achievement,
 *   addressing the real failure mode of knowledge that is rigorous but
 *   irrelevant or experiential but untranslatable, and it is simultaneously a
 *   transfer machine: community labor and lived experience flow upward into
 *   publications, grants, and institutional legitimacy while authority over
 *   what counts stays with the methodologically credentialed pole. The claim
 *   is tangled_rope; the metrics describe moderately extractive, moderately
 *   suppressed, moderately theatrical operation under active enforcement
 *   through funding, ethics review, and publication gatekeeping. Claim and
 *   metrics are authored independently: the engine computes per-seat types
 *   and may well find the community seat closer to a snare while the
 *   institutional seat computes as a rope.
 *
 * KEY AGENTS:
 *   - credentialed_research_institutions: agenda setter and beneficiary (institutional/arbitrage) â administer both poles of validation and own the outputs
 *   - research_funding_agencies: beneficiary and agenda setter (institutional/mobile) â mandate the standard and claim its impact without bearing its labor
 *   - co_production_facilitators: beneficiary (organized/constrained) â broker the integration and earn standing from the gap they administer
 *   - experiential_community_participants: primary target (powerless/constrained) â supply experiential validity and bear the labor
 *   - early_career_hybrid_researchers: target (moderate/identity_locked) â must satisfy both standards under precarious conditions
 *   - unintegrated_experiential_knowers: excluded (powerless/trapped) â their knowledge counts only if they enter the integration process
 *   - sts_and_epistemology_scholars: analytical observer (analytical/analytical) â study the boundary without operational stake
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimate_knowledge_boundary__hybrid_coproduction_reading, 0.56).
domain_priors:suppression_score(legitimate_knowledge_boundary__hybrid_coproduction_reading, 0.52).
domain_priors:theater_ratio(legitimate_knowledge_boundary__hybrid_coproduction_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__hybrid_coproduction_reading, extractiveness, 0.56).
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__hybrid_coproduction_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__hybrid_coproduction_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__hybrid_coproduction_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(legitimate_knowledge_boundary__hybrid_coproduction_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimate_knowledge_boundary__hybrid_coproduction_reading, tangled_rope).
narrative_ontology:human_readable(legitimate_knowledge_boundary__hybrid_coproduction_reading, "Hybrid Co-Production Standard of Epistemic Legitimacy").
narrative_ontology:topic_domain(legitimate_knowledge_boundary__hybrid_coproduction_reading, "epistemology/science and technology studies/political theory").

domain_priors:requires_active_enforcement(legitimate_knowledge_boundary__hybrid_coproduction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimate_knowledge_boundary__hybrid_coproduction_reading, '73d16610-06b2-46e1-b1fe-2ad4ec65e3e9').
narrative_ontology:cs_kernel_codification('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', distributed).
narrative_ontology:cs_authority_grounding('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', practice).
narrative_ontology:cs_interpretation_layer_present('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9').
narrative_ontology:cs_reading_relation('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', legitimate_knowledge_boundary__credentialed_expertise_reading, influences).
narrative_ontology:cs_reading_relation('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', legitimate_knowledge_boundary__experiential_pluralism_reading, coexists_with).
narrative_ontology:cs_axiom('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', foundational, dual_pole_validation_required).
narrative_ontology:cs_axiom_status(dual_pole_validation_required, holdable).
narrative_ontology:cs_axiom_grounding('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', dual_pole_validation_required, deontological).
narrative_ontology:cs_axiom('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', secondary, co_production_is_the_integration_mechanism).
narrative_ontology:cs_axiom_status(co_production_is_the_integration_mechanism, holdable).
narrative_ontology:cs_axiom_grounding('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', co_production_is_the_integration_mechanism, instrumental).
narrative_ontology:cs_reference_frame('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', dual_pole_epistemic_parity).
narrative_ontology:cs_drift_state('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', contemporary_institutionalized_coproduction, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('73d16610-06b2-46e1-b1fe-2ad4ec65e3e9', '').
narrative_ontology:cs_kernel_id(legitimate_knowledge_boundary__hybrid_coproduction_reading, legitimate_knowledge_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__hybrid_coproduction_reading, credentialed_research_institutions).
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__hybrid_coproduction_reading, research_funding_agencies).
narrative_ontology:constraint_beneficiary(legitimate_knowledge_boundary__hybrid_coproduction_reading, co_production_facilitators).
narrative_ontology:constraint_victim(legitimate_knowledge_boundary__hybrid_coproduction_reading, experiential_community_participants).
narrative_ontology:constraint_victim(legitimate_knowledge_boundary__hybrid_coproduction_reading, early_career_hybrid_researchers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administer both poles of validation: peer review, ethics boards, and journals certify methodological rigor, while engagement offices and review panels certify that experiential validity was included. They own the outputs, the data agreements, and the overhead. Under this standard their legitimacy expands rather than contracts, because they can now claim relevance and community accountability without surrendering the authority to decide what counts as integration. They can shift the standard's interpretation at little cost to themselves, which is why leaving it is not a real constraint for them.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__hybrid_coproduction_reading, credentialed_research_institutions, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(legitimate_knowledge_boundary__hybrid_coproduction_reading, credentialed_research_institutions, beneficiary).

% Write community engagement and experiential validation into funding criteria, making the dual standard a condition of resources rather than an aspiration. They do not perform the integration; they certify that it happened and claim its social impact. If the requirement became costly to administer or politically inconvenient they could drop it, and the co-production infrastructure would lose its mandate overnight. They collect legitimacy from both poles without bearing the labor of either.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__hybrid_coproduction_reading, research_funding_agencies, beneficiary,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(legitimate_knowledge_boundary__hybrid_coproduction_reading, research_funding_agencies, agenda_setter).

% Boundary organizations, engagement offices, and STS-trained brokers who translate between the poles: they convene partners, run workshops, mediate disagreements, and package experiential validity into forms the methodological pole can review. Their professional standing and their funding depend on the gap they administer. If integration became routine, or if communities held authority directly, their brokerage would lose its market. They benefit from the arrangement without being principals to it: the institutions own the outputs, the communities carry the costs.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__hybrid_coproduction_reading, co_production_facilitators, beneficiary,
    organized, biographical, constrained, national).

% Residents, patients, workers, and indigenous knowledge holders whose lived experience supplies the experiential pole. They give time, testimony, emotional labor, meeting attendance, and often the data itself; they receive co-authorship irregularly, capacity sometimes, payment rarely. Their knowledge becomes legitimate by passing through integration into methodologically framed outputs. Declining is possible, but declining means their knowledge drops out of the legitimate conversation entirely, so the option to leave is formally open and practically closed.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__hybrid_coproduction_reading, experiential_community_participants, payer,
    powerless, biographical, constrained, local).

% Junior scholars who must demonstrate both methodological rigor and community competence to advance: they learn the community's expectations, do the relational work, and still face peer review on the methodological pole's terms. The hybrid ideal is part of their professional identity, not just a job requirement, so leaving it means leaving the career they have built. They bear a double burden under a single reward structure and typically absorb the labor for which senior institutions receive the credit.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__hybrid_coproduction_reading, early_career_hybrid_researchers, payer,
    moderate, biographical, identity_locked, national).

% Elders, activists, survivors, and practitioners of non-academic knowledge traditions who decline integration or are never offered it. Their knowledge is treated as raw material awaiting validation rather than as a validity source in its own right. They would contest the premise that experience requires academic co-signature to count, but they are not in the room where funding criteria, ethics protocols, or publication standards are written. Their absence is structural rather than accidental: the standard's terms of recognition define them as not yet legitimate.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__hybrid_coproduction_reading, unintegrated_experiential_knowers, excluded,
    powerless, biographical, trapped, local).

% Study the boundary itself: how validity claims are made, which pole does the certifying, and where the integration is real versus performed. They neither collect from nor pay into the arrangement, though their analyses can become resources for either side. They have the full structure in view and no operational stake in its persistence.
narrative_ontology:constraint_stakeholder(legitimate_knowledge_boundary__hybrid_coproduction_reading, sts_and_epistemology_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimate_knowledge_boundary__hybrid_coproduction_reading, credentialed_research_institutions).
narrative_ontology:fixing_cost_class(legitimate_knowledge_boundary__hybrid_coproduction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Produces knowledge that is both reliable and situationally valid: methodological rigor supplies error control and generalizability, experiential validity supplies relevance, context, and the questions worth asking. Co-production is the mechanism that brings the two validity sources into a single claim-making process instead of running them in sequence or letting one veto the other.
% TRANSFER_FUNCTION: Moves credibility upward: community time, testimony, lived experience, and often data are converted into publications, grants, and institutional legitimacy, while co-authorship, capacity, and resources flow back to communities irregularly and asymmetrically.
% ABSENT_VOICES: Holders of experiential knowledge who decline or are never offered methodological integration: they would contest the premise that experience requires academic co-signature, but they sit outside the rooms where funding criteria, ethics protocols, and publication standards are set. Also absent are individual community members whose knowledge is spoken for by organizational representatives in the partnership meetings.
% DISAPPEARANCE_RATIONALE: If the dual standard vanished overnight, community-engaged research programs, engagement offices, ethics requirements, and a segment of STS training would lose their justification; funding would revert to methodological criteria alone and experiential validity would lose whatever institutional standing it has gained. The communities that supply experiential validity would not be worse off in the short run and might be better off, since the labor demand would drop, but the knowledge system would reorganize around the credentialed pole.
% FOUNDING_PROBLEM: From the 1970s through the 1990s, communities affected by research (AIDS activists, environmental justice groups, indigenous peoples, disability scholars) were producing knowledge that expert institutions ignored, while expert institutions produced knowledge that failed the people it described. The founding problem: how to make knowledge both accountable to and valid for the people it concerns, without collapsing into expert monopoly on one side or 'anything goes' relativism on the other.
% FOUNDING_PROBLEM_CORROBORATION: The problem statement is corroborated from outside the benefiting parties by community-based organizations, disability studies and indigenous scholars, and STS critics who document the continued exclusion of experiential knowledge from publication and funding decisions. It is also corroborated by funding agencies' own continued calls for engagement, though that attestation is interested, since they claim the problem is unsolved in order to justify the requirement they administer. No attestation from the communities themselves holds that the hybrid standard has solved it; their testimony documents tokenism and labor extraction.
narrative_ontology:disappearance_verdict(legitimate_knowledge_boundary__hybrid_coproduction_reading, world_rearranges).
narrative_ontology:founding_problem_status(legitimate_knowledge_boundary__hybrid_coproduction_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimate_knowledge_boundary__hybrid_coproduction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimate_knowledge_boundary__hybrid_coproduction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(legitimate_knowledge_boundary__hybrid_coproduction_reading, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimate_knowledge_boundary__hybrid_coproduction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimate_knowledge_boundary__hybrid_coproduction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimate_knowledge_boundary__hybrid_coproduction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-to-high (0.56) rather than extreme because the integration does produce real epistemic goods: contextualized questions, better measures, actionable findings. It is not low because the surplus is captured by the methodological pole and its brokers: communities supply validity and labor, institutions supply the frame and take the credit. Suppression (0.52) is moderate because alternatives exist but are devalued: unintegrated experiential knowledge is not banned, it is classified as not yet legitimate, and access to funding and publication runs through the integrated path. Theater (0.44) is substantial: advisory councils, consultation meetings, and engagement statements routinely stand in for shared authority, and the ritual forms are what many projects can afford. Accessibility collapse (0.45) and resistance (0.45) sit mid-range because the standard is contested from both poles: methodological purists resist the experiential requirement and community sovereignty movements resist the integration requirement. The temporal series runs on one shared grid so every metric is authored at every examined time point, and the trajectory shows a standard hardening into mandate while its performative share grows.
 *
 * PERSPECTIVAL GAP:
 *   From the institutions' seat the standard is a hard-won coordination achievement that makes research accountable. From the community seat the same structure is a validation queue: experience enters, methodologically packaged knowledge exits, and authority stays at the exit. From the facilitators' seat it is a professional field with its own career structure. From the junior hybrid researcher's seat it is an identity that demands two competences for one reward. The engine computes these divergences from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the agents who collect without bearing the integration labor: research institutions, funding agencies, and facilitator organizations. Victims are the agents who bear the labor and lose authority over the result: community participants and junior hybrid researchers. Community participants are powerless with practically closed exit, which pushes them toward the target end; institutions set and administer the standard with effectively open exit, which pushes them toward the beneficiary end. The unintegrated knowers sit outside this extraction flow rather than inside it: the standard does not take from them, it declines to recognize them, and their trapped position is a cost of exclusion rather than a transfer.
 *
 * MANDATROPHY ANALYSIS:
 *   Has the dual standard outlived its founding problem? The interview says the problem is live: communities still lack epistemic authority, and the critiques of tokenism come from the communities themselves. So this is not mandatrophy in the dead-mandate sense. What the record shows is drift within a live mandate: practice has moved toward ritualized engagement while the founding justification remains genuinely valid. That is what separates a tangled rope with a real coordination function from a piton maintained by inertia. If the requirement became purely performative while funding continued to flow to engagement offices, the rising theater series would be the signal to reclassify toward piton or snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (hybrid_coproduction_reading) of the legitimate_knowledge_boundary kernel: where exactly do the sibling readings disagree with it structurally?',
    'Compare the compiled constraints: the credentialed_expertise_reading grounds authority in peer review alone, the experiential_pluralism_reading grounds it in community validation alone, and this reading grounds it in the integration process. The disagreement sits at authority_grounding and at the beneficiary/victim structure, i.e. whether experiential knowers are co-authors of validity or suppliers of raw material.',
    'If the three readings turned out to be one constraint under different observables, the epsilon-invariance principle would require merging them; because their victim sets and epsilon values differ, they remain separate stories linked as a family.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the hybrid reading sits relative to the sibling readings of the same kernel.').

omega_variable(
    integration_symmetry,
    'Is the dual-validation standard structurally symmetric between its methodological and experiential poles, or does integration inevitably privilege the methodological pole?',
    'Track where co-produced outputs land: first authorship, data custody, which experiential claims survive translation into findings, and who holds veto over publication. If the methodological pole controls translation, integration is a validation hierarchy rather than a meeting of two validity sources.',
    'If asymmetric, the measured extractiveness is structural rather than incidental, and the reading''s own premise of two equally necessary validity sources is contradicted by its operation, moving the constraint toward the snare end of the tangled-rope range.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(integration_symmetry, empirical, 'Whether dual validation is symmetric in practice or a hierarchy with two names.').

omega_variable(
    tokenism_equilibrium,
    'Is the substantial theatrical component (advisory councils, consultation without authority, engagement statements) an implementation failure or the standard''s stable institutional form?',
    'Longitudinal comparison of co-production projects where communities hold budget authority or veto against those where they hold advisory roles only, tracking whether the two converge over time.',
    'If tokenism is the stable equilibrium rather than a transitional failure, the genuine coordination function is thinner than the reading claims and the case for a snare classification strengthens.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(tokenism_equilibrium, empirical, 'Whether tokenistic engagement is a bug or the equilibrium form of the standard.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression of experiential knowledge structural (gatekeeping, funding, publication) or internalized (communities treating their own knowledge as raw material that needs academic co-signature)?',
    'Post-removal trajectory: if communities continue to seek academic validation after the integration requirement is dropped, the suppression is partly internalized.',
    'If internalized, the effective suppression is higher than the structural measure, because the target carries it after exit; this would also shift how much of the measured extraction is attributable to the institutions rather than to communities'' own epistemic habits.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression of experiential validity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimate_knowledge_boundary__hybrid_coproduction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimate_knowledge_boundary__hybrid_coproduction_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(legi_tr_t6, legitimate_knowledge_boundary__hybrid_coproduction_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(legi_tr_t12, legitimate_knowledge_boundary__hybrid_coproduction_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(legi_tr_t18, legitimate_knowledge_boundary__hybrid_coproduction_reading, theater_ratio, 18, 0.36).
narrative_ontology:measurement(legi_tr_t24, legitimate_knowledge_boundary__hybrid_coproduction_reading, theater_ratio, 24, 0.41).
narrative_ontology:measurement(legi_tr_t30, legitimate_knowledge_boundary__hybrid_coproduction_reading, theater_ratio, 30, 0.44).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimate_knowledge_boundary__hybrid_coproduction_reading, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(legi_be_t6, legitimate_knowledge_boundary__hybrid_coproduction_reading, base_extractiveness, 6, 0.36).
narrative_ontology:measurement(legi_be_t12, legitimate_knowledge_boundary__hybrid_coproduction_reading, base_extractiveness, 12, 0.43).
narrative_ontology:measurement(legi_be_t18, legitimate_knowledge_boundary__hybrid_coproduction_reading, base_extractiveness, 18, 0.49).
narrative_ontology:measurement(legi_be_t24, legitimate_knowledge_boundary__hybrid_coproduction_reading, base_extractiveness, 24, 0.53).
narrative_ontology:measurement(legi_be_t30, legitimate_knowledge_boundary__hybrid_coproduction_reading, base_extractiveness, 30, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t0, legitimate_knowledge_boundary__hybrid_coproduction_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(legi_su_t6, legitimate_knowledge_boundary__hybrid_coproduction_reading, suppression_requirement, 6, 0.3).
narrative_ontology:measurement(legi_su_t12, legitimate_knowledge_boundary__hybrid_coproduction_reading, suppression_requirement, 12, 0.37).
narrative_ontology:measurement(legi_su_t18, legitimate_knowledge_boundary__hybrid_coproduction_reading, suppression_requirement, 18, 0.43).
narrative_ontology:measurement(legi_su_t24, legitimate_knowledge_boundary__hybrid_coproduction_reading, suppression_requirement, 24, 0.48).
narrative_ontology:measurement(legi_su_t30, legitimate_knowledge_boundary__hybrid_coproduction_reading, suppression_requirement, 30, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimate_knowledge_boundary__hybrid_coproduction_reading, identity_coordination).
narrative_ontology:affects_constraint(legitimate_knowledge_boundary__hybrid_coproduction_reading, legitimate_knowledge_boundary__credentialed_expertise_reading).
narrative_ontology:affects_constraint(legitimate_knowledge_boundary__hybrid_coproduction_reading, legitimate_knowledge_boundary__experiential_pluralism_reading).

% DUAL FORMULATION NOTE:
% The legitimate_knowledge_boundary kernel decomposes into separate readings, each a constraint with its own epsilon, beneficiary/victim structure, and type. This file is the hybrid co-production reading; the siblings are linked above. They are not one constraint viewed from different angles: their referent is the same standing arrangement, but each reading's account of who pays and who collects differs, and so does epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
