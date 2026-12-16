% ============================================================================
% CONSTRAINT STORY: udhr_article_3__positive_entitlement_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_udhr_article_3__positive_entitlement_reading, []).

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
 *   constraint_id: udhr_article_3__positive_entitlement_reading
 *   human_readable: Article 3 Positive-Entitlement Reading: State Duty to Provide the Material Conditions of Life and Security
 *   domain: law/human_rights
 *
 * SUMMARY:
 *   Article 3 of the Universal Declaration of Human Rights states that
 *   everyone has the right to life, liberty and security of person. This
 *   constraint is the positive-entitlement reading of that text: life and
 *   security are not satisfied by state abstention, and the state must
 *   provide the material conditions (welfare, health care, housing) without
 *   which the right is nominal. The story models the operative arrangement
 *   the reading justifies and is applied through: constitutional and
 *   treaty-based welfare guarantees, administered by courts, welfare
 *   agencies, and treaty bodies, funded by taxation, and politically bundled
 *   with speech restrictions defended as equal protection. Metrics describe
 *   the arrangement as it actually operates, not as its advocates idealize
 *   it; the claimed type is authored independently.
 *
 * KEY AGENTS:
 *   - constitutional_court: agenda setter (institutional/analytical) - interprets the right and can order provision
 *   - welfare_state_administration: agenda setter and administrative beneficiary (institutional/analytical) - converts the right into eligibility and delivery
 *   - human_rights_treaty_bodies: global agenda setter (institutional/analytical) - declares the reading's content in international interpretation
 *   - vulnerable_groups: primary recipient and secondary payer (powerless/constrained) - receives provision under conditionality
 *   - human_rights_advocacy_network: organized beneficiary (organized/mobile) - gains standing and funding from expansion
 *   - net_fiscal_contributors: primary payer (powerful/mobile) - funds transfers through taxation
 *   - restricted_speakers: payer (moderate/constrained) - bears bundled speech restrictions
 *   - future_generations: excluded seat (powerless/trapped) - inherits commitments without voice
 *   - non_citizen_residents: excluded seat (powerless/constrained) - pays in without standing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(udhr_article_3__positive_entitlement_reading, 0.65).
domain_priors:suppression_score(udhr_article_3__positive_entitlement_reading, 0.6).
domain_priors:theater_ratio(udhr_article_3__positive_entitlement_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(udhr_article_3__positive_entitlement_reading, extractiveness, 0.65).
narrative_ontology:constraint_metric(udhr_article_3__positive_entitlement_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(udhr_article_3__positive_entitlement_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(udhr_article_3__positive_entitlement_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(udhr_article_3__positive_entitlement_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(udhr_article_3__positive_entitlement_reading, tangled_rope).
narrative_ontology:human_readable(udhr_article_3__positive_entitlement_reading, "Article 3 Positive-Entitlement Reading: State Duty to Provide the Material Conditions of Life and Security").
narrative_ontology:topic_domain(udhr_article_3__positive_entitlement_reading, "law/human_rights").

domain_priors:requires_active_enforcement(udhr_article_3__positive_entitlement_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(udhr_article_3__positive_entitlement_reading, '39aa7093-6ed2-41af-bff8-64b2d1969bf8').
narrative_ontology:cs_kernel_codification('39aa7093-6ed2-41af-bff8-64b2d1969bf8', fixed_text).
narrative_ontology:cs_authority_grounding('39aa7093-6ed2-41af-bff8-64b2d1969bf8', lineage).
narrative_ontology:cs_interpretation_layer_present('39aa7093-6ed2-41af-bff8-64b2d1969bf8').
narrative_ontology:cs_reading_relation('39aa7093-6ed2-41af-bff8-64b2d1969bf8', udhr_article_3__negative_liberty_reading, influences).
narrative_ontology:cs_reading_relation('39aa7093-6ed2-41af-bff8-64b2d1969bf8', udhr_article_3__procedural_hybrid_reading, coexists_with).
narrative_ontology:cs_axiom('39aa7093-6ed2-41af-bff8-64b2d1969bf8', foundational, material_conditions_constitutive_of_life).
narrative_ontology:cs_axiom_status(material_conditions_constitutive_of_life, holdable).
narrative_ontology:cs_axiom_grounding('39aa7093-6ed2-41af-bff8-64b2d1969bf8', material_conditions_constitutive_of_life, deontological).
narrative_ontology:cs_axiom('39aa7093-6ed2-41af-bff8-64b2d1969bf8', foundational, state_bears_positive_provision_duty).
narrative_ontology:cs_axiom_status(state_bears_positive_provision_duty, holdable).
narrative_ontology:cs_axiom_grounding('39aa7093-6ed2-41af-bff8-64b2d1969bf8', state_bears_positive_provision_duty, deontological).
narrative_ontology:cs_axiom('39aa7093-6ed2-41af-bff8-64b2d1969bf8', secondary, courts_may_enforce_positive_duties).
narrative_ontology:cs_axiom_status(courts_may_enforce_positive_duties, holdable).
narrative_ontology:cs_axiom_grounding('39aa7093-6ed2-41af-bff8-64b2d1969bf8', courts_may_enforce_positive_duties, conventional).
narrative_ontology:cs_reference_frame('39aa7093-6ed2-41af-bff8-64b2d1969bf8', material_prerequisites_of_life_and_security).
narrative_ontology:cs_drift_state('39aa7093-6ed2-41af-bff8-64b2d1969bf8', contemporary_realization_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('39aa7093-6ed2-41af-bff8-64b2d1969bf8', '').
narrative_ontology:cs_kernel_id(udhr_article_3__positive_entitlement_reading, udhr_article_3).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(udhr_article_3__positive_entitlement_reading, vulnerable_groups).
narrative_ontology:constraint_beneficiary(udhr_article_3__positive_entitlement_reading, human_rights_advocacy_network).
narrative_ontology:constraint_beneficiary(udhr_article_3__positive_entitlement_reading, welfare_state_administration).
narrative_ontology:constraint_victim(udhr_article_3__positive_entitlement_reading, net_fiscal_contributors).
narrative_ontology:constraint_victim(udhr_article_3__positive_entitlement_reading, restricted_speakers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(udhr_article_3__positive_entitlement_reading, vulnerable_groups).
narrative_ontology:constraint_vindicates(udhr_article_3__positive_entitlement_reading, indivisibility_of_human_rights).
narrative_ontology:constraint_vindicates(udhr_article_3__positive_entitlement_reading, material_prerequisites_of_effective_liberty).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decides what Article 3 requires of the state, including whether it creates enforceable duties to provide welfare, health care, or housing. Its authority grows when it reads the text expansively and it can order the state to spend, but it depends on the other branches to deliver and on public acceptance to remain authoritative.
narrative_ontology:constraint_stakeholder(udhr_article_3__positive_entitlement_reading, constitutional_court, agenda_setter,
    institutional, generational, analytical, national).

% Turns the right into eligibility rules, payments, clinics, and housing placements. It decides who qualifies, what conditions they must meet, and how long they wait. It is funded from the same tax base as the transfers it handles and defends its budget and discretion as the condition of delivery; claimants depend on it and it cannot be abolished without ending the provision.
narrative_ontology:constraint_stakeholder(udhr_article_3__positive_entitlement_reading, welfare_state_administration, agenda_setter,
    institutional, generational, analytical, national).
narrative_ontology:stakeholder_secondary_role(udhr_article_3__positive_entitlement_reading, welfare_state_administration, beneficiary).

% Interpret Article 3 internationally through general comments and reviews of state reports. They declare minimum essential levels and criticize states that fall short, without police or budget of their own. Their standing depends on states continuing to accept the interpretive process, and their pronouncements shape how domestic courts and claimants argue.
narrative_ontology:constraint_stakeholder(udhr_article_3__positive_entitlement_reading, human_rights_treaty_bodies, agenda_setter,
    institutional, generational, analytical, global).

% Receive cash transfers, health care, and housing through the state, and along with them means tests, work conditions, appointments, household surveillance, and waiting lists. Leaving the system means giving up the help; contesting it means navigating an apparatus with far more information and time than they have. Their need is the justification every seat cites.
narrative_ontology:constraint_stakeholder(udhr_article_3__positive_entitlement_reading, vulnerable_groups, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(udhr_article_3__positive_entitlement_reading, vulnerable_groups, payer).

% Litigates, campaigns, and drafts standards that expand the reading. Its funding, staff, and public standing grow when courts and treaty bodies adopt it. It moves between jurisdictions and institutions and speaks in the name of people it does not administer.
narrative_ontology:constraint_stakeholder(udhr_article_3__positive_entitlement_reading, human_rights_advocacy_network, beneficiary,
    organized, biographical, mobile, global).

% Pay the taxes that fund the transfers and the apparatus. They can move capital, residence, or both, and they organize politically against expansions they expect to bear. They also benefit from the stability and public health that provision buys, and their opposition is cited as evidence that the duties need constitutional protection from majoritarian resistance.
narrative_ontology:constraint_stakeholder(udhr_article_3__positive_entitlement_reading, net_fiscal_contributors, payer,
    powerful, generational, mobile, national).

% Are fined, prosecuted, or de-platformed for expression the same legal order classifies as hate speech. They bear penalties without the leverage of institutional litigants, and relocating jurisdiction is costly. Their restriction is defended as a condition of the equal security the reading promises to vulnerable groups.
narrative_ontology:constraint_stakeholder(udhr_article_3__positive_entitlement_reading, restricted_speakers, payer,
    moderate, biographical, constrained, national).

% Inherit the entitlement commitments, debt, and administrative structure built to serve them. They have no seat in the negotiations that set their obligations, and their interests are invoked by both defenders and critics of expansion. Their situation is fixed by choices made before they exist.
narrative_ontology:constraint_stakeholder(udhr_article_3__positive_entitlement_reading, future_generations, excluded,
    powerless, generational, trapped, national).

% Live and work inside the jurisdiction, paying consumption and payroll taxes that fund provision, while eligibility rules often exclude them from the benefits they finance. They have no vote on the constitutional interpretation and limited standing to litigate it, and leaving the country is possible but costly.
narrative_ontology:constraint_stakeholder(udhr_article_3__positive_entitlement_reading, non_citizen_residents, excluded,
    powerless, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(udhr_article_3__positive_entitlement_reading, vulnerable_groups).
narrative_ontology:fixing_cost_class(udhr_article_3__positive_entitlement_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Pools social insurance and public provision for life-risks no individual can carry alone (illness, disability, unemployment, homelessness), and coordinates who contributes, who receives, and on what conditions.
% TRANSFER_FUNCTION: Moves tax revenue and administrative capacity from net fiscal contributors to vulnerable recipients and to the agencies that deliver services; moves interpretive authority to courts and treaty bodies; and in its speech component, moves expressive latitude from restricted speakers to groups designated as protected.
% ABSENT_VOICES: Future generations inherit fiscal commitments with no seat, and non-citizen residents pay into the system while standing largely outside the beneficiary circle. Both excluded seats would object to open-ended obligations and to benefit exclusions, but neither has a vote or standing in the bodies that set the reading's content.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, constitutional welfare jurisprudence, entitlement litigation, and the administrative apparatus justified by it would be reorganized under other readings; claimants would lose enforceable claims and budgets would be reallocated. The underlying material needs would persist, but legal channels, agency mandates, and the advocacy economy would rearrange substantially.
% FOUNDING_PROBLEM: Mass destitution and insecurity after the Depression and the Second World War showed that formal non-interference left people free to starve and die of preventable illness; the drafters sought to state life and security as substantive rather than merely procedural.
% FOUNDING_PROBLEM_CORROBORATION: Material deprivation is attested outside the benefiting interpretive community by ICESCR reporting, WHO and ILO mortality and labor data, and the UN Special Rapporteur on extreme poverty. Critics who prefer the abstention-only account of Article 3 dispute whether it is the right instrument, but no one disputes that the problem persists.
narrative_ontology:disappearance_verdict(udhr_article_3__positive_entitlement_reading, world_rearranges).
narrative_ontology:founding_problem_status(udhr_article_3__positive_entitlement_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(udhr_article_3__positive_entitlement_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(udhr_article_3__positive_entitlement_reading, 'none', 1).
narrative_ontology:epsilon_provenance(udhr_article_3__positive_entitlement_reading, 0.65, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(udhr_article_3__positive_entitlement_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(udhr_article_3__positive_entitlement_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(udhr_article_3__positive_entitlement_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.65) is high because the arrangement transfers a large share of social product and vests discretionary control over recipients' lives in administrators; suppression (0.60) is high because compliance rests on tax enforcement, conditionality, and speech regulation, even though coercion is normalized rather than violent. Accessibility collapse (0.52) is moderate: private insurance, charity, mutual aid, and abstention-only regimes remain available but scale poorly against life-risks because of adverse selection and free riding. Resistance (0.55) is substantial: property and expression interests organize against expansion, and recipients resist conditionality. Theater ratio (0.44) reflects a large declaratory and interpretive output whose budget effects lag. The measurement series share one grid [0, 15, 30, 45, 60, 75]; extractiveness, theater, and suppression requirement all rise as entitlements were juridified and the enforcement apparatus matured. Claimed type is not tuned to these values.
 *
 * PERSPECTIVAL GAP:
 *   The same structural data compute differently by seat. To the court, the administration, and the treaty bodies the arrangement is lawful provision and necessary adjudication; to fiscal contributors it is compulsory transfer with weak fiscal accountability; to restricted speakers it is censorship administered by a coalition; to vulnerable groups it is at once the only source of material help and an apparatus of surveillance and conditionality. Power, exit options, and role differ across these seats, so the engine derives different directionalities and per-seat classifications from one constraint. This story does not adjudicate which seat sees truly.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where the arrangement delivers something: vulnerable groups receive transfers, care, and housing (their constrained exit keeps them from sitting at the extreme beneficiary end); the advocacy network gains standing, funding, and authority it can carry across jurisdictions; the administration gains budget and discretion, though it is legally bound. Payers are net fiscal contributors, who fund the arrangement but hold high power and mobility that damp their effective burden, and restricted speakers, who bear penalties with little exit. Courts and treaty bodies are agenda setters with analytical exit; future generations and non-citizen residents are excluded seats without voice. The beneficiary/victim declarations are structural, not rhetorical: the same arrangement that delivers provision also imposes the costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The coordination function is genuine: pooled insurance against life-risks solves a collective-action problem that neither markets nor charity handle well, which rules out classifying the arrangement as pure extraction. But the enforcement apparatus, the administrative discretion, and the bundled speech restrictions are equally real, which rules out pure coordination. Tangled Rope records both. It is not Piton: provision is functional rather than merely theatrical, and concentrated parties both gain and lose enough to contest it. The founding problem is live, so the R5 mismatch check raises no capture flag; the open question is whether the administrative apparatus outlives its service function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings of udhr_article_3 located: in the substantive content of ''life and security of person'', or in who is authorized to determine that content?',
    'Compare this reading''s beneficiary/victim declarations, exit options, and epsilon with the sibling stories'' authored structures: if the differences trace to the state-duty premise the disagreement is substantive; if they trace to justiciability and institutional authority it is procedural.',
    'If institutional, the readings coexist as enforcement models of one shared substantive commitment rather than as competing accounts of Article 3; if substantive, they are mutually limiting interpretations of the same clause.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading of the udhr_article_3 kernel (positive_entitlement_reading); locates where the readings actually diverge.').

omega_variable(
    administrative_capture_incidence,
    'Do the material transfers reach vulnerable groups, or does the administering apparatus capture the extraction as institutional rents?',
    'Incidence analysis comparing delivered transfers with administrative overhead and staffing growth across welfare states, plus cross-national comparison of provider-coalition influence on entitlement design.',
    'If capture dominates, the receipt of gains shifts from recipients to the administration and the arrangement''s extraction component outweighs its coordination function; if delivery dominates, the coordination account is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(administrative_capture_incidence, empirical, 'Whether the extraction accrues to recipients or to the administrative apparatus.').

omega_variable(
    justiciability_vs_aspiration,
    'Is the positive reading enforceable by courts, or merely aspirational, so that the rights discourse is performative relative to budgets?',
    'Comparative data on social-rights litigation outcomes and budget effects (South Africa, Colombia, India) and implementation studies of court orders.',
    'If aspirational, theater_ratio should read higher and the coordination function is thinner; if justiciable, the administrative and fiscal effects are real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(justiciability_vs_aspiration, empirical, 'Whether courts can enforce positive duties or only declare them.').

omega_variable(
    constraint_framing_ambiguity,
    'Is the constraint the operative welfare-state regime justified by positive rights, or the interpretive-professional practice of reading Article 3 as a source of state duties?',
    'Specify the constraint by failure mode: if removing the interpretive community collapses it, the practice framing is correct; if removing budgets and agencies collapses it, the regime framing is correct.',
    'Under the regime framing the payers are fiscal contributors and restricted speakers and the gainers are recipients; under the practice framing the extraction is professional authority and the payers are rival interpreters. The declared values follow the regime framing.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(constraint_framing_ambiguity, conceptual, 'Two coherent framings of what the constraint is; declared values follow the operative-regime framing.').

omega_variable(
    speech_restriction_bundling,
    'Is speech restriction structurally part of the positive-entitlement reading of Article 3, or an independent constraint bundled by the same political coalition?',
    'Check whether jurisdictions adopting constitutional welfare guarantees also restrict expression, and separate the legal bases (Article 3 versus limitation clauses and equality provisions).',
    'If independent, restricted speakers should be modeled in a separate constraint and this story''s victim set narrows to fiscal contributors; if intrinsic, the bundling is structural and stays.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(speech_restriction_bundling, conceptual, 'Whether the speech-restriction component is intrinsic to this reading or a coalition bundle.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(udhr_article_3__positive_entitlement_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(udhr_tr_t0, udhr_article_3__positive_entitlement_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(udhr_tr_t15, udhr_article_3__positive_entitlement_reading, theater_ratio, 15, 0.22).
narrative_ontology:measurement(udhr_tr_t30, udhr_article_3__positive_entitlement_reading, theater_ratio, 30, 0.29).
narrative_ontology:measurement(udhr_tr_t45, udhr_article_3__positive_entitlement_reading, theater_ratio, 45, 0.35).
narrative_ontology:measurement(udhr_tr_t60, udhr_article_3__positive_entitlement_reading, theater_ratio, 60, 0.4).
narrative_ontology:measurement(udhr_tr_t75, udhr_article_3__positive_entitlement_reading, theater_ratio, 75, 0.44).

% Extraction over time
narrative_ontology:measurement(udhr_be_t0, udhr_article_3__positive_entitlement_reading, base_extractiveness, 0, 0.32).
narrative_ontology:measurement(udhr_be_t15, udhr_article_3__positive_entitlement_reading, base_extractiveness, 15, 0.42).
narrative_ontology:measurement(udhr_be_t30, udhr_article_3__positive_entitlement_reading, base_extractiveness, 30, 0.5).
narrative_ontology:measurement(udhr_be_t45, udhr_article_3__positive_entitlement_reading, base_extractiveness, 45, 0.57).
narrative_ontology:measurement(udhr_be_t60, udhr_article_3__positive_entitlement_reading, base_extractiveness, 60, 0.62).
narrative_ontology:measurement(udhr_be_t75, udhr_article_3__positive_entitlement_reading, base_extractiveness, 75, 0.65).

% Suppression requirement over time
narrative_ontology:measurement(udhr_su_t0, udhr_article_3__positive_entitlement_reading, suppression_requirement, 0, 0.34).
narrative_ontology:measurement(udhr_su_t15, udhr_article_3__positive_entitlement_reading, suppression_requirement, 15, 0.42).
narrative_ontology:measurement(udhr_su_t30, udhr_article_3__positive_entitlement_reading, suppression_requirement, 30, 0.5).
narrative_ontology:measurement(udhr_su_t45, udhr_article_3__positive_entitlement_reading, suppression_requirement, 45, 0.55).
narrative_ontology:measurement(udhr_su_t60, udhr_article_3__positive_entitlement_reading, suppression_requirement, 60, 0.58).
narrative_ontology:measurement(udhr_su_t75, udhr_article_3__positive_entitlement_reading, suppression_requirement, 75, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(udhr_article_3__positive_entitlement_reading, resource_allocation).
narrative_ontology:affects_constraint(udhr_article_3__positive_entitlement_reading, udhr_article_3__negative_liberty_reading).
narrative_ontology:affects_constraint(udhr_article_3__positive_entitlement_reading, udhr_article_3__procedural_hybrid_reading).

% DUAL FORMULATION NOTE:
% Article 3 is a contested kernel decomposed into separate readings (negative liberty, positive entitlement, procedural hybrid), each authored as its own constraint with its own epsilon, beneficiary/victim structure, and stakeholders, and linked here as a family rather than folded into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
