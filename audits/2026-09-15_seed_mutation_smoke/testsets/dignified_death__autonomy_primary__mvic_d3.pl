% ============================================================================
% CONSTRAINT STORY: dignified_death__autonomy_primary__mvic_d3
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignified_death__autonomy_primary__mvic_d3, []).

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
 *   constraint_id: dignified_death__autonomy_primary__mvic_d3
 *   human_readable: Autonomy Primary: Dignity in Self-Determination
 *   domain: bioethics/medical_law/political_philosophy
 *
 * SUMMARY:
 *   This constraint story represents the autonomy_primary reading of the
 *   dignified_death kernel, where dignity is grounded in self-determination
 *   and the suffering individual holds final authority over the timing and
 *   method of death. The constraint operates as a tangled_rope: it
 *   coordinates a regulated pathway for end-of-life decisions (coordination
 *   function) while extracting compliance from those denied exit through
 *   active enforcement by the state and medical gatekeeping (asymmetric
 *   extraction). The Ossary Ferrymen's Guild, as agenda_setter, bears the
 *   administrative burden of gatekeeping without benefit, illustrating
 *   institutional inertia in a system where the state extracts moral
 *   authority and the autonomous agent benefits when access is granted.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignified_death__autonomy_primary__mvic_d3, 0.5).
domain_priors:suppression_score(dignified_death__autonomy_primary__mvic_d3, 0.7).
domain_priors:theater_ratio(dignified_death__autonomy_primary__mvic_d3, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d3, extractiveness, 0.5).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d3, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d3, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d3, accessibility_collapse, 0.8).
narrative_ontology:constraint_metric(dignified_death__autonomy_primary__mvic_d3, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignified_death__autonomy_primary__mvic_d3, tangled_rope).
narrative_ontology:human_readable(dignified_death__autonomy_primary__mvic_d3, "Autonomy Primary: Dignity in Self-Determination").
narrative_ontology:topic_domain(dignified_death__autonomy_primary__mvic_d3, "bioethics/medical_law/political_philosophy").

domain_priors:requires_active_enforcement(dignified_death__autonomy_primary__mvic_d3).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignified_death__autonomy_primary__mvic_d3, 'd6815dec-48ac-4ab5-8066-b107ed2ad326').
narrative_ontology:cs_kernel_codification('d6815dec-48ac-4ab5-8066-b107ed2ad326', formalized).
narrative_ontology:cs_authority_grounding('d6815dec-48ac-4ab5-8066-b107ed2ad326', extraction).
narrative_ontology:cs_interpretation_layer_present('d6815dec-48ac-4ab5-8066-b107ed2ad326').
narrative_ontology:cs_reading_relation('d6815dec-48ac-4ab5-8066-b107ed2ad326', dignified_death__sanctity_primary__mvic_d3, forecloses).
narrative_ontology:cs_reading_relation('d6815dec-48ac-4ab5-8066-b107ed2ad326', dignified_death__relational_autonomy__mvic_d3, influences).
narrative_ontology:cs_axiom('d6815dec-48ac-4ab5-8066-b107ed2ad326', foundational, suffering_individual_final_authority).
narrative_ontology:cs_axiom_status(suffering_individual_final_authority, holdable).
narrative_ontology:cs_axiom_grounding('d6815dec-48ac-4ab5-8066-b107ed2ad326', suffering_individual_final_authority, deontological).
narrative_ontology:cs_axiom('d6815dec-48ac-4ab5-8066-b107ed2ad326', foundational, self_determination_as_dignity).
narrative_ontology:cs_axiom_status(self_determination_as_dignity, holdable).
narrative_ontology:cs_axiom_grounding('d6815dec-48ac-4ab5-8066-b107ed2ad326', self_determination_as_dignity, deontological).
narrative_ontology:cs_reference_frame('d6815dec-48ac-4ab5-8066-b107ed2ad326', liberal_autonomy_framework).
narrative_ontology:cs_drift_state('d6815dec-48ac-4ab5-8066-b107ed2ad326', contemporary_bioethics_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('d6815dec-48ac-4ab5-8066-b107ed2ad326', '').
narrative_ontology:cs_kernel_id(dignified_death__autonomy_primary__mvic_d3, dignified_death).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mvic_d3, autonomous_agent).
narrative_ontology:constraint_victim(dignified_death__autonomy_primary__mvic_d3, denied_exit_individual).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mvic_d3, medical_profession).
narrative_ontology:constraint_beneficiary(dignified_death__autonomy_primary__mvic_d3, anti_euthanasia_advocacy).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mvic_d3, bodily_integrity_principle).
narrative_ontology:constraint_vindicates(dignified_death__autonomy_primary__mvic_d3, informed_consent_norm).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The individual experiencing unbearable suffering who seeks control over the timing and method of death. They benefit from legal pathways that recognize self-determination as paramount, gaining relief from prolonged suffering when access is granted. Their exit is mobile where laws permit, but constrained where prohibitions exist.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d3, autonomous_agent, beneficiary,
    moderate, biographical, mobile, national).

% The suffering individual whose request for assisted death is denied by legal or medical gatekeeping. They bear the cost of prolonged suffering against their will, unable to exit the constraint. They receive no benefit from the arrangement and are structurally victimized by its enforcement.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d3, denied_exit_individual, payer,
    powerless, biographical, trapped, national).

% The Ossary Ferrymen's Guild administers the eligibility criteria and gatekeeping process for assisted death. They enforce medical and procedural safeguards but receive no direct benefit from the constraint's operation. Their members carry the administrative and moral burdens of gatekeeping without profit.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d3, ossary_ferrymen_guild, agenda_setter,
    organized, generational, constrained, national).

% The state enforces prohibitions on assisted death through criminal law and medical regulation. It benefits from upholding the sanctity_of_life doctrine as a foundational legal principle, gaining moral authority and social cohesion. It does not bear the costs of individual suffering but extracts compliance through coercive power.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d3, state_authority, agenda_setter,
    institutional, civilizational, analytical, national).

% Physicians and healthcare institutions involved in end-of-life care. They benefit from legal protection and professional autonomy when acting within prohibitions, but may incur moral injury or legal risk when assisting death. They are positioned as gatekeepers who enforce eligibility criteria while also claiming to alleviate suffering through palliative care.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d3, medical_profession, agenda_setter,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(dignified_death__autonomy_primary__mvic_d3, medical_profession, beneficiary).

% Organizations and movements that oppose assisted death on religious, ethical, or slippery-slope grounds. They benefit from the constraint's persistence through increased membership, funding, and influence in shaping bioethics discourse. They do not administer the constraint but gain from its continuation as a moral victory.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d3, anti_euthanasia_advocacy, beneficiary,
    organized, generational, arbitrage, national).

% Groups concerned that assisted death laws could pressure disabled individuals toward death due to societal ableism or inadequate support. They are excluded from formal gatekeeping roles but would object if present, arguing that the constraint masks coercive social pressures as choice.
narrative_ontology:constraint_stakeholder(dignified_death__autonomy_primary__mvic_d3, disability_rights_advocacy, excluded,
    moderate, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dignified_death__autonomy_primary__mvic_d3, state_authority).
narrative_ontology:fixing_cost_class(dignified_death__autonomy_primary__mvic_d3, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a regulated pathway for end-of-life decisions that balances individual autonomy with societal protections against coercion, slippery slopes, and devaluation of life.
% TRANSFER_FUNCTION: Moves legal and medical authority over the timing and method of death from the state and medical establishment to the suffering individual, contingent on meeting strict eligibility criteria.
% ABSENT_VOICES: Disability rights advocates and some disability justice scholars would object if present, arguing that the constraint masks structural coercion as choice and risks normalizing death as a cost-saving measure.
% DISAPPEARANCE_RATIONALE: If the constraint vanished overnight, assisted death would become unregulated, leading to potential abuses in vulnerable populations, but also immediate relief for those currently denied exit. Medical practice would shift toward individual judgment, and legal frameworks would need to address end-of-life decisions case by case.
% FOUNDING_PROBLEM: Early medical ethics and law lacked clear guidance on assisted death, leaving suffering individuals without legal recourse and physicians in fear of prosecution for alleviating distress at the end of life.
% FOUNDING_PROBLEM_CORROBORATION: Disability rights advocacy and palliative care networks attest that the founding problem of inadequate end-of-life guidance persists, noting that current laws often fail to address suffering adequately while introducing new risks of coercion.
narrative_ontology:disappearance_verdict(dignified_death__autonomy_primary__mvic_d3, world_rearranges).
narrative_ontology:founding_problem_status(dignified_death__autonomy_primary__mvic_d3, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignified_death__autonomy_primary__mvic_d3, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-09-15',
    'no_scope_rebuild_mutsmoke', 'agent/example_platform_commission.json',
    'nvidia/nemotron-3-super-120b-a12b:free', 'max_tokens=65536,temperature=model_default,reasoning=disabled').
narrative_ontology:story_seed(dignified_death__autonomy_primary__mvic_d3, 'none', 1).
narrative_ontology:epsilon_provenance(dignified_death__autonomy_primary__mvic_d3, 0.5, 'nvidia/nemotron-3-super-120b-a12b:free', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignified_death__autonomy_primary__mvic_d3_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dignified_death__autonomy_primary__mvic_d3, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dignified_death__autonomy_primary__mvic_d3_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is set at 0.50 to reflect moderate extraction: the constraint enables relief for some but imposes prolonged suffering on others denied exit. Suppression is 0.70 due to active legal and medical barriers that collapse alternatives for the denied_exit_individual. Theater ratio is 0.30, indicating that while gatekeeping involves real safeguards, a significant portion of enforcement activity defends the prohibition itself rather than preventing coercion. Accessibility collapse is 0.80, as the constraint presents a binary choice: meet rigid criteria or suffer without recourse. Resistance is 0.75, reflecting strong opposition from autonomy advocates and moral distress among physicians forced to deny requests.
 *
 * PERSPECTIVAL GAP:
 *   The autonomous agent and denied_exit_individual experience diametrically opposed realities: one gains relief through self-determination, the other suffers prolonged agony against will. The ossary_ferrymen_guild and medical_profession, though both involved in gatekeeping, differ in that the guild receives no benefit while the profession gains legal protection. The state_authority and anti_euthanasia_advocacy both benefit but through different mechanisms: the state extracts compliance and moral authority, while advocacy gains influence and resources.
 *
 * DIRECTIONALITY LOGIC:
 *   The autonomous agent is a beneficiary (d ≈ 0.2) when access is granted, gaining relief from suffering, but becomes a target (d ≈ 0.8) when denied, bearing the cost of prolonged suffering. The denied_exit_individual is a full target (d = 1.0), trapped with no exit and bearing the full cost of suffering against will. The ossary_ferrymen_guild has low directionality (d ≈ 0.1) as agenda_setter, bearing burdens without benefit. The state_authority is a beneficiary (d ≈ 0.15), extracting moral authority and social cohesion from upholding sanctity_of_life. The medical_profession has mixed directionality (d ≈ 0.4), benefiting from legal protection but risking moral injury. Anti_euthanasia_advocacy is a beneficiary (d ≈ 0.1), gaining influence and funding from the constraint's persistence.
 *
 * MANDATROPHY ANALYSIS:
 *   The constraint exhibits mandatrophy: its original function of providing a compassionate, regulated pathway for assisted death has atrophied in many jurisdictions into a barrier that denies exit to those who qualify. Persistence is due to the state_authority's extraction of moral authority and the anti_euthanasia_advocacy's institutional commitment to sanctity_of_life, not because the coordination function remains effective. The theater_ratio of 0.30 reflects this degradation — safeguards are real but increasingly serve as theater for extraction.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    autonomy_vs_sanctity_kernel_split,
    'Is the dignified_death kernel fundamentally split between autonomy_primary and sanctity_primary readings, such that no single framework can hold both?',
    'Cross-cultural longitudinal studies of end-of-life decision-making in jurisdictions with varying legal frameworks, assessing whether autonomy and sanctity readings produce mutually exclusive legal outcomes.',
    'If the readings are structurally incompatible (forecloses), then the kernel admits no unified constraint; each reading must be modeled as a separate constraint with distinct ε and stakeholder sets.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(autonomy_vs_sanctity_kernel_split, conceptual, 'Whether the autonomy and sanctity readings of dignified_death are logically incompatible in any single legal-ethical framework.').

omega_variable(
    relational_autonomy_influence,
    'Does the relational_autonomy reading create structural pressure on the autonomy_primary reading by shifting legitimacy toward procedural safeguards and relational decision-making?',
    'Policy diffusion tracking: jurisdictions that adopt relational_autonomy-inspired safeguards (e.g., mandatory counseling, cooling-off periods) and whether these subsequently influence autonomy_primary frameworks to incorporate similar procedural elements.',
    'If the relational_autonomy reading influences the autonomy_primary reading, then the latter’s ε may decrease over time as safeguards reduce coercion, or increase if safeguards become more restrictive.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(relational_autonomy_influence, empirical, 'Whether the relational_autonomy reading exerts downstream structural pressure on the autonomy_primary reading without foreclosing it.').

omega_variable(
    ossary_ferrymen_guild_burden,
    'Is the burden borne by the Ossary Ferrymen''s Guild structural (administrative complexity, moral weight of gatekeeping) or internalized (professional identity fusion with the role of gatekeeper)?',
    'Post-exit surveys of former guild members: if burden persists after leaving the role, reclassify as partially internalized; if burden lifts, it is primarily structural.',
    'If internalized, the guild’s effective suppression is higher than the structural measure suggests, as members carry the gatekeeping mindset beyond their tenure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ossary_ferrymen_guild_burden, empirical, 'Whether the suppression experienced by the Ossary Ferrymen''s Guild is structural or internalized.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignified_death__autonomy_primary__mvic_d3, 0, 40).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignified_death__autonomy_primary__mvic_d3, theater_ratio, 0, 0.2).
narrative_ontology:measurement(dign_tr_t10, dignified_death__autonomy_primary__mvic_d3, theater_ratio, 10, 0.22).
narrative_ontology:measurement(dign_tr_t20, dignified_death__autonomy_primary__mvic_d3, theater_ratio, 20, 0.25).
narrative_ontology:measurement(dign_tr_t30, dignified_death__autonomy_primary__mvic_d3, theater_ratio, 30, 0.28).
narrative_ontology:measurement(dign_tr_t40, dignified_death__autonomy_primary__mvic_d3, theater_ratio, 40, 0.3).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignified_death__autonomy_primary__mvic_d3, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(dign_be_t10, dignified_death__autonomy_primary__mvic_d3, base_extractiveness, 10, 0.4).
narrative_ontology:measurement(dign_be_t20, dignified_death__autonomy_primary__mvic_d3, base_extractiveness, 20, 0.45).
narrative_ontology:measurement(dign_be_t30, dignified_death__autonomy_primary__mvic_d3, base_extractiveness, 30, 0.48).
narrative_ontology:measurement(dign_be_t40, dignified_death__autonomy_primary__mvic_d3, base_extractiveness, 40, 0.5).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignified_death__autonomy_primary__mvic_d3, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(dign_su_t10, dignified_death__autonomy_primary__mvic_d3, suppression_requirement, 10, 0.55).
narrative_ontology:measurement(dign_su_t20, dignified_death__autonomy_primary__mvic_d3, suppression_requirement, 20, 0.6).
narrative_ontology:measurement(dign_su_t30, dignified_death__autonomy_primary__mvic_d3, suppression_requirement, 30, 0.65).
narrative_ontology:measurement(dign_su_t40, dignified_death__autonomy_primary__mvic_d3, suppression_requirement, 40, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */


/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
