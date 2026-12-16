% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__hybrid_encoding_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__hybrid_encoding_reading, []).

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
 *   constraint_id: catastrophe_memory_survival__hybrid_encoding_reading
 *   human_readable: Catastrophe Memory Survival through Hybrid Ritual Encoding
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   A community maintains a catastrophe-memory ritual that operates on two
 *   registers at once: symbolic boundary maintenance (who belongs, what is
 *   commemorated, how continuity is marked) and embedded practical knowledge
 *   (timing, storage, kinship protocols, adaptation strategies). This story
 *   is the hybrid_encoding_reading of the catastrophe_memory_survival kernel:
 *   its claim is that survival depends on both registers and that separating
 *   them for analysis, funding, or classification destroys the object being
 *   preserved. The epsilon referent is the standing arrangement under
 *   contest, the ritual practice as it actually operates, assessed by this
 *   reading's own lights, not the reading's preferred alternative. The
 *   sibling readings, symbol_survival_reading and
 *   competence_transmission_reading, each credit one register as the carrier
 *   of survival; this reading credits the joint mechanism. The constraint is
 *   not pure coordination: the same structure that preserves the community's
 *   memory and competence places the transmission load on initiates and keeps
 *   outside analysts from the knowledge they need to describe it.
 *
 * KEY AGENTS:
 *   - hybrid_ritual_communities: primary beneficiary (organized/constrained) â receives the survival benefit of the dual register and carries the maintenance burden through its initiates
 *   - ritual_knowledge_holders: administrator (moderate/identity_locked) â controls transmission and gatekeeping and converts initiates' labor into authority
 *   - dual_register_initiates: internal payer (powerless/constrained) â bears the double transmission load and obligatory participation
 *   - binary_classification_analysts: external payer (analytical/constrained) â forced into binary classification, excluded from the esoteric register, and defeated by the joint mechanism
 *   - heritage_funding_institutions: secondary administrator and beneficiary (institutional/mobile) â converts the practice into legible symbolic capital and can split the registers through funding categories
 *   - departing_generation_members: excluded (moderate/mobile) â would renegotiate the double burden but is not in the conversation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__hybrid_encoding_reading, 0.36).
domain_priors:suppression_score(catastrophe_memory_survival__hybrid_encoding_reading, 0.46).
domain_priors:theater_ratio(catastrophe_memory_survival__hybrid_encoding_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading, extractiveness, 0.36).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading, suppression_requirement, 0.46).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(catastrophe_memory_survival__hybrid_encoding_reading, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__hybrid_encoding_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_survival__hybrid_encoding_reading, "Catastrophe Memory Survival through Hybrid Ritual Encoding").
narrative_ontology:topic_domain(catastrophe_memory_survival__hybrid_encoding_reading, "religious_studies/collective_memory/ritual_practice").

domain_priors:requires_active_enforcement(catastrophe_memory_survival__hybrid_encoding_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__hybrid_encoding_reading, '3647f0b3-3e19-4c33-b40f-8e33fac34edc').
narrative_ontology:cs_kernel_codification('3647f0b3-3e19-4c33-b40f-8e33fac34edc', implicit).
narrative_ontology:cs_authority_grounding('3647f0b3-3e19-4c33-b40f-8e33fac34edc', practice).
narrative_ontology:cs_interpretation_layer_present('3647f0b3-3e19-4c33-b40f-8e33fac34edc').
narrative_ontology:cs_reading_relation('3647f0b3-3e19-4c33-b40f-8e33fac34edc', catastrophe_memory_survival__symbol_survival_reading, influences).
narrative_ontology:cs_reading_relation('3647f0b3-3e19-4c33-b40f-8e33fac34edc', catastrophe_memory_survival__competence_transmission_reading, influences).
narrative_ontology:cs_axiom('3647f0b3-3e19-4c33-b40f-8e33fac34edc', foundational, dual_register_necessity).
narrative_ontology:cs_axiom_status(dual_register_necessity, holdable).
narrative_ontology:cs_axiom_grounding('3647f0b3-3e19-4c33-b40f-8e33fac34edc', dual_register_necessity, empirically_contingent).
narrative_ontology:cs_axiom('3647f0b3-3e19-4c33-b40f-8e33fac34edc', secondary, register_separation_undermines_transmission).
narrative_ontology:cs_axiom_status(register_separation_undermines_transmission, holdable).
narrative_ontology:cs_axiom_grounding('3647f0b3-3e19-4c33-b40f-8e33fac34edc', register_separation_undermines_transmission, instrumental).
narrative_ontology:cs_reference_frame('3647f0b3-3e19-4c33-b40f-8e33fac34edc', integrated_dual_register_practice).
narrative_ontology:cs_drift_state('3647f0b3-3e19-4c33-b40f-8e33fac34edc', contemporary_heritage_institutionalization, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('3647f0b3-3e19-4c33-b40f-8e33fac34edc', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__hybrid_encoding_reading, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading, hybrid_ritual_communities).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading, dual_register_initiates).
narrative_ontology:constraint_victim(catastrophe_memory_survival__hybrid_encoding_reading, binary_classification_analysts).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__hybrid_encoding_reading, heritage_funding_institutions).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Maintains the catastrophe-memory ritual across generations in both registers at once: the ceremonial calendar that marks who belongs, and the practical knowledge of timing, storage, kinship obligation, and adaptation that has carried the community through repeated disasters. Receives the survival benefit of the combined practice. Exit is possible only by assimilating into surrounding society or by keeping memory without the community's competence, and both are experienced as loss.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading, hybrid_ritual_communities, beneficiary,
    organized, generational, constrained, regional).

% Administer what is transmitted and to whom: they decide when an initiate learns the ceremonial register and when the practical register, keep the esoteric portions closed, and hold authority over disputes about correct practice. Their standing depends on the practice continuing, and they receive deference and labor from initiates. Leaving the role would dissolve their social identity.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading, ritual_knowledge_holders, agenda_setter,
    moderate, generational, identity_locked, local).

% Learn both registers over years, the symbolic liturgy and the embedded practical protocols. They bear obligatory participation, restricted movement, and the double transmission load while having little say over what is taught or how. Exit means losing standing, kin recognition, and access to the knowledge that would matter in the next catastrophe.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading, dual_register_initiates, payer,
    powerless, biographical, constrained, local).

% Study, evaluate, or fund the practice from outside. Their disciplines require them to code it as either symbolic meaning-making or technical knowledge, and the hybrid practice defeats both codings. Access to the esoteric register is withheld or granted only to the symbolic surface, so their accounts are partial by construction and their models fail on the joint mechanism they cannot represent.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading, binary_classification_analysts, payer,
    analytical, biographical, constrained, global).

% Allocate recognition, protection, and money through categories such as intangible heritage or indigenous knowledge. They need the practice to be legible and exhibit-able, and they draw prestige from it. Their categories can split the registers: funding for performance while practical transmission goes unsupported.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading, heritage_funding_institutions, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_survival__hybrid_encoding_reading, heritage_funding_institutions, beneficiary).

% Have left, or are half in, the practice. They would argue for renegotiating the double burden, for teaching the practical register without the full ceremonial obligations, or for translating the knowledge into secular institutions. They are not in the conversation about how the practice is classified, funded, or transmitted, and their objection is usually heard as assimilation.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__hybrid_encoding_reading, departing_generation_members, excluded,
    moderate, biographical, mobile, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_survival__hybrid_encoding_reading, ritual_knowledge_holders).
narrative_ontology:fixing_cost_class(catastrophe_memory_survival__hybrid_encoding_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Carries a community's memory of a catastrophe and its practical competence for the next one in a single practice: the ritual marks who belongs while encoding timing, storage, kinship protocols, and adaptation strategies, so that recognition and capability travel together rather than separately.
% TRANSFER_FUNCTION: Moves labor, knowledge, and standing: initiates give years of learning and obligatory participation; knowledge holders convert transmission labor into authority; heritage institutions convert the practice into legible symbolic capital; outside analysts receive the symbolic surface or nothing. The survival benefit flows to the community as continuity.
% ABSENT_VOICES: Departing members and half-committed youth who want to renegotiate the double burden; analysts kept outside the esoteric register; the catastrophe dead, represented in the ritual but unable to contest its interpretation. In the scholarly contest, the sibling readings are also absent here: the symbolic-only and competence-only accounts would each object that the hybrid reading treats their register as insufficient.
% DISAPPEARANCE_RATIONALE: If the practice vanished overnight, the community would lose a boundary mechanism and a competence archive at the same time: knowledge holders would lose their authority's vehicle, initiates would lose their curriculum, heritage institutions would lose their object, and analysts would lose the case that defeats their binary classifications. The world rearranges because the practice is a transmission channel, not a natural fact.
% FOUNDING_PROBLEM: A catastrophe kills the generation that knows how to survive it. How does a community carry both the memory of what happened and the competence to meet the next one across generations, so that the next catastrophe is met with recognition and practical capacity rather than with a heritage display?
% FOUNDING_PROBLEM_CORROBORATION: Knowledge holders and elders attest it from inside the beneficiary community. Outside the beneficiary set: historians and folklorists document the catastrophe-memory function, disaster-risk and indigenous-knowledge researchers document the practical register, and heritage institutions attest the symbolic register. No outside authority attests the hybrid claim itself as settled: each outside attestation covers one register, and the sibling readings remain live, which is why the joint claim is authored as a reading rather than as a fact.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__hybrid_encoding_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__hybrid_encoding_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__hybrid_encoding_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_survival__hybrid_encoding_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__hybrid_encoding_reading, 0.36, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__hybrid_encoding_reading_tests).
:- end_tests(catastrophe_memory_survival__hybrid_encoding_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe a practice that is mostly coordination with real but bounded costs. Extractiveness is 0.36: the community is the beneficiary, and the payers are the initiates who carry the double transmission load and the analysts kept from the knowledge, not a captured population. Suppression is 0.46 because boundary maintenance is enforced: secrecy, sanctions for disclosure, age- and gender-graded access, obligatory participation, plus the compliance requirements that arrive with heritage recognition. Theater is 0.38 and rising across the interval because the symbolic register is cheaper to sustain than the competence register; as practical transmission thins, performance persists, which is exactly the drift the hybrid reading predicts and why it refuses to let the registers be scored separately. Accessibility collapse is 0.45: archives and secular schooling are real alternatives, but they substitute for the symbolic record better than for the embedded competence. Resistance is 0.30, from departing members, youth, and outside critique. All three temporal series share one grid (0, 12, 24, 36, 48, 60) and the final values equal the base_properties scores.
 *
 * PERSPECTIVAL GAP:
 *   From the community's seat the practice is continuity itself; from the initiates' seat it is a demanding curriculum under asymmetric authority; from the analysts' seat it is an object that will not stay in its categories; from the heritage institutions' seat it is a legible asset with fundable components; from the departing members' seat it is a burden that could be renegotiated. The engine computes per-seat classifications from the structural data (role, power, exit, scope); this commentary describes the seats and does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   hybrid_ritual_communities is the declared beneficiary: the practice subsidizes its continuity, so its directionality sits toward the beneficiary end. dual_register_initiates and binary_classification_analysts are the declared payers: initiates bear the double transmission load inside the structure, analysts bear exclusion and illegibility outside it, so both sit toward the target end. ritual_knowledge_holders sit nearer the middle: they administer the practice and draw authority from it, but their identity is fused with a role they cannot exit. heritage_funding_institutions benefit from legibility while remaining institutionally mobile. departing_generation_members are excluded rather than targeted: their objection is not in the conversation. The engine derives the actual directionality values from these declarations and exit options; no override is authored because the structural derivation is expected to capture the relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the practice's mandate has outlived its function. It has not: catastrophe memory remains relevant to the next catastrophe, and the competence register is still transmitted, though unevenly. The danger is the opposite of straightforward mandatrophy: the symbolic register can persist theatrically while the competence register atrophies, leaving a shell that still looks like survival. The hybrid reading is what keeps that drift visible. If the two registers are classified separately, symbolic continuity will be scored as survival and competence loss will be invisible, which is exactly the mislabeling this reading exists to prevent.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_disagreement_location,
    'This story is one reading of the catastrophe_memory_survival kernel; where exactly does the hybrid_encoding_reading diverge structurally from the symbol_survival_reading and the competence_transmission_reading?',
    'Compare the three compiled constraint stories with the community and interval held fixed and only the credited mechanism varied. If the siblings share the same beneficiary set and differ only in the claimed mechanism, the disagreement is located in the sufficiency claim; if they name different communities as beneficiaries, it is located in the beneficiary structure.',
    'If the disagreement is in the sufficiency claim, the readings form a genuine family over one arrangement and their epsilon values should be close. If it is in the beneficiary structure, the readings describe different arrangements and the family decomposition is wrong.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_disagreement_location, conceptual, 'Where the sibling readings of the catastrophe-memory kernel structurally diverge.').

omega_variable(
    register_separability,
    'Can the symbolic register and the competence register be empirically separated, or are they constitutively entangled in practice?',
    'Natural experiments where one register was suppressed while the other continued: communities that kept ceremony after language or land loss, and communities that received technical training without ceremonial authorization. Measure survival outcomes across generations.',
    'If separable, the hybrid reading collapses toward one of its siblings and the low epsilon it assigns to the separating operation is wrong. If entangled, the binary classification is the distortion and the hybrid reading''s claim that analysts forcing the binary bear real costs is supported.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(register_separability, empirical, 'Whether dual-register encoding is a joint mechanism or an analytic composite.').

omega_variable(
    maintenance_burden_incidence,
    'Is maintaining both registers a net benefit to the community, or a double burden whose costs fall on initiates while standing accrues to knowledge holders?',
    'Time-allocation and transmission-load data across generations, compared with communities that maintain a single register, plus exit interviews with departing members.',
    'If the double burden dominates, the community is a payer rather than a beneficiary and the constraint moves toward a capture story. If the survival benefit dominates, the low-extraction reading holds and the payers are limited to the declared seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(maintenance_burden_incidence, empirical, 'Whether hybrid maintenance is a survival benefit or a double burden.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__hybrid_encoding_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cata_tr_t0, catastrophe_memory_survival__hybrid_encoding_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(cata_tr_t12, catastrophe_memory_survival__hybrid_encoding_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(cata_tr_t24, catastrophe_memory_survival__hybrid_encoding_reading, theater_ratio, 24, 0.25).
narrative_ontology:measurement(cata_tr_t36, catastrophe_memory_survival__hybrid_encoding_reading, theater_ratio, 36, 0.3).
narrative_ontology:measurement(cata_tr_t48, catastrophe_memory_survival__hybrid_encoding_reading, theater_ratio, 48, 0.34).
narrative_ontology:measurement(cata_tr_t60, catastrophe_memory_survival__hybrid_encoding_reading, theater_ratio, 60, 0.38).

% Extraction over time
narrative_ontology:measurement(cata_be_t0, catastrophe_memory_survival__hybrid_encoding_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cata_be_t12, catastrophe_memory_survival__hybrid_encoding_reading, base_extractiveness, 12, 0.32).
narrative_ontology:measurement(cata_be_t24, catastrophe_memory_survival__hybrid_encoding_reading, base_extractiveness, 24, 0.34).
narrative_ontology:measurement(cata_be_t36, catastrophe_memory_survival__hybrid_encoding_reading, base_extractiveness, 36, 0.35).
narrative_ontology:measurement(cata_be_t48, catastrophe_memory_survival__hybrid_encoding_reading, base_extractiveness, 48, 0.36).
narrative_ontology:measurement(cata_be_t60, catastrophe_memory_survival__hybrid_encoding_reading, base_extractiveness, 60, 0.36).

% Suppression requirement over time
narrative_ontology:measurement(cata_su_t0, catastrophe_memory_survival__hybrid_encoding_reading, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(cata_su_t12, catastrophe_memory_survival__hybrid_encoding_reading, suppression_requirement, 12, 0.39).
narrative_ontology:measurement(cata_su_t24, catastrophe_memory_survival__hybrid_encoding_reading, suppression_requirement, 24, 0.41).
narrative_ontology:measurement(cata_su_t36, catastrophe_memory_survival__hybrid_encoding_reading, suppression_requirement, 36, 0.43).
narrative_ontology:measurement(cata_su_t48, catastrophe_memory_survival__hybrid_encoding_reading, suppression_requirement, 48, 0.45).
narrative_ontology:measurement(cata_su_t60, catastrophe_memory_survival__hybrid_encoding_reading, suppression_requirement, 60, 0.46).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_survival__hybrid_encoding_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_survival__hybrid_encoding_reading, symbol_survival_reading).
narrative_ontology:affects_constraint(catastrophe_memory_survival__hybrid_encoding_reading, competence_transmission_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the catastrophe_memory_survival kernel: the same ritual arrangement is read as symbolic continuity (symbol_survival_reading), practical transmission (competence_transmission_reading), or joint encoding (this reading). The hybrid reading is downstream of both: it accepts each register's function while contesting each one's sufficiency claim.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
