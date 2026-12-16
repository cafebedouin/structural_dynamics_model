% ============================================================================
% CONSTRAINT STORY: temple_sacrifice_commitment__hybrid_preparatory
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_temple_sacrifice_commitment__hybrid_preparatory, []).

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
 *   constraint_id: temple_sacrifice_commitment__hybrid_preparatory
 *   human_readable: Suspended Temple Sacrifice Commitment Maintained by Preparatory Study
 *   domain: religious/legal
 *
 * SUMMARY:
 *   The temple sacrifice commitment is the covenant obligation centered on
 *   the temple service, held across nineteen centuries in which the service
 *   cannot be performed. This reading holds that study maintains the
 *   commitment in a suspended state: the sacrificial laws are studied neither
 *   because the practice is occupied (it is not) nor because it is merely
 *   archived (it is not that either), but as preparatory exercise that keeps
 *   knowledge, institutions, and practitioners ready for a restoration the
 *   tradition expects. The concrete arrangement is the study regime:
 *   academies with curricula, scholars with stipends, donors and taxpayers
 *   with obligations, priests with preserved lineage, women excluded from the
 *   principal practice, and animals whose eventual consumption is the telos
 *   of the readiness. The arrangement genuinely coordinates: it transmits a
 *   legal-literary corpus, reproduces a community's identity, and sustains
 *   the capacity to think a practice in its absence. It also extracts: money,
 *   labor, status, and exclusion flow from the periphery toward the academies
 *   and the authority structure, which has an institutional interest in the
 *   suspension continuing, since its mandate is defined by preparation for a
 *   restoration that has not occurred.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(temple_sacrifice_commitment__hybrid_preparatory, 0.38).
domain_priors:suppression_score(temple_sacrifice_commitment__hybrid_preparatory, 0.42).
domain_priors:theater_ratio(temple_sacrifice_commitment__hybrid_preparatory, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(temple_sacrifice_commitment__hybrid_preparatory, extractiveness, 0.38).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__hybrid_preparatory, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__hybrid_preparatory, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(temple_sacrifice_commitment__hybrid_preparatory, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(temple_sacrifice_commitment__hybrid_preparatory, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(temple_sacrifice_commitment__hybrid_preparatory, tangled_rope).
narrative_ontology:human_readable(temple_sacrifice_commitment__hybrid_preparatory, "Suspended Temple Sacrifice Commitment Maintained by Preparatory Study").
narrative_ontology:topic_domain(temple_sacrifice_commitment__hybrid_preparatory, "religious/legal").

domain_priors:requires_active_enforcement(temple_sacrifice_commitment__hybrid_preparatory).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(temple_sacrifice_commitment__hybrid_preparatory, 'e1b8fa65-4fdb-4e8d-9791-501cf215a639').
narrative_ontology:cs_kernel_codification('e1b8fa65-4fdb-4e8d-9791-501cf215a639', fixed_text).
narrative_ontology:cs_authority_grounding('e1b8fa65-4fdb-4e8d-9791-501cf215a639', lineage).
narrative_ontology:cs_interpretation_layer_present('e1b8fa65-4fdb-4e8d-9791-501cf215a639').
narrative_ontology:cs_reading_relation('e1b8fa65-4fdb-4e8d-9791-501cf215a639', temple_sacrifice_commitment__study_as_exercise, coexists_with).
narrative_ontology:cs_reading_relation('e1b8fa65-4fdb-4e8d-9791-501cf215a639', temple_sacrifice_commitment__performance_only, influences).
narrative_ontology:cs_reading_relation('e1b8fa65-4fdb-4e8d-9791-501cf215a639', temple_sacrifice_commitment__symbolic_transformation, forecloses).
narrative_ontology:cs_axiom('e1b8fa65-4fdb-4e8d-9791-501cf215a639', foundational, suspended_service_remains_binding).
narrative_ontology:cs_axiom_status(suspended_service_remains_binding, holdable).
narrative_ontology:cs_axiom_grounding('e1b8fa65-4fdb-4e8d-9791-501cf215a639', suspended_service_remains_binding, deontological).
narrative_ontology:cs_axiom('e1b8fa65-4fdb-4e8d-9791-501cf215a639', foundational, study_trains_restoration_readiness).
narrative_ontology:cs_axiom_status(study_trains_restoration_readiness, holdable).
narrative_ontology:cs_axiom_grounding('e1b8fa65-4fdb-4e8d-9791-501cf215a639', study_trains_restoration_readiness, instrumental).
narrative_ontology:cs_reference_frame('e1b8fa65-4fdb-4e8d-9791-501cf215a639', suspended_commitment_awaiting_restoration).
narrative_ontology:cs_drift_state('e1b8fa65-4fdb-4e8d-9791-501cf215a639', contemporary_post_emancipation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e1b8fa65-4fdb-4e8d-9791-501cf215a639', '').
narrative_ontology:cs_kernel_id(temple_sacrifice_commitment__hybrid_preparatory, temple_sacrifice_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__hybrid_preparatory, rabbinic_academy_leadership).
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__hybrid_preparatory, kollel_scholars_and_families).
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__hybrid_preparatory, kohanim_lineage_descendants).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__hybrid_preparatory, donating_congregants).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__hybrid_preparatory, state_religious_budget_payers).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__hybrid_preparatory, women_excluded_from_kodashim_study).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(temple_sacrifice_commitment__hybrid_preparatory, donating_congregants).
narrative_ontology:constraint_victim(temple_sacrifice_commitment__hybrid_preparatory, kollel_scholars_and_families).
narrative_ontology:constraint_vindicates(temple_sacrifice_commitment__hybrid_preparatory, covenantal_continuity_through_study).
narrative_ontology:constraint_vindicates(temple_sacrifice_commitment__hybrid_preparatory, priestly_lineage_preservation).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Heads the yeshivot and seminaries that decide how much of the sacrificial corpus is studied, rules on what counts as maintaining the temple commitment, and allocates the donations and public budgets that sustain the study. It reads the continued absence of the temple as the condition its mandate addresses, and its authority would be reorganized rather than simply enlarged if the temple were rebuilt. Exit means leaving a role defined by the institution, not leaving a job.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, rabbinic_academy_leadership, agenda_setter,
    institutional, generational, constrained, global).

% Study the sacrificial laws full-time and receive modest stipends, communal standing, and the identity reward of keeping the commitment alive; their households, often supported by spouses' earnings, absorb years of forgone income. They can leave, but leaving means losing the interpretive community that makes their sacrifice intelligible, so the exit is real and costly at once.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, kollel_scholars_and_families, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(temple_sacrifice_commitment__hybrid_preparatory, kollel_scholars_and_families, payer).

% Carry hereditary priestly status that the commitment keeps meaningful: they receive synagogue honors, are bound by purity and marriage restrictions, and would staff a restored service. The status is ascribed at birth and has no exit; they bear its burdens and its dignities regardless of belief.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, kohanim_lineage_descendants, beneficiary,
    moderate, generational, identity_locked, global).

% Fund the academies through dues, tithes, and donations, and in return receive communal membership, lifecycle services, liturgy, and a share in the tradition's continuity. Payment is formally voluntary but entangled with belonging and family, so withdrawal amounts to leaving the community rather than cancelling a transaction.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, donating_congregants, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(temple_sacrifice_commitment__hybrid_preparatory, donating_congregants, beneficiary).

% Through taxation and coalition politics, their public resources reach institutions that maintain the suspended commitment, including stipends and service exemptions. They can change the allocation only collectively, through elections, and the coalition structure makes change costly. The class includes citizens who do not share the commitment at all.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, state_religious_budget_payers, payer,
    organized, generational, constrained, national).

% Belong to the community and contribute to the households and institutions that fund the study, while traditional exemption from time-bound positive commandments and institutional norms keep them out of the principal study practice said to maintain the commitment. They carry the normative weight without access to the practice attached to it; leaving means leaving the community.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, women_excluded_from_kodashim_study, payer,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(temple_sacrifice_commitment__hybrid_preparatory, women_excluded_from_kodashim_study, excluded).

% Share the covenant's history and, through communal federations, often its funding obligations, but do not hold the halakhic reading that treats study as maintenance; many hold instead that the commitment has been transformed or reduced to memory. They would object to the allocation and the exclusion, but they sit outside the authority structure that defines the reading. Observance can be exited; family and identity ties cannot.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, non_orthodox_and_secular_jews, excluded,
    organized, generational, constrained, national).

% Would be consumed if the preparation succeeds. They have no voice in the deliberation and no exit; in the suspended state they are not being sacrificed, but the commitment keeps their eventual consumption as the telos of readiness. Their cost is the only irreversible one in the arrangement.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, sacrificial_animals, excluded,
    powerless, immediate, trapped, local).

% Reconstruct vessels, train priests, and preserve genealogical claims so the service could be performed if political conditions allowed. They turn study into material readiness and thereby stake the preparatory claim on being more than text. They are small next to the mainstream academies and politically marginal, and their work is the visible test of whether preparation is real.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, temple_restoration_preparatory_bodies, agenda_setter,
    organized, generational, constrained, regional).

% Study the tradition historically and philologically from outside the halakhic authority structure; they can describe how the preparatory claim developed but neither collect from it nor bear its costs. Their analysis is available to every other seat but binds none of them.
narrative_ontology:constraint_stakeholder(temple_sacrifice_commitment__hybrid_preparatory, academic_talmud_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(temple_sacrifice_commitment__hybrid_preparatory, rabbinic_academy_leadership).
narrative_ontology:fixing_cost_class(temple_sacrifice_commitment__hybrid_preparatory, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared textual, legal, and liturgical tradition across generations while the central practice it refers to cannot be performed: it coordinates who belongs to the covenant, how the laws are transmitted and interpreted, and how the community's identity is reproduced in a post-destruction condition.
% TRANSFER_FUNCTION: Moves money (donations, communal dues, state budgets, stipends), labor (study years, household support), status (rabbinic authority, priestly honor), and attention (curricular focus) from lay households, taxpayers, and excluded parties to academies, scholars, and the authority structure that administers the suspended commitment.
% ABSENT_VOICES: Women excluded from the principal study practice, secular and non-Orthodox Jews who hold transformation or performance-only readings, the animals whose eventual consumption the commitment authorizes, and other religious communities with claims on the contested site. They would object to the allocation, the exclusion, or the commitment's direction, but they are outside the authority structure that adjudicates the reading.
% DISAPPEARANCE_RATIONALE: If the commitment vanished overnight, the academies would lose a central object, funding flows would redirect, the priestly status system would lose its meaning, the liturgy would change (the recitation of the offerings, the daily study of sacrificial passages), and a major component of Orthodox identity would be reconfigured. The animals would not be consumed, one site of women's exclusion would close, and public budgets would reallocate.
% FOUNDING_PROBLEM: After the destruction of the temple, a covenant centered on a service that could no longer be performed faced discontinuity: how to keep the commitment live and the community coherent without the defining practice, when both abandonment and full symbolic replacement were available responses.
% FOUNDING_PROBLEM_CORROBORATION: The academies attest the problem is live because the service remains unperformed. Academic historians of Judaism corroborate the post-destruction origin but read the present function as identity and institutional maintenance. Secular and non-Orthodox critics attest the problem is dead because the tradition has survived without the temple and the study now reproduces itself. No seat outside the benefiting institutions attests that the preparatory function is operative.
narrative_ontology:disappearance_verdict(temple_sacrifice_commitment__hybrid_preparatory, world_rearranges).
narrative_ontology:founding_problem_status(temple_sacrifice_commitment__hybrid_preparatory, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(temple_sacrifice_commitment__hybrid_preparatory, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(temple_sacrifice_commitment__hybrid_preparatory, 'none', 1).
narrative_ontology:epsilon_provenance(temple_sacrifice_commitment__hybrid_preparatory, 0.38, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(temple_sacrifice_commitment__hybrid_preparatory_tests).
:- end_tests(temple_sacrifice_commitment__hybrid_preparatory_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is moderate (0.38): the study draws real resources from payers, but much of what it moves also sustains a shared tradition, and no one is being materially sacrificed today. Suppression (0.42) is not physical coercion; it is communal norm enforcement plus the identity costs of exit, historically high under communal autonomy, falling with emancipation, and re-concentrating in the modern yeshiva system and state religious structures. Theater ratio is high at the end of the interval (0.55): after nineteen centuries the preparatory claim cannot be tested, most of the studied corpus is non-operative, and material readiness work is peripheral to the mainstream academies; the series rises as the distance between study and service grows. Accessibility collapse (0.38) is moderate-low because alternatives exist (secular exit, non-Orthodox readings, other Jewish practices), even though the identity cost of taking them is high. Resistance (0.42) comes from excluded and non-consenting parties and from rival readings, but it has not organized into a force that changes the arrangement. Time points are years since the destruction of the temple (70 CE), and all three metrics are authored on the same grid so that every metric has a value at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the leadership seat the arrangement is stewardship: costly, unbroken maintenance of a covenant others have abandoned, with authority as its incidental reward. From the scholars' seat it is a vocation: modest material return for substantial sacrifice, with standing as compensation. From the donor and taxpayer seats the same structure appears as a transfer to an institution that delivers community to some payers and takes from others who never consented. From the women's seat it is a normative order that assigns obligations while withholding the practice said to fulfill them. From the animal seat it is a standing authorization ending in death. The engine computes these differences from power, exit, and beneficiary/victim data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The leadership sits nearest the beneficiary end: it administers the arrangement, receives authority, and could change the curriculum. The scholars and their families sit between beneficiary and target: they receive stipends and status but pay with forgone earnings and constrained exit. The priestly lineage is a beneficiary by status with identity-locked exit: it gains meaning and honor from the commitment and cannot leave its ascribed role. Donors are near-symmetric: they pay substantially and receive substantial communal goods, with exit constrained by belonging. State budget payers are targets: they pay without sharing the commitment and can act only collectively. Women excluded from the study are targets with an identity constraint: they bear obligations and communal costs without access to the principal practice. The animals are full targets by any measure, trapped and voiceless, though their cost is prospective. The academic observer is analytical: outside the flow of cost and benefit.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem was discontinuity: how to keep a temple-centered covenant alive when the temple is gone. The arrangement's stated mandate is to preserve the commitment until restoration. Whether that mandate is dead or live is contested: the authority structure attests it is live because the service remains unperformed; critics attest it is dead because the tradition has reproduced itself for nineteen centuries without it, and the institutions now reproduce themselves. The classification does not settle this by fiat. The claim is a hybrid rather than pure extraction because the coordination function is real and observable: the corpus is transmitted, the identity is reproduced, and readiness work exists. It is not pure coordination because the extraction is asymmetric and enforced, and it is not merely inertial because concentrated beneficiaries actively administer and defend it. The receipt surface records where the gains go: the institutional leadership, with the scholars as proximate stipend recipients. Fixing is prohibitive: resolving the suspension would require either a restoration with enormous political and theological consequences or an abandonment that would dissolve a major component of Orthodox authority, so whoever could fix it faces costs far exceeding their benefit from fixing.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is the hybrid_preparatory reading of the temple_sacrifice_commitment kernel; on which structural element do the sibling readings disagree, and does that disagreement change what this constraint''s epsilon is about?',
    'Compare the family''s readings over the same kernel: whether suspended study occupies, preserves, prepares for, or replaces the commitment. If the readings disagree about the status of the suspended state, epsilon is about the study regime; if they disagree about the material-performance requirement, it is about the temple service itself.',
    'If the disagreement is located in the status of the suspended state, this reading is a distinct constraint with a moderate epsilon and the family decomposition is valid; if it is only a difference of emphasis, this reading collapses into study_as_exercise or performance_only.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the sibling readings of the temple_sacrifice_commitment kernel structurally disagree.').

omega_variable(
    restoration_readiness,
    'Does studying the sacrificial laws produce operative readiness for restoration (trained priests, vessels, genealogy, architectural plans), or only scholarly competence?',
    'Audit the preparatory bodies'' outputs against concrete readiness criteria and compare them with the volume of text-only study: are there functioning trained priests, certified vessels, and accepted genealogical records?',
    'If readiness is not produced, the preparatory claim is largely theatrical and the constraint drifts toward an inert institution; if readiness is produced, the coordination function is real and part of the extraction pays for it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(restoration_readiness, empirical, 'Whether study yields operative readiness or only scholarly competence.').

omega_variable(
    cost_bearer_boundary,
    'Who bears the net cost of maintaining the suspended commitment: voluntary donors and participating households only, or also non-consenting taxpayers and those excluded from the study?',
    'Trace funding flows (donations, communal dues, state budgets) and compare the distribution of benefits (stipends, status, authority) with the distribution of costs (taxes, forgone labor, exclusion).',
    'If costs fall on non-consenting payers, the asymmetric-extraction component is larger and the constraint moves toward pure extraction; if costs are voluntary and reciprocal, it moves toward pure coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cost_bearer_boundary, empirical, 'Whether the payers are voluntary participants or the broader public.').

omega_variable(
    suspension_vitality,
    'Is the suspended commitment a live preparatory discipline or an inertially maintained institution whose function has atrophied?',
    'Track enrollment, funding, the share of study devoted to operative versus non-operative topics, and whether the institutions could pivot to actual service if the political obstacle were removed.',
    'If inert, the claimed type shifts toward inertia-maintained form and the performative ratio dominates the profile; if vital, the coordination function is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suspension_vitality, empirical, 'Whether the suspended commitment is live preparation or inertial maintenance.').

omega_variable(
    nonhuman_cost_standing,
    'Should the animals whose consumption a restored service would entail be counted as bearing a present cost of the commitment, or is their cost merely prospective and conditional?',
    'A normative judgment, not an empirical one: it depends on whether moral standing extends to animals and whether maintained authorization counts as present harm.',
    'If counted, the powerless seat is a full target and the constraint''s benignity is reduced; if not, the animal seat is a symbolic placeholder and the beneficiary/victim structure is unaffected.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(nonhuman_cost_standing, preference, 'Whether prospective animal consumption counts as a present cost of the commitment.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(temple_sacrifice_commitment__hybrid_preparatory, 0, 1950).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(temp_tr_t0, temple_sacrifice_commitment__hybrid_preparatory, theater_ratio, 0, 0.2).
narrative_ontology:measurement(temp_tr_t300, temple_sacrifice_commitment__hybrid_preparatory, theater_ratio, 300, 0.3).
narrative_ontology:measurement(temp_tr_t800, temple_sacrifice_commitment__hybrid_preparatory, theater_ratio, 800, 0.35).
narrative_ontology:measurement(temp_tr_t1300, temple_sacrifice_commitment__hybrid_preparatory, theater_ratio, 1300, 0.4).
narrative_ontology:measurement(temp_tr_t1700, temple_sacrifice_commitment__hybrid_preparatory, theater_ratio, 1700, 0.45).
narrative_ontology:measurement(temp_tr_t1850, temple_sacrifice_commitment__hybrid_preparatory, theater_ratio, 1850, 0.5).
narrative_ontology:measurement(temp_tr_t1950, temple_sacrifice_commitment__hybrid_preparatory, theater_ratio, 1950, 0.55).

% Extraction over time
narrative_ontology:measurement(temp_be_t0, temple_sacrifice_commitment__hybrid_preparatory, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(temp_be_t300, temple_sacrifice_commitment__hybrid_preparatory, base_extractiveness, 300, 0.34).
narrative_ontology:measurement(temp_be_t800, temple_sacrifice_commitment__hybrid_preparatory, base_extractiveness, 800, 0.36).
narrative_ontology:measurement(temp_be_t1300, temple_sacrifice_commitment__hybrid_preparatory, base_extractiveness, 1300, 0.4).
narrative_ontology:measurement(temp_be_t1700, temple_sacrifice_commitment__hybrid_preparatory, base_extractiveness, 1700, 0.38).
narrative_ontology:measurement(temp_be_t1850, temple_sacrifice_commitment__hybrid_preparatory, base_extractiveness, 1850, 0.3).
narrative_ontology:measurement(temp_be_t1950, temple_sacrifice_commitment__hybrid_preparatory, base_extractiveness, 1950, 0.38).

% Suppression requirement over time
narrative_ontology:measurement(temp_su_t0, temple_sacrifice_commitment__hybrid_preparatory, suppression_requirement, 0, 0.35).
narrative_ontology:measurement(temp_su_t300, temple_sacrifice_commitment__hybrid_preparatory, suppression_requirement, 300, 0.45).
narrative_ontology:measurement(temp_su_t800, temple_sacrifice_commitment__hybrid_preparatory, suppression_requirement, 800, 0.55).
narrative_ontology:measurement(temp_su_t1300, temple_sacrifice_commitment__hybrid_preparatory, suppression_requirement, 1300, 0.55).
narrative_ontology:measurement(temp_su_t1700, temple_sacrifice_commitment__hybrid_preparatory, suppression_requirement, 1700, 0.5).
narrative_ontology:measurement(temp_su_t1850, temple_sacrifice_commitment__hybrid_preparatory, suppression_requirement, 1850, 0.3).
narrative_ontology:measurement(temp_su_t1950, temple_sacrifice_commitment__hybrid_preparatory, suppression_requirement, 1950, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(temple_sacrifice_commitment__hybrid_preparatory, identity_coordination).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__hybrid_preparatory, temple_sacrifice_commitment__study_as_exercise).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__hybrid_preparatory, temple_sacrifice_commitment__performance_only).
narrative_ontology:affects_constraint(temple_sacrifice_commitment__hybrid_preparatory, temple_sacrifice_commitment__symbolic_transformation).

% DUAL FORMULATION NOTE:
% One reading of the temple_sacrifice_commitment kernel. Family members are linked via affects_constraints; each reading instantiates a distinct constraint with its own epsilon, and this file authors only the hybrid_preparatory reading.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
