% ============================================================================
% CONSTRAINT STORY: treaty_authority_cession__crown_cession_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_treaty_authority_cession__crown_cession_reading, []).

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
 *   constraint_id: treaty_authority_cession__crown_cession_reading
 *   human_readable: Treaty of Waitangi as Complete Legal Cession (Crown Reading)
 *   domain: constitutional-law/indigenous-rights/colonial-history
 *
 * SUMMARY:
 *   This constraint is the Crown's reading of the Treaty of Waitangi as an
 *   instrument of cession: the English text is authoritative, Article 1's
 *   kÄwanatanga denotes full sovereignty, and the Treaty completes the legal
 *   transfer of authority from rangatira to the Crown. Under this reading
 *   MÄori customary authority is extinguished or subordinate, land
 *   alienation through Crown processes is legitimate, and Parliament inherits
 *   sovereign power. The reading is the constitutional foundation of the New
 *   Zealand state and the legal mechanism through which land and authority
 *   passed to the Crown and the settler population. It is one reading of the
 *   treaty_authority_cession kernel; the sibling readings are separate
 *   constraints linked through network.affects_constraints.
 *
 * KEY AGENTS:
 *   - the_crown: agenda setter and beneficiary (institutional/arbitrage) â asserts, administers, and enforces cession; holds sovereign authority and land revenue
 *   - settler_colony: beneficiary (organized/mobile) â receives land, legal security, and representative government under the Crown's order
 *   - crown_land_purchasers: beneficiary (powerful/arbitrage) â acquires MÄori land through pre-emption, Native Land Court titles, and confiscation
 *   - maori_hapu_and_iwi: primary target (organized/constrained) â customary authority declared subordinate; collective political capacity persists
 *   - maori_land_owners: primary target (moderate/trapped) â bears land loss and legal dependency
 *   - new_zealand_courts: interpreter and enforcer (institutional/arbitrage) â adjudicate the Treaty's meaning and effect
 *   - waitangi_tribunal: observer (institutional/analytical) â hears claims and recommends, but cannot bind the Crown
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(treaty_authority_cession__crown_cession_reading, 0.72).
domain_priors:suppression_score(treaty_authority_cession__crown_cession_reading, 0.65).
domain_priors:theater_ratio(treaty_authority_cession__crown_cession_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(treaty_authority_cession__crown_cession_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(treaty_authority_cession__crown_cession_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(treaty_authority_cession__crown_cession_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(treaty_authority_cession__crown_cession_reading, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(treaty_authority_cession__crown_cession_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(treaty_authority_cession__crown_cession_reading, tangled_rope).
narrative_ontology:human_readable(treaty_authority_cession__crown_cession_reading, "Treaty of Waitangi as Complete Legal Cession (Crown Reading)").
narrative_ontology:topic_domain(treaty_authority_cession__crown_cession_reading, "constitutional-law/indigenous-rights/colonial-history").

domain_priors:requires_active_enforcement(treaty_authority_cession__crown_cession_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(treaty_authority_cession__crown_cession_reading, 'afbf645e-87d9-4b16-9445-c068e7773155').
narrative_ontology:cs_kernel_codification('afbf645e-87d9-4b16-9445-c068e7773155', fixed_text).
narrative_ontology:cs_authority_grounding('afbf645e-87d9-4b16-9445-c068e7773155', lineage).
narrative_ontology:cs_interpretation_layer_present('afbf645e-87d9-4b16-9445-c068e7773155').
narrative_ontology:cs_reading_relation('afbf645e-87d9-4b16-9445-c068e7773155', treaty_authority_cession__rangatiratanga_retention_reading, forecloses).
narrative_ontology:cs_reading_relation('afbf645e-87d9-4b16-9445-c068e7773155', treaty_authority_cession__biculturalism_reading, coexists_with).
narrative_ontology:cs_reading_relation('afbf645e-87d9-4b16-9445-c068e7773155', treaty_authority_cession__retrospective_snare_exposure, influences).
narrative_ontology:cs_axiom('afbf645e-87d9-4b16-9445-c068e7773155', foundational, english_text_is_authoritative_text).
narrative_ontology:cs_axiom_status(english_text_is_authoritative_text, holdable).
narrative_ontology:cs_axiom_grounding('afbf645e-87d9-4b16-9445-c068e7773155', english_text_is_authoritative_text, conventional).
narrative_ontology:cs_axiom('afbf645e-87d9-4b16-9445-c068e7773155', foundational, kawanatanga_denotes_full_sovereignty).
narrative_ontology:cs_axiom_status(kawanatanga_denotes_full_sovereignty, holdable).
narrative_ontology:cs_axiom_grounding('afbf645e-87d9-4b16-9445-c068e7773155', kawanatanga_denotes_full_sovereignty, conventional).
narrative_ontology:cs_axiom('afbf645e-87d9-4b16-9445-c068e7773155', secondary, maori_text_informs_but_does_not_control_interpretation).
narrative_ontology:cs_axiom_status(maori_text_informs_but_does_not_control_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('afbf645e-87d9-4b16-9445-c068e7773155', maori_text_informs_but_does_not_control_interpretation, conventional).
narrative_ontology:cs_reference_frame('afbf645e-87d9-4b16-9445-c068e7773155', crown_sovereignty_completed_by_cession).
narrative_ontology:cs_drift_state('afbf645e-87d9-4b16-9445-c068e7773155', contemporary_partnership_jurisprudence, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('afbf645e-87d9-4b16-9445-c068e7773155', '').
narrative_ontology:cs_kernel_id(treaty_authority_cession__crown_cession_reading, treaty_authority_cession).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(treaty_authority_cession__crown_cession_reading, the_crown).
narrative_ontology:constraint_beneficiary(treaty_authority_cession__crown_cession_reading, settler_colony).
narrative_ontology:constraint_beneficiary(treaty_authority_cession__crown_cession_reading, crown_land_purchasers).
narrative_ontology:constraint_victim(treaty_authority_cession__crown_cession_reading, maori_hapu_and_iwi).
narrative_ontology:constraint_victim(treaty_authority_cession__crown_cession_reading, maori_land_owners).
narrative_ontology:constraint_vindicates(treaty_authority_cession__crown_cession_reading, crown_sovereignty_completed_by_cession).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Signed the Treaty in 1840 and asserts that Article 1 transfers sovereignty, that the English text governs its meaning, and that MÄori customary authority is subordinate to statute and the courts. Administers legislation, land title, and the treaty claims process, and holds sovereign authority plus the land revenue from alienation. Its position is not locked: it can reinterpret, legislate, settle, or reassert the reading without leaving the arrangement.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__crown_cession_reading, the_crown, agenda_setter,
    institutional, generational, arbitrage, national).

% British and later PÄkehÄ settlers who arrived under Crown authority, received land transferred out of MÄori ownership, gained legal protection and representative government from 1852, and built an economy on the enclosed land base. They collect the material gains of the cession reading without administering it; individuals can leave, and the community can adapt to a changed interpretation.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__crown_cession_reading, settler_colony, beneficiary,
    organized, biographical, mobile, national).

% Individual buyers, pastoral lessees, and land companies that acquired MÄori land through Crown pre-emption, Native Land Court individualization, or confiscation. They profit from the premise that the Treaty completed cession and that customary title could be extinguished by Crown process, and they can hold, lease, or sell at advantage under the legal order the reading sustains.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__crown_cession_reading, crown_land_purchasers, beneficiary,
    powerful, biographical, arbitrage, national).

% Collective MÄori political communities whose rangatira signed the Treaty (mostly the MÄori text) and whose customary authority is declared extinguished or subordinate under this reading. They bear land loss, legal subordination, and language suppression while retaining collective organization and a continuing claim. The legal order is the only avenue of redress, so exit means abandoning the claim rather than leaving the system.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__crown_cession_reading, maori_hapu_and_iwi, payer,
    organized, generational, constrained, national).

% MÄori individuals and whÄnau whose land passed through the Native Land Court into Crown or settler hands, or was confiscated. They bear the immediate material cost of the cession premise and depend on a legal system that defines their title. The loss is often irreversible within a lifetime, which leaves little practical exit.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__crown_cession_reading, maori_land_owners, payer,
    moderate, biographical, trapped, regional).

% Interpret the Treaty and the statutes that give it effect. They have moved between readings: in 1877 the Treaty was called a simple nullity; from 1987 they have derived partnership and good-faith principles from it. They enforce the arrangement and can shift its meaning without formally amending it.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__crown_cession_reading, new_zealand_courts, agenda_setter,
    institutional, generational, arbitrage, national).

% A permanent commission of inquiry established in 1975 to hear MÄori claims that the Crown breached the Treaty. It can find breaches and recommend remedies but cannot bind the Crown. It observes and interprets the constraint without collecting from or paying into it.
narrative_ontology:constraint_stakeholder(treaty_authority_cession__crown_cession_reading, waitangi_tribunal, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(treaty_authority_cession__crown_cession_reading, the_crown).
narrative_ontology:fixing_cost_class(treaty_authority_cession__crown_cession_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single legal order for Aotearoa: one sovereign able to legislate, adjudicate, register title, and coordinate British settlement, replacing a frontier in which British subjects were arriving without a common legal authority.
% TRANSFER_FUNCTION: Moves sovereign authority (kÄwanatanga), land, and legislative power from hapÅ« and rangatira to the Crown; the Crown then passes land and legal security to settlers and land acquirers and collects revenue. The consideration promised to MÄori is protection and guaranteed rangatiratanga under Articles 2 and 3.
% ABSENT_VOICES: The rangatira who signed the MÄori text, hapÅ« that never signed, and MÄori women would object that no cession of rangatiratanga was made or intended; they are outside the English-text record that controls under this reading. Their objection is carried today by claimant groups and, in part, by the Tribunal.
% DISAPPEARANCE_RATIONALE: If the cession reading disappeared overnight, Crown sovereignty, the legislative authority of Parliament, land titles derived from Crown grants, and the settlement process would lose their constitutional justification; the legal order would have to be renegotiated on a retention or partnership basis, and land titles would be contested at scale.
% FOUNDING_PROBLEM: In 1840 the British Crown needed a legal basis to govern British subjects arriving in Aotearoa and to acquire land without inter-imperial conflict, while rangatira sought protection from settlers and assurance that their own authority would continue. The Treaty was drafted to obtain consent to British governance.
% FOUNDING_PROBLEM_CORROBORATION: The Crown attests the governance problem remains live and cites the Treaty as its constitutional foundation. Outside the benefiting parties, the Waitangi Tribunal and claimant groups attest that the problem the signatories were solving was protection and continued authority, not cession, and that the arrangement now persists as authority and land extraction.
narrative_ontology:disappearance_verdict(treaty_authority_cession__crown_cession_reading, world_rearranges).
narrative_ontology:founding_problem_status(treaty_authority_cession__crown_cession_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(treaty_authority_cession__crown_cession_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(treaty_authority_cession__crown_cession_reading, 'none', 1).
narrative_ontology:epsilon_provenance(treaty_authority_cession__crown_cession_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(treaty_authority_cession__crown_cession_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(treaty_authority_cession__crown_cession_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(treaty_authority_cession__crown_cession_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.72 at the end of the interval) because the reading transfers authority and land while leaving MÄori with a subordinate legal status; suppression is substantial (0.65) because the arrangement was enforced by legislation, courts, confiscation, and military force, and because alternatives to Crown title were closed off. Theater is moderate (0.42) and rising: the Crown now funds settlements and Tribunal processes that acknowledge breach while the sovereign structure the reading establishes remains unchanged. Accessibility collapse (0.65) is partial: customary authority and rangatiratanga remain available as an alternative framework even where they have no legal priority. Resistance (0.58) is continuous, from nineteenth-century armed conflict to claims, occupation, and litigation today. The claimed type is tangled rope: the legal order performs a genuine coordination function while the same structure extracts land and authority. The measurement series run on one shared time grid so every metric is authored at every examined point; the 1877â1907 peak marks the period when the Treaty was treated as legally irrelevant while Crown authority was fully consolidated, and the 1987 trough marks the partnership jurisprudence.
 *
 * PERSPECTIVAL GAP:
 *   From the Crown's seat the arrangement is a lawful cession it administers and a settlement process it funds; from the hapÅ« and land-owner seats the same structure is the instrument by which authority and land were taken and their consent was never obtained in those terms. The courts and Tribunal sit between: they accept Crown sovereignty while finding that its exercise has breached treaty promises. The engine computes these seat differences from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The Crown is the structural beneficiary and administrator (collects sovereign authority and land revenue, can reinterpret at will, d near the beneficiary end). The settler colony and land purchasers are beneficiaries that collect land and security without running the arrangement. MÄori hapÅ« and land owners are the targets: they pay the land and authority transfer and their exit is constrained or trapped, which places them near the full-target end. The Tribunal is an observer seat with analytical exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The cession reading's mandate is contested rather than atrophied. The problem it was built to solve (a lawless frontier and an unregulated land market) is largely gone, yet the arrangement persists and is actively maintained by concentrated beneficiaries (the Crown and land acquirers) and actively resisted by its payers, so it is not a piton of mere inertia. It is not a pure snare either: a single legal order is a real coordination achievement that MÄori also participate in, and Article 3 promised equal citizenship within it. Whether the coordination function is separable from the extraction is the question that would move the classification between rope, tangled rope, and snare, and it is recorded as an omega rather than settled by the claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the kernel treaty_authority_cession. Which structural element does the disagreement between readings turn on, and what would a sibling reading change?',
    'Compare the sibling readings'' constraints (treaty_authority_cession__rangatiratanga_retention_reading, treaty_authority_cession__biculturalism_reading) on the same kernel: the disagreement is located in (a) which text is authoritative and (b) the semantic scope of kÄwanatanga. Resolution requires a constitutive determination of treaty interpretation (court, legislation, or negotiated agreement), not empirical data.',
    'If the MÄori text controls, the constraint''s structure changes: Crown sovereignty becomes a limited kÄwanatanga and the beneficiary/victim set shifts to the sibling reading. If the English text controls, the cession reading''s structure holds.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Kernel-reading commitment: the crown_cession_reading of treaty_authority_cession.').

omega_variable(
    kawanatanga_semantic_range,
    'Does kÄwanatanga in Article 1 denote full sovereignty, or a limited governorship subordinate to rangatiratanga in Article 2?',
    'Historical-linguistic evidence of the 1840 use of kÄwanatanga (missionary translations, contemporaneous documents), plus the Treaty''s own structure, which retains rangatiratanga in Article 2.',
    'If kÄwanatanga is limited governance, the cession reading''s core axiom fails and the arrangement becomes a shared-authority or retention constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kawanatanga_semantic_range, empirical, 'Semantic range of kÄwanatanga in the Treaty text.').

omega_variable(
    customary_authority_extent,
    'How far was MÄori customary authority actually extinguished in practice, versus legally declared subordinate while persisting on the ground?',
    'Comparative legal-historical analysis of customary law''s actual operation (Native Land Court records, community practice, contemporary legal recognition).',
    'If customary authority persisted substantively, the constraint''s suppression is lower and its accessibility_collapse higher than the legal record suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(customary_authority_extent, empirical, 'Actual versus declared extinguishment of customary authority.').

omega_variable(
    coordination_extraction_boundary,
    'Is the cession reading''s coordination function (a single legal order) separable from its extractive function (land alienation and authority extinguishment)?',
    'Counterfactual comparison with arrangements that preserved customary authority within a shared legal order, plus analysis of whether Article 2 and Article 3 obligations can be honoured without the sovereignty structure this reading establishes.',
    'If separable, the extraction is not the price of coordination and the constraint is snare-like; if inseparable, the measured extraction is partly the cost of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, conceptual, 'Whether coordination and extraction are structurally separable in this reading.').

omega_variable(
    beneficiary_capture_degree,
    'Do the gains of the cession reading accrue principally to the Crown as institution, or to the settler population and land acquirers?',
    'Distributional analysis of land transfers, compensation, and public finance across the Crown and settler economy over the interval.',
    'Determines the gain_flow seat and whether Crown authority is better modelled as a coordination service or as rent extraction on behalf of a broader beneficiary class.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_capture_degree, empirical, 'Distribution of gains between Crown and settler beneficiaries.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(treaty_authority_cession__crown_cession_reading, 1840, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(trea_tr_t1840, treaty_authority_cession__crown_cession_reading, theater_ratio, 1840, 0.08).
narrative_ontology:measurement(trea_tr_t1852, treaty_authority_cession__crown_cession_reading, theater_ratio, 1852, 0.18).
narrative_ontology:measurement(trea_tr_t1865, treaty_authority_cession__crown_cession_reading, theater_ratio, 1865, 0.24).
narrative_ontology:measurement(trea_tr_t1877, treaty_authority_cession__crown_cession_reading, theater_ratio, 1877, 0.32).
narrative_ontology:measurement(trea_tr_t1907, treaty_authority_cession__crown_cession_reading, theater_ratio, 1907, 0.36).
narrative_ontology:measurement(trea_tr_t1987, treaty_authority_cession__crown_cession_reading, theater_ratio, 1987, 0.28).
narrative_ontology:measurement(trea_tr_t2004, treaty_authority_cession__crown_cession_reading, theater_ratio, 2004, 0.38).
narrative_ontology:measurement(trea_tr_t2025, treaty_authority_cession__crown_cession_reading, theater_ratio, 2025, 0.42).

% Extraction over time
narrative_ontology:measurement(trea_be_t1840, treaty_authority_cession__crown_cession_reading, base_extractiveness, 1840, 0.4).
narrative_ontology:measurement(trea_be_t1852, treaty_authority_cession__crown_cession_reading, base_extractiveness, 1852, 0.55).
narrative_ontology:measurement(trea_be_t1865, treaty_authority_cession__crown_cession_reading, base_extractiveness, 1865, 0.76).
narrative_ontology:measurement(trea_be_t1877, treaty_authority_cession__crown_cession_reading, base_extractiveness, 1877, 0.86).
narrative_ontology:measurement(trea_be_t1907, treaty_authority_cession__crown_cession_reading, base_extractiveness, 1907, 0.88).
narrative_ontology:measurement(trea_be_t1987, treaty_authority_cession__crown_cession_reading, base_extractiveness, 1987, 0.6).
narrative_ontology:measurement(trea_be_t2004, treaty_authority_cession__crown_cession_reading, base_extractiveness, 2004, 0.7).
narrative_ontology:measurement(trea_be_t2025, treaty_authority_cession__crown_cession_reading, base_extractiveness, 2025, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(trea_su_t1840, treaty_authority_cession__crown_cession_reading, suppression_requirement, 1840, 0.3).
narrative_ontology:measurement(trea_su_t1852, treaty_authority_cession__crown_cession_reading, suppression_requirement, 1852, 0.45).
narrative_ontology:measurement(trea_su_t1865, treaty_authority_cession__crown_cession_reading, suppression_requirement, 1865, 0.7).
narrative_ontology:measurement(trea_su_t1877, treaty_authority_cession__crown_cession_reading, suppression_requirement, 1877, 0.78).
narrative_ontology:measurement(trea_su_t1907, treaty_authority_cession__crown_cession_reading, suppression_requirement, 1907, 0.8).
narrative_ontology:measurement(trea_su_t1987, treaty_authority_cession__crown_cession_reading, suppression_requirement, 1987, 0.52).
narrative_ontology:measurement(trea_su_t2004, treaty_authority_cession__crown_cession_reading, suppression_requirement, 2004, 0.62).
narrative_ontology:measurement(trea_su_t2025, treaty_authority_cession__crown_cession_reading, suppression_requirement, 2025, 0.65).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(treaty_authority_cession__crown_cession_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(treaty_authority_cession__crown_cession_reading, treaty_authority_cession__rangatiratanga_retention_reading).
narrative_ontology:affects_constraint(treaty_authority_cession__crown_cession_reading, treaty_authority_cession__biculturalism_reading).
narrative_ontology:affects_constraint(treaty_authority_cession__crown_cession_reading, treaty_authority_cession__retrospective_snare_exposure).

% DUAL FORMULATION NOTE:
% The treaty_authority_cession kernel decomposes into readings that share one founding text but instantiate different constraints: the Crown's cession reading (English text controls; kÄwanatanga = full sovereignty), the rangatiratanga retention reading (MÄori text controls; kÄwanatanga limited; rangatiratanga retained), the biculturalism reading (partnership principles), and the retrospective snare exposure (textual divergence as the extraction mechanism). They are structurally distinct because their Îµ, beneficiary/victim sets, and authority structures differ; they are linked here rather than collapsed into one story with an interpretation parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
