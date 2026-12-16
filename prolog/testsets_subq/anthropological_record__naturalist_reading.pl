% ============================================================================
% CONSTRAINT STORY: anthropological_record__naturalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_anthropological_record__naturalist_reading, []).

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
 *   constraint_id: anthropological_record__naturalist_reading
 *   human_readable: Naturalist Interpretation Authority over the Anthropological Record
 *   domain: epistemology/philosophy_of_science/anthropology
 *
 * SUMMARY:
 *   The anthropological record is a corpus of material remains, dated strata,
 *   genomic data, and transmitted accounts. Under the naturalist reading it
 *   reveals materialist human origins through evolution and migration,
 *   knowable by the scientific method. That reading is not a bare claim: it
 *   is carried by an institutional apparatus of peer review, credentialing,
 *   museum curation, and funding panels. The constraint therefore does two
 *   things at once. It coordinates evidential reasoning across investigators
 *   who share no metaphysics, and it concentrates interpretive authority in
 *   credentialed hands, excluding creationist interpreters, descendant
 *   communities, and amateur researchers from the seat where standards are
 *   set. The constraint is claimed as tangled_rope because the coordination
 *   function is real and the extraction is real through the same structure.
 *   The metrics are authored independently of that claim; where the engine's
 *   computation diverges, the divergence is the measurement.
 *
 * KEY AGENTS:
 *   - credentialing_academic_bodies: Primary agenda setter (institutional/constrained) - sets evidentiary standards, allocates permits and grants
 *   - tenured_field_authorities: Primary beneficiary (institutional/mobile) - collects deference and editorial authority the gate protects
 *   - science_journal_publishers: Beneficiary (organized/mobile) - captures publication revenue on unpaid review labor
 *   - research_university_administrations: Beneficiary (institutional/mobile) - recovers indirect costs and reputational value
 *   - non_credentialed_researchers: Payer (moderate/constrained) - produces findings accepted while interpretations are refused
 *   - indigenous_descendant_communities: Payer (organized/constrained) - relational standing subordinated to curatorial authority
 *   - adjunct_field_researchers: Payer (moderate/trapped) - bears the gate's labor demands without its security
 *   - creationist_interpreters: Excluded (moderate/constrained) - supernatural causation barred from the standard-setting table
 *   - science_studies_observers: Analytical observer (analytical/analytical) - sees the full structure without paying or collecting
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(anthropological_record__naturalist_reading, 0.62).
domain_priors:suppression_score(anthropological_record__naturalist_reading, 0.6).
domain_priors:theater_ratio(anthropological_record__naturalist_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(anthropological_record__naturalist_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(anthropological_record__naturalist_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(anthropological_record__naturalist_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(anthropological_record__naturalist_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(anthropological_record__naturalist_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(anthropological_record__naturalist_reading, tangled_rope).
narrative_ontology:human_readable(anthropological_record__naturalist_reading, "Naturalist Interpretation Authority over the Anthropological Record").
narrative_ontology:topic_domain(anthropological_record__naturalist_reading, "epistemology/philosophy_of_science/anthropology").

domain_priors:requires_active_enforcement(anthropological_record__naturalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(anthropological_record__naturalist_reading, '4759f68d-8ba3-4adc-847b-69e57b313adc').
narrative_ontology:cs_kernel_codification('4759f68d-8ba3-4adc-847b-69e57b313adc', distributed).
narrative_ontology:cs_authority_grounding('4759f68d-8ba3-4adc-847b-69e57b313adc', expertise).
narrative_ontology:cs_interpretation_layer_present('4759f68d-8ba3-4adc-847b-69e57b313adc').
narrative_ontology:cs_reading_relation('4759f68d-8ba3-4adc-847b-69e57b313adc', anthropological_record__creationist_reading, forecloses).
narrative_ontology:cs_reading_relation('4759f68d-8ba3-4adc-847b-69e57b313adc', anthropological_record__indigenous_epistemology_reading, influences).
narrative_ontology:cs_axiom('4759f68d-8ba3-4adc-847b-69e57b313adc', foundational, evidential_method_is_the_sole_adjudicator_of_the_record).
narrative_ontology:cs_axiom_status(evidential_method_is_the_sole_adjudicator_of_the_record, holdable).
narrative_ontology:cs_axiom_grounding('4759f68d-8ba3-4adc-847b-69e57b313adc', evidential_method_is_the_sole_adjudicator_of_the_record, instrumental).
narrative_ontology:cs_axiom('4759f68d-8ba3-4adc-847b-69e57b313adc', foundational, material_causation_sufficient_for_origin_claims).
narrative_ontology:cs_axiom_status(material_causation_sufficient_for_origin_claims, holdable).
narrative_ontology:cs_axiom_grounding('4759f68d-8ba3-4adc-847b-69e57b313adc', material_causation_sufficient_for_origin_claims, empirically_contingent).
narrative_ontology:cs_axiom('4759f68d-8ba3-4adc-847b-69e57b313adc', secondary, credentialed_expertise_required_for_interpretive_authority).
narrative_ontology:cs_axiom_status(credentialed_expertise_required_for_interpretive_authority, holdable).
narrative_ontology:cs_axiom_grounding('4759f68d-8ba3-4adc-847b-69e57b313adc', credentialed_expertise_required_for_interpretive_authority, conventional).
narrative_ontology:cs_axiom('4759f68d-8ba3-4adc-847b-69e57b313adc', secondary, unilinear_cultural_stage_hierarchy).
narrative_ontology:cs_axiom_status(unilinear_cultural_stage_hierarchy, overridden).
narrative_ontology:cs_axiom_grounding('4759f68d-8ba3-4adc-847b-69e57b313adc', unilinear_cultural_stage_hierarchy, empirically_contingent).
narrative_ontology:cs_reference_frame('4759f68d-8ba3-4adc-847b-69e57b313adc', evidential_reconstruction_of_human_antiquity).
narrative_ontology:cs_drift_state('4759f68d-8ba3-4adc-847b-69e57b313adc', contemporary_decolonial_and_creationist_contest, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('4759f68d-8ba3-4adc-847b-69e57b313adc', '').
narrative_ontology:cs_kernel_id(anthropological_record__naturalist_reading, anthropological_record).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(anthropological_record__naturalist_reading, tenured_field_authorities).
narrative_ontology:constraint_beneficiary(anthropological_record__naturalist_reading, science_journal_publishers).
narrative_ontology:constraint_beneficiary(anthropological_record__naturalist_reading, research_university_administrations).
narrative_ontology:constraint_victim(anthropological_record__naturalist_reading, non_credentialed_researchers).
narrative_ontology:constraint_victim(anthropological_record__naturalist_reading, indigenous_descendant_communities).
narrative_ontology:constraint_victim(anthropological_record__naturalist_reading, adjunct_field_researchers).
narrative_ontology:constraint_vindicates(anthropological_record__naturalist_reading, methodological_naturalism).
narrative_ontology:constraint_vindicates(anthropological_record__naturalist_reading, common_descent_from_material_evidence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Professional societies, tenure and hiring committees, funding panels, and museum curation boards decide who counts as a competent interpreter of the record. They set evidentiary standards, allocate excavation and collection permits, and control access to curated material. Their standing depends on the standards holding, and they sit inside the same universities and funding streams they regulate, so they cannot exit the arrangement they administer.
narrative_ontology:constraint_stakeholder(anthropological_record__naturalist_reading, credentialing_academic_bodies, agenda_setter,
    institutional, generational, constrained, global).

% Senior scholars whose readings of the record carry presumptive weight. They collect deference, editorial positions, invitations, and the benefit of a gate that filters competitors before their work is read. Their authority travels between institutions, which leaves them the seat most able to change standards without losing standing.
narrative_ontology:constraint_stakeholder(anthropological_record__naturalist_reading, tenured_field_authorities, beneficiary,
    institutional, generational, mobile, global).

% Commercial and society publishers hold the primary publication channels for the record. They collect subscription, license, and article-processing revenue from institutions that must publish to stay credentialed, while reviewing and editing is largely unpaid labor contributed by those same institutions. They do not set evidentiary standards, but they price access to the venue where standards are enforced.
narrative_ontology:constraint_stakeholder(anthropological_record__naturalist_reading, science_journal_publishers, beneficiary,
    organized, generational, mobile, global).

% Universities house the departments, collections, and laboratories and recover indirect costs from grants and tuition. They collect overhead and reputational value from the credentialing gate while field crews, museum staff, and contingent instructors absorb the unstable portion of the labor. They can shift programs between units more easily than the people inside them can shift jobs.
narrative_ontology:constraint_stakeholder(anthropological_record__naturalist_reading, research_university_administrations, beneficiary,
    institutional, generational, mobile, national).

% Avocational archaeologists, amateur paleoanthropologists, and independent scholars can excavate, read, and write, but cannot hold curation permits, sit on review panels, or be cited as authoritative interpreters. Their finds are often accepted while their readings of those finds are not. Exit means abandoning interpretation or spending years acquiring a credential that certifies what they already do.
narrative_ontology:constraint_stakeholder(anthropological_record__naturalist_reading, non_credentialed_researchers, payer,
    moderate, biographical, constrained, national).

% Communities with relational standing over the remains, sites, and ancestors that the record is made of. Their knowledge is frequently admitted as a claim about culture rather than as evidence about the past, and their consent is sought after research design rather than before it. They cannot exit the discipline's authority over their own ancestors; redress runs through the same legal and curatorial institutions that hold the record.
narrative_ontology:constraint_stakeholder(anthropological_record__naturalist_reading, indigenous_descendant_communities, payer,
    organized, generational, constrained, regional).

% Contingent field and laboratory workers producing much of the primary data under short contracts. They hold the credential but not the authority it nominally confers, bearing the gate's labor demands without the security it promises. Their skills are narrowly tied to the discipline, so leaving means leaving entirely.
narrative_ontology:constraint_stakeholder(anthropological_record__naturalist_reading, adjunct_field_researchers, payer,
    moderate, biographical, trapped, national).

% Interpreters who read the record through scriptural chronology or design. Their work enters the conversation as an object of study, not as evidence about the record, so they never sit where standards are set. They would contest the exclusion of supernatural causation if admitted, and admission is precisely what the gate withholds.
narrative_ontology:constraint_stakeholder(anthropological_record__naturalist_reading, creationist_interpreters, excluded,
    moderate, biographical, constrained, national).

% Historians, philosophers, and sociologists of science who analyze the arrangement without paying its costs or collecting its benefits. They can compare standards across competing readings of the record without needing either to be admitted as an interpreter of it.
narrative_ontology:constraint_stakeholder(anthropological_record__naturalist_reading, science_studies_observers, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(anthropological_record__naturalist_reading, diffuse).
narrative_ontology:fixing_cost_class(anthropological_record__naturalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Calibrates evidentiary standards across independent investigators so that claims about the human record can be dated, cross-checked, and revised without requiring agreement on metaphysics: shared stratigraphic conventions, radiometric calibration curves, chain-of-custody protocols, and adversarial scrutiny of interpretation.
% TRANSFER_FUNCTION: Moves interpretive authority and material resources together. Unpaid review and editing labor flows from researchers into journals and credentialing bodies; overhead and prestige flow from grants and tuition into university administrations; and authority to speak for the record flows away from non-credentialed interpreters and descendant communities into credential-holding institutions.
% ABSENT_VOICES: Descendant communities with relational standing over the remains and sites, creationist interpreters, and non-credentialed researchers are outside the room where the record's evidentiary standards are set. They would contest who has standing to interpret and which knowledge sources count as evidence. They appear here as payer and excluded seats.
% DISAPPEARANCE_RATIONALE: If the credentialing apparatus vanished overnight, journals, tenure, curation permits, and funding panels would go with it. Descendant communities would immediately gain custody standing, creationist and amateur interpreters would re-enter, and the calibration infrastructure that is a genuine public good would have to be rebuilt under different authority. The record would persist; who may speak about it would reorganize within a season.
% FOUNDING_PROBLEM: Antiquarian interpretation of the human past was credulous and cosmologically pre-committed: relics were ordered by scriptural chronology, forged and misprovenanced finds were accepted, and there was no method for dating or cross-checking claims independent of any party's cosmology.
% FOUNDING_PROBLEM_CORROBORATION: Historians and philosophers of science outside the benefiting set attest that the antiquarian problem was real and that evidential method resolved much of it. Whether the problem is still live is disputed: credentialed institutions attest it is, citing fraud, contamination, and dating controversy; descendant-community scholars and critics inside the field attest it has been solved and that the apparatus now persists as gatekeeping. No consensus exists outside the beneficiary set.
narrative_ontology:disappearance_verdict(anthropological_record__naturalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(anthropological_record__naturalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(anthropological_record__naturalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(anthropological_record__naturalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(anthropological_record__naturalist_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(anthropological_record__naturalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(anthropological_record__naturalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(anthropological_record__naturalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.62: the gate's costs are decoupled from the epistemic service it renders, since a find can be accepted while its non-credentialed interpreter is not, and review labor is uncompensated. Suppression is 0.60 rather than higher because exclusion operates mostly through access control - permits, panels, citation norms - rather than through prohibition; nobody is legally barred from reading the record, only from being heard about it. Theater is 0.30: the standards genuinely do work, but a measurable share of gate activity defends the boundary of who counts as an interpreter rather than testing claims. Accessibility collapse is 0.55: a determined outsider can reach the literature and the collections, at the cost of years. Resistance is 0.55: creationist movements, descendant-community claims under repatriation law, and internal decolonial critique all press against the arrangement simultaneously and for incompatible reasons. The temporal series run on a single shared grid of six points so that every metric is authored at every examined point; extractiveness and suppression rise together as the credentialing apparatus professionalized and its access controls tightened, while theater rises more slowly because the underlying evidential work did not degrade.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter and beneficiary seats, the arrangement reads as methodological hygiene: a record that resists credulity because competent interpreters are screened before their claims reach the literature. From the payer seats, the same structure reads as a boundary drawn around who may speak, in which the evidentiary standard is applied to their conclusions and not to the gate's own premises. The engine computes this divergence from the structural data. The authored claim does not adjudicate it, and neither does the metric profile.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary seats - tenured authorities, publishers, university administrations - collect deference, revenue, and overhead from the same gate that sorts interpreters, so they sit near the beneficiary end. Payer seats sit near the target end: non-credentialed researchers and adjuncts contribute data and labor while authority flows away from them, and descendant communities bear the discipline's authority over their own ancestors with no exit through it. The excluded creationist interpreters are targets of the same boundary but hold no standing at all, so their exclusion is the boundary itself rather than a cost borne inside it. The agenda setters are neither pure beneficiaries nor pure targets: they administer the gate, are constrained by the standards they enforce, and are the only seat that could change them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - antiquarian credulity ordered by scriptural chronology - is plausibly dead, while the arrangement built to solve it persists. If that reading is right, the extractive layer has outlived its function and the constraint drifts toward capture. But the coordination layer has not outlived its function: calibration of dates and cross-checking of provenance is still a live public good that no other structure currently supplies. That split is why the claim is tangled_rope rather than piton or snare. The R5 interview is authored as contested rather than dead because the beneficiaries attest the problem is live while outside scholars attest it is not, and the framework does not let the beneficiaries' own testimony settle the genealogy.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_anthropological_record,
    'This constraint is one reading of the anthropological_record kernel - the naturalist reading - and the sibling readings (creationist_reading, indigenous_epistemology_reading) locate the disagreement at the same structural element: who counts as a competent interpreter of the record and what counts as evidence. Under the indigenous epistemology reading, descendant communities move from payer to agenda setter and oral tradition becomes evidence rather than data. Under the creationist reading, supernatural causation is admissible and credentialed secular interpreters lose interpretive monopoly. Which reading''s structure is authoritative?',
    'Not resolvable by measurement. Each reading assigns different agents to the agenda-setter and payer seats and applies different standards of evidence. Resolution turns on which community''s standards govern, which is a normative and political question, though each reading''s empirical claims about the record remain separately testable within the naturalist framework.',
    'If a sibling reading governs, the beneficiary and victim sets invert or reshape and the credentialing gate reads as extraction without coordination rather than as a tangled coordination-extraction structure. If the naturalist reading governs, its own internal critique still has to answer whether the gate is separable from the calibration it carries.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest_anthropological_record, conceptual, 'Which reading of the anthropological_record kernel is authoritative, and what changes structurally under the siblings.').

omega_variable(
    coordination_extraction_separability,
    'Is the credentialing gate separable from the evidential coordination function it carries?',
    'Natural experiments in community archaeology, descendant-community curation under repatriation law, open-data preprint practice, and citizen-science paleoanthropology: do evidential standards hold when interpretive authority is distributed beyond credentialed holders?',
    'If separable, most of the measured extraction is rent on an atrophied necessity and the constraint leans toward snare. If inseparable, part of the extraction is the price of reliable coordination and the tangled_rope claim strengthens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether the credentialing gate is structurally necessary for evidential coordination.').

omega_variable(
    suppression_mechanism_structural_vs_internalized,
    'Is the exclusion of non-credentialed interpreters structural (permits, panels, hiring, publication access) or internalized (trained deference that makes the excluded treat the gate as legitimate)?',
    'Track whether excluded interpreters persist in seeking access after formal barriers relax, through open-access venues and community curation agreements. Residual non-participation after barrier removal indicates internalized exclusion.',
    'If largely internalized, effective suppression is higher than the structural measure and the payer seats carry it after exit. If structural, opening access should redistribute interpretive authority quickly.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_vs_internalized, empirical, 'Structural versus internalized mechanism of interpretive exclusion.').

omega_variable(
    gain_receipt_concentration,
    'Is the constraint''s extraction received by a concentrated seat, or genuinely diffuse across the establishment?',
    'Accounting of publication margins, indirect-cost recovery rates, and tenure-holder authority measures, compared against the exclusion costs borne by the payer seats. Each named seat was checked: publishers capture monetary surplus but not interpretive authority, administrations capture overhead but not authority, tenured authorities capture authority but not the monetary surplus.',
    'If a single seat demonstrably captures the gains, the receipt surface resolves from diffuse to that seat and the constraint reads as capture rather than institutional diffusion. The authored receipt is diffuse on the strength of the split above, and this omega marks the residual uncertainty.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_receipt_concentration, empirical, 'Whether the constraint''s gains concentrate in one seat or diffuse across the establishment.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(anthropological_record__naturalist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(anth_tr_t0, anthropological_record__naturalist_reading, theater_ratio, 0, 0.14).
narrative_ontology:measurement(anth_tr_t6, anthropological_record__naturalist_reading, theater_ratio, 6, 0.17).
narrative_ontology:measurement(anth_tr_t12, anthropological_record__naturalist_reading, theater_ratio, 12, 0.2).
narrative_ontology:measurement(anth_tr_t18, anthropological_record__naturalist_reading, theater_ratio, 18, 0.23).
narrative_ontology:measurement(anth_tr_t24, anthropological_record__naturalist_reading, theater_ratio, 24, 0.27).
narrative_ontology:measurement(anth_tr_t30, anthropological_record__naturalist_reading, theater_ratio, 30, 0.3).

% Extraction over time
narrative_ontology:measurement(anth_be_t0, anthropological_record__naturalist_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(anth_be_t6, anthropological_record__naturalist_reading, base_extractiveness, 6, 0.48).
narrative_ontology:measurement(anth_be_t12, anthropological_record__naturalist_reading, base_extractiveness, 12, 0.53).
narrative_ontology:measurement(anth_be_t18, anthropological_record__naturalist_reading, base_extractiveness, 18, 0.57).
narrative_ontology:measurement(anth_be_t24, anthropological_record__naturalist_reading, base_extractiveness, 24, 0.6).
narrative_ontology:measurement(anth_be_t30, anthropological_record__naturalist_reading, base_extractiveness, 30, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(anth_su_t0, anthropological_record__naturalist_reading, suppression_requirement, 0, 0.44).
narrative_ontology:measurement(anth_su_t6, anthropological_record__naturalist_reading, suppression_requirement, 6, 0.47).
narrative_ontology:measurement(anth_su_t12, anthropological_record__naturalist_reading, suppression_requirement, 12, 0.5).
narrative_ontology:measurement(anth_su_t18, anthropological_record__naturalist_reading, suppression_requirement, 18, 0.53).
narrative_ontology:measurement(anth_su_t24, anthropological_record__naturalist_reading, suppression_requirement, 24, 0.57).
narrative_ontology:measurement(anth_su_t30, anthropological_record__naturalist_reading, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(anthropological_record__naturalist_reading, information_standard).
narrative_ontology:affects_constraint(anthropological_record__naturalist_reading, creationist_reading).
narrative_ontology:affects_constraint(anthropological_record__naturalist_reading, indigenous_epistemology_reading).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
