% ============================================================================
% CONSTRAINT STORY: catastrophe_memory_survival__competence_transmission_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_catastrophe_memory_survival__competence_transmission_reading, []).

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
 *   constraint_id: catastrophe_memory_survival__competence_transmission_reading
 *   human_readable: Ritual as Competence Transmission Across Catastrophe
 *   domain: religious_studies/collective_memory/ritual_practice
 *
 * SUMMARY:
 *   This story is the competence_transmission_reading of the
 *   catastrophe_memory_survival kernel: the claim that ritual's survival
 *   function is carried by the practical knowledge it stores and relays. The
 *   referent is the standing ritual arrangement as it operates across a
 *   displaced community; epsilon is assessed on that arrangement, not on an
 *   imagined secular alternative. Within the kernel family,
 *   symbol_survival_reading locates survival in the continuity of practice
 *   itself and hybrid_encoding_reading insists on dual registers; this
 *   reading holds that form can persist while competence is lost, and that
 *   the loss is the measurable event. The reading does not deny that ritual
 *   does identity work; it denies that identity work exhausts the survival
 *   function.
 *
 * KEY AGENTS:
 *   - diaspora_communities: primary beneficiary (organized/mobile) â gains adaptive capacity from the transmitted protocols
 *   - ritual_specialists: agenda setter and secondary beneficiary (organized/constrained) â controls who receives knowledge; receives offerings and deference
 *   - form_maintaining_congregations: primary target (moderate/constrained) â keeps full observance while practical content thins; bears maintenance costs
 *   - second_generation_members: target (powerless/identity_locked) â obligated to fund and attend; receives less practical content than the form demands
 *   - uninitiated_members: excluded (powerless/constrained) â would need or hold knowledge but is kept outside the transmission lines
 *   - ritual_studies_scholars: analytical observer (analytical/analytical) â documents practical content embedded in liturgy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading, 0.47).
domain_priors:suppression_score(catastrophe_memory_survival__competence_transmission_reading, 0.42).
domain_priors:theater_ratio(catastrophe_memory_survival__competence_transmission_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading, extractiveness, 0.47).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(catastrophe_memory_survival__competence_transmission_reading, resistance, 0.31).

% --- Constraint claim ---
narrative_ontology:constraint_claim(catastrophe_memory_survival__competence_transmission_reading, tangled_rope).
narrative_ontology:human_readable(catastrophe_memory_survival__competence_transmission_reading, "Ritual as Competence Transmission Across Catastrophe").
narrative_ontology:topic_domain(catastrophe_memory_survival__competence_transmission_reading, "religious_studies/collective_memory/ritual_practice").

domain_priors:requires_active_enforcement(catastrophe_memory_survival__competence_transmission_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(catastrophe_memory_survival__competence_transmission_reading, '27d2889c-a592-4a1c-ad12-994e67ed1122').
narrative_ontology:cs_kernel_codification('27d2889c-a592-4a1c-ad12-994e67ed1122', fixed_text).
narrative_ontology:cs_authority_grounding('27d2889c-a592-4a1c-ad12-994e67ed1122', lineage).
narrative_ontology:cs_interpretation_layer_present('27d2889c-a592-4a1c-ad12-994e67ed1122').
narrative_ontology:cs_reading_relation('27d2889c-a592-4a1c-ad12-994e67ed1122', catastrophe_memory_survival__symbol_survival_reading, coexists_with).
narrative_ontology:cs_reading_relation('27d2889c-a592-4a1c-ad12-994e67ed1122', catastrophe_memory_survival__hybrid_encoding_reading, influences).
narrative_ontology:cs_axiom('27d2889c-a592-4a1c-ad12-994e67ed1122', foundational, practical_competence_is_the_survival_payload).
narrative_ontology:cs_axiom_status(practical_competence_is_the_survival_payload, holdable).
narrative_ontology:cs_axiom_grounding('27d2889c-a592-4a1c-ad12-994e67ed1122', practical_competence_is_the_survival_payload, empirically_contingent).
narrative_ontology:cs_axiom('27d2889c-a592-4a1c-ad12-994e67ed1122', secondary, form_persistence_without_competence_is_partial_transmission_failure).
narrative_ontology:cs_axiom_status(form_persistence_without_competence_is_partial_transmission_failure, holdable).
narrative_ontology:cs_axiom_grounding('27d2889c-a592-4a1c-ad12-994e67ed1122', form_persistence_without_competence_is_partial_transmission_failure, empirically_contingent).
narrative_ontology:cs_reference_frame('27d2889c-a592-4a1c-ad12-994e67ed1122', embodied_apprenticeship_transmission).
narrative_ontology:cs_drift_state('27d2889c-a592-4a1c-ad12-994e67ed1122', second_generation_diaspora, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('27d2889c-a592-4a1c-ad12-994e67ed1122', '').
narrative_ontology:cs_kernel_id(catastrophe_memory_survival__competence_transmission_reading, catastrophe_memory_survival).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading, diaspora_communities).
narrative_ontology:constraint_beneficiary(catastrophe_memory_survival__competence_transmission_reading, ritual_specialists).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading, form_maintaining_congregations).
narrative_ontology:constraint_victim(catastrophe_memory_survival__competence_transmission_reading, second_generation_members).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Draw adaptive capacity from the transmitted protocols: mutual-aid obligations, mourning and quarantine practice, food preservation, migration routes, and calendrical coordination that let a scattered population reconstitute collective life in unfamiliar environments. They can move between congregations and host institutions, and they take from the tradition without bearing the full cost of maintaining it.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading, diaspora_communities, beneficiary,
    organized, generational, mobile, global).

% Administer the liturgy and the initiation sequence, decide who is taught which portion of the tradition and when, and adjudicate disputes over correct practice. They receive offerings, labor, and deference from households, and their standing depends on the tradition remaining authoritative. Their own position would be undermined by open, unaudited distribution of the knowledge they gatekeep.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading, ritual_specialists, agenda_setter,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(catastrophe_memory_survival__competence_transmission_reading, ritual_specialists, beneficiary).

% Keep the full ritual calendar, fund the specialists, maintain buildings, and observe obligations that were calibrated to an agrarian world they no longer inhabit. The practical content embedded in those obligations has thinned, but the obligation stands, and abandoning it would rupture relations with the elders and with the wider community.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading, form_maintaining_congregations, payer,
    moderate, generational, constrained, regional).

% Born into obligations they did not choose: they are expected to attend, fund, marry, and mourn according to the tradition, while receiving less practical instruction than their grandparents did. Leaving would cost them family, language, and self-concept; staying means reproducing a form whose content they cannot fully access.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading, second_generation_members, payer,
    powerless, biographical, identity_locked, local).

% Would need or hold useful knowledge but sit outside the transmission lines because of age, lineage, gender, or status rules. They can observe the public rites but not the instructional ones, and their exclusion is part of how the knowledge stays scarce and how specialists keep authority.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading, uninitiated_members, excluded,
    powerless, biographical, constrained, local).

% Document the practical content embedded in liturgy by recording what practitioners actually do with it: sowing calendars, famine foods, storage techniques, migration routes, quarantine and burial protocols. They publish outside the community, are not bound by its obligations, and their accounts can either corroborate the competence reading or find the practical content to be largely obsolete.
narrative_ontology:constraint_stakeholder(catastrophe_memory_survival__competence_transmission_reading, ritual_studies_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(catastrophe_memory_survival__competence_transmission_reading, ritual_specialists).
narrative_ontology:fixing_cost_class(catastrophe_memory_survival__competence_transmission_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Stores survival-relevant competence in a form that a non-literate, scattered community can execute and reproduce: calendrical timing, food preservation and storage, mutual-aid obligations, illness and mourning protocols, migration routes, and rules for redistributing resources in crisis. The rite supplies a shared script that coordinates collective action without central administration or written archive.
% TRANSFER_FUNCTION: Moves three things at once: practical competence from elders to initiates; material support (offerings, labor, deference) from households to the ritual specialists who maintain the transmission apparatus; and adaptive capacity from the tradition outward to diaspora communities that recombine its protocols with new environments.
% ABSENT_VOICES: Uninitiated members (young, low-status, or lineage-excluded) who never receive the practical content; women or subordinate lineages excluded from particular transmission lines in many traditions; members who left and cannot contest the elders' account of what the tradition means; and the dead, whose knowledge cannot defend itself against reinterpretation. The excluded seat in this story is uninitiated_members.
% DISAPPEARANCE_RATIONALE: Calendars, mourning and burial protocols, mutual-aid obligations, and foodways of the diaspora are organized by these rites, and the elders' authority rests on them. If they vanished overnight, practical knowledge would migrate within a generation to schools, NGOs, state extension services, and voluntary associations, and the community would reorganize around whatever institutions could reproduce mutual aid. The competence would not vanish, but its channel and the authority built on it would.
% FOUNDING_PROBLEM: Catastrophe scattered a community that had kept its survival knowledge in land, kinship, and oral practice. The survivors needed a portable, illiteracy-proof medium that could carry practical protocols and mutual-aid obligations across generations of exile.
% FOUNDING_PROBLEM_CORROBORATION: Ecological anthropologists and oral historians document practical content embedded in liturgy (sowing calendars, famine foods, migration routes, quarantine and burial protocols), and diaspora members attest the mutual-aid function from inside. Whether the founding problem is still live is disputed: second-generation members report that much transmitted content no longer matches their environment, while ritual specialists maintain that the protocols remain adaptive. External corroboration supports the encoding; it does not settle whether the encoded content is still adaptive.
narrative_ontology:disappearance_verdict(catastrophe_memory_survival__competence_transmission_reading, world_rearranges).
narrative_ontology:founding_problem_status(catastrophe_memory_survival__competence_transmission_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(catastrophe_memory_survival__competence_transmission_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(catastrophe_memory_survival__competence_transmission_reading, 'none', 1).
narrative_ontology:epsilon_provenance(catastrophe_memory_survival__competence_transmission_reading, 0.47, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(catastrophe_memory_survival__competence_transmission_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(catastrophe_memory_survival__competence_transmission_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(catastrophe_memory_survival__competence_transmission_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate rather than high (0.47 at the end of the interval): the ritual does deliver real coordination, and much of what it costs is the genuine price of storing knowledge without texts. The rising series models the decoupling of form from competence as the community moves into diaspora: maintenance costs stay roughly constant while the practical return falls, so the same ritual activity extracts more per unit of competence delivered. Theater ratio rises with it (0.20 to 0.44) because an increasing share of ritual labor goes to reproducing the form itself rather than to instructing anyone in the practical content. Suppression rises modestly (0.28 to 0.42) as boundary enforcement intensifies in response to thinning content: communities commonly harden observance rules exactly when the underlying competence is eroding. All three metrics are authored on one shared time grid (0, 12, 24, 36, 48, 60) so that no metric's end-state value is substituted at an earlier time point. The claim (tangled_rope) is authored independently of the metrics: the metrics describe an arrangement with real coordination and real extraction, and the claim asserts both are structurally present rather than one being cover for the other.
 *
 * PERSPECTIVAL GAP:
 *   From the ritual specialists' seat the arrangement is a trust: they carry a tradition that has kept the community alive, and they receive the support that lets them carry it. From the second-generation seat the same arrangement is a set of obligations with a knowledge deficit: they are expected to fund and attend, are locked into the community by identity, and receive less practical content than they are asked to reproduce. From the form-maintaining congregations' seat it is an unfunded mandate: full observance priced for an agrarian world, paid in a diaspora one. From the diaspora network's seat it is a working archive. The engine computes these divergences from power, exit, and role; the story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the diaspora network, which draws adaptive capacity from the transmitted protocols, and the ritual specialists, who receive material support and status. Targets are the form-maintaining congregations, which bear maintenance costs while the practical return falls, and second-generation members, who are identity-locked into obligations they cannot exit without communal rupture. Uninitiated members are excluded from transmission altogether: their exclusion is part of the mechanism by which the knowledge stays scarce and the specialists' authority stays intact. Diaspora communities have arbitrage-grade mobility between congregations and environments, which pushes their d toward the beneficiary end; second-generation members' identity lock pushes theirs toward the full-target end despite their low nominal power.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested, not dead: mutual-aid and risk protocols remain adaptive, while much agrarian content does not. If the practical content were fully lost, the constraint would stop being a tangled rope and become a piton: the form would persist by inertia, supported by specialists' status and households' habit, with the theater ratio crossing 0.5. This reading predicts that trajectory and makes it measurable. The classification also prevents the inverse error: treating the ritual as pure extraction would discard the adaptive capacity the diaspora demonstrably draws from it, and treating it as pure coordination would discard the costs borne by locked-in members. Fixing the constraint is prohibitive for those who could fix it: recovering lost content requires knowledge that no longer exists in the community, and reforming the channel requires the specialists to cede the authority the channel confers.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_location_of_survival_payload,
    'Where does the ritual''s survival value actually reside: in the practical competence it transmits, in the symbolic continuity of practice, or in both registers jointly?',
    'Comparative retention studies across diaspora communities measuring practical competence (sowing timing, food storage, mutual-aid response, quarantine practice) against observance rates. The sibling readings make different predictions: the competence reading predicts survival outcomes track competence retention; the symbol reading predicts they track continuity of observance.',
    'Determines whether form-maintaining congregations are victims (this reading) or successful preservers (the symbol reading), and moves the authored epsilon between the readings. This constraint is one reading of kernel catastrophe_memory_survival; the disagreement is located at the survival payload, not at the ritual''s existence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_location_of_survival_payload, conceptual, 'Committer-axis under-determination: which reading of the kernel correctly locates the survival payload.').

omega_variable(
    coordination_register_ambiguity,
    'Is the ritual''s dominant coordination work membership and boundary maintenance, information encoding, kinship and attachment obligation, or resource allocation?',
    'Decompose per the epsilon-invariance principle if the registers carry different extraction: test whether the practical content survives closure of the membership boundary (then encoding is dominant) or depends on the boundary being held (then identity coordination is dominant).',
    'Changes the declared Boltzmann coordination type and therefore the floor below which extraction is treated as coordination cost. Identity coordination is declared here; the alternative readings would declare information standard or attachment coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_register_ambiguity, conceptual, 'The coordination-type declaration is reading-dependent; identity_coordination is the dominant function declared in this story.').

omega_variable(
    obsolete_content_share,
    'What share of the transmitted repertoire remains adaptive in the diaspora environment, versus being tied to the abandoned agrarian setting?',
    'Inventory the transmitted protocols against current environmental demands and test which ones improve outcomes in displacement contexts (disaster preparedness, food security, mutual aid, epidemic response).',
    'If most content is obsolete, the extractive account dominates and the constraint trends toward a piton as theater ratio crosses 0.5; if most remains adaptive, the coordination account dominates and the extractiveness should be revised downward.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(obsolete_content_share, empirical, 'Adaptive versus obsolete share of the transmitted practical repertoire.').

omega_variable(
    form_content_separability,
    'Can the practical content be transmitted independently of the ritual form?',
    'Natural experiments where practical knowledge is taught in secular settings (extension programs, diaspora weekend schools, refugee resettlement training) while the ritual continues unchanged: if competence recovers without the rite, the form is separable from the content.',
    'If separable, the ritual''s coordination claim weakens and the extraction borne by locked-in members stands exposed; if inseparable, some of the measured extraction is the price of the transmission channel itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(form_content_separability, empirical, 'Whether the ritual form is structurally necessary to the competence it carries.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(catastrophe_memory_survival__competence_transmission_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cms_competence_tr_t0, catastrophe_memory_survival__competence_transmission_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(cms_competence_tr_t12, catastrophe_memory_survival__competence_transmission_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(cms_competence_tr_t24, catastrophe_memory_survival__competence_transmission_reading, theater_ratio, 24, 0.31).
narrative_ontology:measurement(cms_competence_tr_t36, catastrophe_memory_survival__competence_transmission_reading, theater_ratio, 36, 0.36).
narrative_ontology:measurement(cms_competence_tr_t48, catastrophe_memory_survival__competence_transmission_reading, theater_ratio, 48, 0.41).
narrative_ontology:measurement(cms_competence_tr_t60, catastrophe_memory_survival__competence_transmission_reading, theater_ratio, 60, 0.44).

% Extraction over time
narrative_ontology:measurement(cms_competence_be_t0, catastrophe_memory_survival__competence_transmission_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cms_competence_be_t12, catastrophe_memory_survival__competence_transmission_reading, base_extractiveness, 12, 0.35).
narrative_ontology:measurement(cms_competence_be_t24, catastrophe_memory_survival__competence_transmission_reading, base_extractiveness, 24, 0.39).
narrative_ontology:measurement(cms_competence_be_t36, catastrophe_memory_survival__competence_transmission_reading, base_extractiveness, 36, 0.42).
narrative_ontology:measurement(cms_competence_be_t48, catastrophe_memory_survival__competence_transmission_reading, base_extractiveness, 48, 0.45).
narrative_ontology:measurement(cms_competence_be_t60, catastrophe_memory_survival__competence_transmission_reading, base_extractiveness, 60, 0.47).

% Suppression requirement over time
narrative_ontology:measurement(cms_competence_su_t0, catastrophe_memory_survival__competence_transmission_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(cms_competence_su_t12, catastrophe_memory_survival__competence_transmission_reading, suppression_requirement, 12, 0.31).
narrative_ontology:measurement(cms_competence_su_t24, catastrophe_memory_survival__competence_transmission_reading, suppression_requirement, 24, 0.34).
narrative_ontology:measurement(cms_competence_su_t36, catastrophe_memory_survival__competence_transmission_reading, suppression_requirement, 36, 0.37).
narrative_ontology:measurement(cms_competence_su_t48, catastrophe_memory_survival__competence_transmission_reading, suppression_requirement, 48, 0.4).
narrative_ontology:measurement(cms_competence_su_t60, catastrophe_memory_survival__competence_transmission_reading, suppression_requirement, 60, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(catastrophe_memory_survival__competence_transmission_reading, identity_coordination).
narrative_ontology:affects_constraint(catastrophe_memory_survival__competence_transmission_reading, catastrophe_memory_survival__symbol_survival_reading).
narrative_ontology:affects_constraint(catastrophe_memory_survival__competence_transmission_reading, catastrophe_memory_survival__hybrid_encoding_reading).

% DUAL FORMULATION NOTE:
% The catastrophe_memory_survival kernel decomposes into three readings that share a referent (the standing ritual arrangement) but differ in where they locate the survival payload: competence_transmission (practical knowledge), symbol_survival (continuity of practice and boundaries), hybrid_encoding (both registers jointly). They are separate constraints because their epsilon, victim sets, and failure modes differ; they are linked because evidence gathered for one bears on the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
