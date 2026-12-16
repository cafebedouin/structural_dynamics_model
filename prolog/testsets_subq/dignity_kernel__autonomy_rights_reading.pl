% ============================================================================
% CONSTRAINT STORY: dignity_kernel__autonomy_rights_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dignity_kernel__autonomy_rights_reading, []).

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
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    narrative_ontology:omega_variable/3,
    narrative_ontology:cs_story_uid/2,
    narrative_ontology:cs_kernel_codification/2,
    narrative_ontology:cs_authority_grounding/2,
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
 *   constraint_id: dignity_kernel__autonomy_rights_reading
 *   human_readable: Dignity Grounded in Autonomy, Rationality, and Claimable Rights
 *   domain: theological_ethics/technology_governance/philosophical_anthropology
 *
 * SUMMARY:
 *   The autonomy/rights reading grounds human dignity in the capacity for
 *   rational self-legislation and in the claimable rights that protect it,
 *   rather than in a divine image. In law it appears as constitutional
 *   dignity clauses, human rights instruments, informed consent doctrine,
 *   and, most recently, AI governance regimes requiring transparency,
 *   accountability, and labor and privacy protection. The reading genuinely
 *   coordinates: it lets people with incompatible metaphysical commitments
 *   agree on who may be coerced and on what grounds. It also distributes
 *   benefits and costs unevenly: those recognized as autonomy bearers are
 *   protected, the institutions that interpret autonomy accumulate authority,
 *   those whose cognition is atypical are administered by others, and those
 *   whose lives are scored by opaque systems carry the costs without access
 *   to the terms. The constraint is authored as a tangled rope: real
 *   coordination and real asymmetric cost held together by active legal
 *   enforcement.
 *
 * KEY AGENTS:
 *   - autonomy_bearing_persons: primary beneficiary (moderate/biographical) â hold claimable rights and legal consent
 *   - rights_administering_institutions: agenda setter (institutional/generational) â interpret and enforce the meaning of autonomy
 *   - opaque_ai_operators: secondary beneficiary (powerful/immediate) â collect the data and labor surplus of the governed
 *   - data_subjects_under_ai_governance: primary target (powerless/constrained) â bear opacity and collection
 *   - algorithmic_workers: primary target (powerless/constrained) â bear real-time scoring and deactivation
 *   - persons_outside_the_rationality_gate: primary target (powerless/trapped) â excluded by the criterion even after its formal legal override
 *   - cognitive_enhancement_seekers: beneficiary (moderate/biographical) â permitted expansion of capacity within rights limits
 *   - transparency_and_privacy_advocates: analytical observer (organized/biographical) â translate opacity into rights claims
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dignity_kernel__autonomy_rights_reading, 0.44).
domain_priors:suppression_score(dignity_kernel__autonomy_rights_reading, 0.36).
domain_priors:theater_ratio(dignity_kernel__autonomy_rights_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dignity_kernel__autonomy_rights_reading, extractiveness, 0.44).
narrative_ontology:constraint_metric(dignity_kernel__autonomy_rights_reading, suppression_requirement, 0.36).
narrative_ontology:constraint_metric(dignity_kernel__autonomy_rights_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dignity_kernel__autonomy_rights_reading, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(dignity_kernel__autonomy_rights_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dignity_kernel__autonomy_rights_reading, tangled_rope).
narrative_ontology:human_readable(dignity_kernel__autonomy_rights_reading, "Dignity Grounded in Autonomy, Rationality, and Claimable Rights").
narrative_ontology:topic_domain(dignity_kernel__autonomy_rights_reading, "theological_ethics/technology_governance/philosophical_anthropology").

domain_priors:requires_active_enforcement(dignity_kernel__autonomy_rights_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dignity_kernel__autonomy_rights_reading, '1676e0b7-da25-4dad-9dac-4e11240abf83').
narrative_ontology:cs_kernel_codification('1676e0b7-da25-4dad-9dac-4e11240abf83', formalized).
narrative_ontology:cs_authority_grounding('1676e0b7-da25-4dad-9dac-4e11240abf83', distributed).
narrative_ontology:cs_reading_relation('1676e0b7-da25-4dad-9dac-4e11240abf83', dignity_kernel__imago_dei_reading, coexists_with).
narrative_ontology:cs_reading_relation('1676e0b7-da25-4dad-9dac-4e11240abf83', dignity_kernel__posthumanist_reading, influences).
narrative_ontology:cs_axiom('1676e0b7-da25-4dad-9dac-4e11240abf83', foundational, autonomy_as_ground_of_dignity).
narrative_ontology:cs_axiom_status(autonomy_as_ground_of_dignity, holdable).
narrative_ontology:cs_axiom_grounding('1676e0b7-da25-4dad-9dac-4e11240abf83', autonomy_as_ground_of_dignity, deontological).
narrative_ontology:cs_axiom('1676e0b7-da25-4dad-9dac-4e11240abf83', secondary, rational_capacity_as_gateway_to_legal_capacity).
narrative_ontology:cs_axiom_status(rational_capacity_as_gateway_to_legal_capacity, overridden).
narrative_ontology:cs_axiom_grounding('1676e0b7-da25-4dad-9dac-4e11240abf83', rational_capacity_as_gateway_to_legal_capacity, empirically_contingent).
narrative_ontology:cs_reference_frame('1676e0b7-da25-4dad-9dac-4e11240abf83', public_reason_autonomy_framework).
narrative_ontology:cs_drift_state('1676e0b7-da25-4dad-9dac-4e11240abf83', contemporary_algorithmic_governance, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('1676e0b7-da25-4dad-9dac-4e11240abf83', '').
narrative_ontology:cs_kernel_id(dignity_kernel__autonomy_rights_reading, dignity_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dignity_kernel__autonomy_rights_reading, autonomy_bearing_persons).
narrative_ontology:constraint_beneficiary(dignity_kernel__autonomy_rights_reading, opaque_ai_operators).
narrative_ontology:constraint_beneficiary(dignity_kernel__autonomy_rights_reading, cognitive_enhancement_seekers).
narrative_ontology:constraint_victim(dignity_kernel__autonomy_rights_reading, data_subjects_under_ai_governance).
narrative_ontology:constraint_victim(dignity_kernel__autonomy_rights_reading, algorithmic_workers).
narrative_ontology:constraint_victim(dignity_kernel__autonomy_rights_reading, persons_outside_the_rationality_gate).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Persons recognized as capable of reasoning and choosing. The framework gives their consent legal weight, protects their choices against other parties, and lets them bring claims in court. They can in principle move to another jurisdiction and carry their claims with them, although the protection they actually receive depends on the institutions that recognize them.
narrative_ontology:constraint_stakeholder(dignity_kernel__autonomy_rights_reading, autonomy_bearing_persons, beneficiary,
    moderate, biographical, mobile, national).

% Courts, legislatures, and regulators that decide what autonomy and rights require and who counts as a rights bearer. They bear the cost of enforcement, but they also hold the final word on the meaning of dignity, and each new domain brought under the framework, from data protection to AI systems to enhancement, expands their interpretive reach. They can shift among jurisdictions and instruments, choosing where a claim is heard and which vocabulary governs it.
narrative_ontology:constraint_stakeholder(dignity_kernel__autonomy_rights_reading, rights_administering_institutions, agenda_setter,
    institutional, generational, arbitrage, national).

% Companies deploying models that decide credit, hiring, content ranking, and benefit eligibility. They collect the data and the labor surplus produced by the people their systems score, and they are governed mainly through disclosure duties rather than limits on modeling itself. Because the framework locates dignity in a capacity said to reside in the human, the systems stay outside its terms, and the operators keep the material gains of that gap.
narrative_ontology:constraint_stakeholder(dignity_kernel__autonomy_rights_reading, opaque_ai_operators, beneficiary,
    powerful, immediate, mobile, global).

% People whose applications, posts, purchases, and movements are scored by systems they cannot inspect. They are formally rights bearers, but objecting requires knowing that a decision happened, knowing its grounds, and having the time and standing to contest it. They carry the costs of opacity and of the collection that feeds it, and leaving the digital environment is largely impractical.
narrative_ontology:constraint_stakeholder(dignity_kernel__autonomy_rights_reading, data_subjects_under_ai_governance, payer,
    powerless, immediate, constrained, national).

% Workers scheduled, rated, and routed by software in warehouses, ride-hailing, and content moderation. They are often classified in ways that strip employee protections, are scored in real time, and can be deactivated without a hearing. Their consent is formal, their alternatives thin, and their planning horizon is the next shift rather than the next decade.
narrative_ontology:constraint_stakeholder(dignity_kernel__autonomy_rights_reading, algorithmic_workers, payer,
    powerless, immediate, constrained, global).

% People whose cognition is diminished, intermittent, or differently organized, including those with profound cognitive disability, dementia, and acute psychiatric episodes. The framework's criterion of autonomy does not straightforwardly recognize them, so their claims are usually made by guardians or proxies and their standing is argued by others. They cannot leave the arrangement or renegotiate its terms themselves.
narrative_ontology:constraint_stakeholder(dignity_kernel__autonomy_rights_reading, persons_outside_the_rationality_gate, payer,
    powerless, biographical, trapped, national).

% People using pharmacological, computational, or genetic means to extend attention, memory, or mood. The framework permits such changes when they are understood as expanding the capacity to choose, and restricts them when they are understood as replacing the chooser. Their market grows faster than the rules that describe them, and they can shop among jurisdictions for permissive ones.
narrative_ontology:constraint_stakeholder(dignity_kernel__autonomy_rights_reading, cognitive_enhancement_seekers, beneficiary,
    moderate, biographical, mobile, national).

% Researchers, journalists, and civil society organizations pressing for disclosure, impact assessment, and limits on collection. They bring the opacity of systems into view and translate it into rights language. They neither collect the surplus nor bear the decisions directly, but their readings shape what institutions treat as a dignity violation.
narrative_ontology:constraint_stakeholder(dignity_kernel__autonomy_rights_reading, transparency_and_privacy_advocates, observer,
    organized, biographical, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dignity_kernel__autonomy_rights_reading, opaque_ai_operators).
narrative_ontology:fixing_cost_class(dignity_kernel__autonomy_rights_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared basis for moral and legal recognition in plural societies: consent, contract, testimony, and protection no longer depend on shared theological premises, so people with incompatible worldviews can agree on who may be coerced and on what grounds.
% TRANSFER_FUNCTION: Moves recognition and legal protection toward those who can understand and assert claims; moves data, labor, and decision surplus from data subjects and workers toward system operators; and confers interpretive authority over the meaning of dignity on the institutions that administer rights.
% ABSENT_VOICES: Those who cannot articulate reasons in the dominant form: people with profound cognitive disability, people in acute psychiatric crisis, the very young, future persons affected by enhancement choices, and non-human entities. They are represented, if at all, by guardians and advocates whose standing is derived rather than their own.
% DISAPPEARANCE_RATIONALE: Constitutional orders, human rights instruments, medical consent, contract, and AI regulation are built on this reading. If it vanished overnight, legal personhood, informed consent, and the standing to object would lose their shared justification, and the institutions that adjudicate them would have to rebuild on another ground, whether theological, capability-based, or relational.
% FOUNDING_PROBLEM: After the religious wars and the collapse of shared theological authority, how can persons be recognized as inviolable without agreeing on the source of their inviolability? The autonomy reading answers with a capacity available to reason in general rather than to revelation in particular.
% FOUNDING_PROBLEM_CORROBORATION: Constitutional courts and human rights lawyers attest that the problem is live, citing ongoing pluralism and coercion. Disability scholars, decolonial critics, and AI accountability researchers attest from outside the benefiting institutions that the founding problem has shifted: the threat is no longer only the state's arbitrary power but also private, algorithmic administration of persons, and the rationality criterion itself carries the exclusion it was meant to end. No consensus exists among these outside seats.
narrative_ontology:disappearance_verdict(dignity_kernel__autonomy_rights_reading, world_rearranges).
narrative_ontology:founding_problem_status(dignity_kernel__autonomy_rights_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dignity_kernel__autonomy_rights_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dignity_kernel__autonomy_rights_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dignity_kernel__autonomy_rights_reading, 0.44, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dignity_kernel__autonomy_rights_reading_tests).
:- end_tests(dignity_kernel__autonomy_rights_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as descriptive judgments, independently of the claimed type. Extractiveness (0.44) is moderate: the arrangement imposes identifiable costs on specific seats, yet its coordinating work is also real and would be missed if it vanished. Suppression (0.36) is legal and administrative rather than violent, but real: guardianship, classification, deactivation, and the practical impossibility of exit from digital infrastructure. Theater (0.32) reflects the gap between the language of rights and the structural opacity that language regularly fails to reach. Accessibility collapse (0.38) is moderate-low because alternatives remain live for dissenting parties: theological grounding, relational autonomy, and posthuman openness. Resistance (0.45) comes from disability critique, decolonial critique, labor organizing, and data protection litigation. The temporal series share a single grid (0, 15, 30, 45, 60, 75), with 0 at the era of the 1948 rights instruments and 75 at the present algorithmic-governance era; every tracked metric is authored at every point, so no point receives a substituted end-state value.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge sharply. From the administering institution's position the reading is the only defensible basis for plural coexistence, and its extension into AI governance looks like protection. From the data subject's position the same framework supplies the language in which decisions about them are justified while the decisions remain unreadable. From the position outside the rationality gate, the framework's central criterion is itself the exclusion mechanism, even after legal-capacity law formally repudiated capacity testing. The AI operators experience the framework as a disclosure obligation that leaves their modeling untouched. The engine computes these differences from the declared power, exit, and role data; the claimed type does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are those the arrangement serves: autonomy bearers, whose choices are protected; enhancement seekers, whose expansions are permitted within rights limits; and AI operators, who collect the data and labor surplus of the governed. Declared victims are those who carry costs without comparable exit: data subjects and workers, constrained within the systems that score them, and persons outside the rationality gate, trapped within a guardianship they did not choose. The administering institutions are declared neither: they are agenda setters whose interpretive authority grows with every domain brought under the framework, and their structural position is arbitrage among instruments and jurisdictions rather than bearing the arrangement's costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading was built to secure recognition without shared theology, and that problem is contested rather than dead: arbitrary state power is constrained in many jurisdictions, while private, algorithmic administration of persons has expanded. Classifying it as a tangled rope rather than a snare matters because the coordination function is genuine and would be missed; classifying it as a tangled rope rather than a pure rope matters because the rationality criterion and the legitimation of opacity are asymmetric costs the coordination story covers. The receipt surface records where the material gains land (the operators who hold the data and labor surplus) and the cost class of fixing the arrangement (prohibitive, because removing it would leave legal personhood without a ground, not because it is unopposed).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    dignity_kernel_reading_grounding,
    'Which ground of dignity is correct: autonomy and rights, the divine image, or openness to transformation beyond the human?',
    'This constraint is one reading of the dignity kernel (autonomy_rights_reading). Resolution would require a shared normative framework capable of adjudicating between it, the imago_dei_reading, and the posthumanist_reading; none currently commands agreement across the parties.',
    'A sibling reading would change the ground of moral status (capacity versus gift versus openness), the membership criterion, the victim set, and the authority that adjudicates dignity claims. This reading''s extractiveness is authored for its own referent only and is not averaged across readings.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(dignity_kernel_reading_grounding, conceptual, 'Which reading of the dignity kernel grounds moral status.').

omega_variable(
    rationality_gate_membership,
    'Does grounding dignity in rationality exclude persons with diminished or intermittent cognition, or does the reading extend to them through potential and relational autonomy?',
    'Legal-capacity practice under supported decision-making, together with philosophical work on relational autonomy, compared against outcomes for people under guardianship.',
    'If the criterion remains exclusionary in practice, the victim set grows and the reading''s suppression is higher than authored; if the reading successfully extends, the victim set shrinks to those whose rights are violated by systems rather than by the criterion itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rationality_gate_membership, conceptual, 'Whether the autonomy criterion excludes or extends to atypical cognition.').

omega_variable(
    algorithmic_opacity_as_rights_violation,
    'Can opacity in automated decision systems be established as a violation of autonomy and rights, or does the reading lack the terms to reach non-deliberative systems?',
    'Enforcement records from data protection and AI regulation, plus cases where explanations were compelled and their effect on decisions measured.',
    'If opacity is cognizable, the reading''s coordination extends into AI governance and its extraction falls; if not, the framework legitimizes the systems without constraining them and the extraction is higher than authored.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(algorithmic_opacity_as_rights_violation, empirical, 'Whether the rights framework can reach algorithmic opacity.').

omega_variable(
    enhancement_autonomy_boundary,
    'Is cognitive or biological enhancement an expansion of autonomy or a substitution of the choosing subject, and where should rights limits fall?',
    'This is contested by preference: no empirical finding settles whether enhanced capacities belong to the person or replace her. Democratic deliberation over consent, access, and non-discrimination in enhancement markets is the available route.',
    'If enhancement is treated as autonomy-expanding, enhancement seekers remain beneficiaries and the reading''s scope widens; if treated as substitution, they become targets of the same framework and the victim set grows.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(enhancement_autonomy_boundary, preference, 'Where the autonomy reading draws the line on enhancement.').

omega_variable(
    authority_grounding_framing,
    'Is the authority that interprets this reading distributed across many parties, an expertise-based professional body, or the practice of constitutional adjudication itself?',
    'Survey how dignity claims are actually adjudicated across courts, regulators, ethics boards, and firms; the framing chosen changes the commitment-system pattern classification.',
    'The constraint authors authority as distributed, which omits an interpretation layer; an expertise or practice framing would add one and could change the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_framing, conceptual, 'Framing under-determination for the authority structure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dignity_kernel__autonomy_rights_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(dign_tr_t0, dignity_kernel__autonomy_rights_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(dign_tr_t15, dignity_kernel__autonomy_rights_reading, theater_ratio, 15, 0.16).
narrative_ontology:measurement(dign_tr_t30, dignity_kernel__autonomy_rights_reading, theater_ratio, 30, 0.2).
narrative_ontology:measurement(dign_tr_t45, dignity_kernel__autonomy_rights_reading, theater_ratio, 45, 0.25).
narrative_ontology:measurement(dign_tr_t60, dignity_kernel__autonomy_rights_reading, theater_ratio, 60, 0.29).
narrative_ontology:measurement(dign_tr_t75, dignity_kernel__autonomy_rights_reading, theater_ratio, 75, 0.32).

% Extraction over time
narrative_ontology:measurement(dign_be_t0, dignity_kernel__autonomy_rights_reading, base_extractiveness, 0, 0.26).
narrative_ontology:measurement(dign_be_t15, dignity_kernel__autonomy_rights_reading, base_extractiveness, 15, 0.3).
narrative_ontology:measurement(dign_be_t30, dignity_kernel__autonomy_rights_reading, base_extractiveness, 30, 0.34).
narrative_ontology:measurement(dign_be_t45, dignity_kernel__autonomy_rights_reading, base_extractiveness, 45, 0.38).
narrative_ontology:measurement(dign_be_t60, dignity_kernel__autonomy_rights_reading, base_extractiveness, 60, 0.41).
narrative_ontology:measurement(dign_be_t75, dignity_kernel__autonomy_rights_reading, base_extractiveness, 75, 0.44).

% Suppression requirement over time
narrative_ontology:measurement(dign_su_t0, dignity_kernel__autonomy_rights_reading, suppression_requirement, 0, 0.2).
narrative_ontology:measurement(dign_su_t15, dignity_kernel__autonomy_rights_reading, suppression_requirement, 15, 0.24).
narrative_ontology:measurement(dign_su_t30, dignity_kernel__autonomy_rights_reading, suppression_requirement, 30, 0.28).
narrative_ontology:measurement(dign_su_t45, dignity_kernel__autonomy_rights_reading, suppression_requirement, 45, 0.31).
narrative_ontology:measurement(dign_su_t60, dignity_kernel__autonomy_rights_reading, suppression_requirement, 60, 0.34).
narrative_ontology:measurement(dign_su_t75, dignity_kernel__autonomy_rights_reading, suppression_requirement, 75, 0.36).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dignity_kernel__autonomy_rights_reading, identity_coordination).
narrative_ontology:affects_constraint(dignity_kernel__autonomy_rights_reading, dignity_kernel__imago_dei_reading).
narrative_ontology:affects_constraint(dignity_kernel__autonomy_rights_reading, dignity_kernel__posthumanist_reading).

% DUAL FORMULATION NOTE:
% The dignity kernel decomposes into three readings that share a referent but ground it differently: autonomy and rights (this constraint), divine image, and posthuman openness. Each reading authors its own extractiveness for the same standing commitment; the links allow contamination to propagate between readings without averaging their values.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
