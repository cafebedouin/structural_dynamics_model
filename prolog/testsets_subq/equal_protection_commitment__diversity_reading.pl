% ============================================================================
% CONSTRAINT STORY: equal_protection_commitment__diversity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-18
% Status: [CONTESTED]
% ============================================================================

:- module(constraint_equal_protection_commitment__diversity_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: equal_protection_commitment__diversity_reading
 *   human_readable: Equal Protection Diversity Reading: Race as One Factor Among Many
 *   domain: constitutional_law/education/social_policy
 *
 * SUMMARY:
 *   Selective universities read applications holistically and treat racial
 *   identity as one consideration among many in assembling an entering class.
 *   Under this reading of equal protection the practice is lawful:
 *   educational diversity is a compelling interest, and individualized review
 *   is the narrow tailoring that keeps race from becoming decisive. The
 *   arrangement distributes admissions discretion to institutions, a share of
 *   scarce seats toward applicants from underrepresented groups, and the
 *   costs of opacity and racial classification across the entire applicant
 *   pool. It is administered by admissions offices, bounded by courts, and
 *   defended against sustained litigation, and it carries an explicit
 *   expectation that it will not be needed indefinitely.
 *
 * KEY AGENTS:
 *   - selective_universities: beneficiary and agenda-setter (institutional/constrained) - administers holistic review and gains admissions discretion
 *   - underrepresented_minority_applicants: beneficiary and bearer of classification (powerless/constrained) - receives consideration, carries racial sorting
 *   - individual_applicants: primary target (powerless/constrained) - bears opacity, classification and displaced seats
 *   - constitutional_courts: doctrinal agenda-setter (institutional/analytical) - fixes the boundaries of permissible consideration
 *   - admissions_opponents: excluded objector (organized/mobile) - overruled doctrinally, hard-pressed to sustain individual injury
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(equal_protection_commitment__diversity_reading, 0.28).
domain_priors:suppression_score(equal_protection_commitment__diversity_reading, 0.26).
domain_priors:theater_ratio(equal_protection_commitment__diversity_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(equal_protection_commitment__diversity_reading, extractiveness, 0.28).
narrative_ontology:constraint_metric(equal_protection_commitment__diversity_reading, suppression_requirement, 0.26).
narrative_ontology:constraint_metric(equal_protection_commitment__diversity_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(equal_protection_commitment__diversity_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(equal_protection_commitment__diversity_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(equal_protection_commitment__diversity_reading, tangled_rope).
narrative_ontology:human_readable(equal_protection_commitment__diversity_reading, "Equal Protection Diversity Reading: Race as One Factor Among Many").
narrative_ontology:topic_domain(equal_protection_commitment__diversity_reading, "constitutional_law/education/social_policy").

domain_priors:requires_active_enforcement(equal_protection_commitment__diversity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(equal_protection_commitment__diversity_reading, 'f4993c24-c217-4cdd-91b4-918cab8c5dc4').
narrative_ontology:cs_kernel_codification('f4993c24-c217-4cdd-91b4-918cab8c5dc4', fixed_text).
narrative_ontology:cs_authority_grounding('f4993c24-c217-4cdd-91b4-918cab8c5dc4', lineage).
narrative_ontology:cs_interpretation_layer_present('f4993c24-c217-4cdd-91b4-918cab8c5dc4').
narrative_ontology:cs_reading_relation('f4993c24-c217-4cdd-91b4-918cab8c5dc4', equal_protection_commitment__colorblind_reading, forecloses).
narrative_ontology:cs_reading_relation('f4993c24-c217-4cdd-91b4-918cab8c5dc4', equal_protection_commitment__remedial_reading, influences).
narrative_ontology:cs_axiom('f4993c24-c217-4cdd-91b4-918cab8c5dc4', foundational, educational_diversity_is_compelling_interest).
narrative_ontology:cs_axiom_status(educational_diversity_is_compelling_interest, holdable).
narrative_ontology:cs_axiom_grounding('f4993c24-c217-4cdd-91b4-918cab8c5dc4', educational_diversity_is_compelling_interest, instrumental).
narrative_ontology:cs_axiom('f4993c24-c217-4cdd-91b4-918cab8c5dc4', secondary, holistic_individualized_review_is_required_narrow_tailoring).
narrative_ontology:cs_axiom_status(holistic_individualized_review_is_required_narrow_tailoring, holdable).
narrative_ontology:cs_axiom_grounding('f4993c24-c217-4cdd-91b4-918cab8c5dc4', holistic_individualized_review_is_required_narrow_tailoring, conventional).
narrative_ontology:cs_created_at('f4993c24-c217-4cdd-91b4-918cab8c5dc4', '').
narrative_ontology:cs_kernel_id(equal_protection_commitment__diversity_reading, equal_protection_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(equal_protection_commitment__diversity_reading, selective_universities).
narrative_ontology:constraint_beneficiary(equal_protection_commitment__diversity_reading, underrepresented_minority_applicants).
narrative_ontology:constraint_victim(equal_protection_commitment__diversity_reading, individual_applicants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(equal_protection_commitment__diversity_reading, underrepresented_minority_applicants).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Design and administer holistic admissions: they read files, weigh racial identity as one consideration among many, and defend the practice in litigation. The arrangement hands them discretion over the composition of their classes and authority to define their educational mission. They are bound by narrow-tailoring requirements, cannot exempt themselves from the constitutional standard, and lose the discretion if the governing reading shifts.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__diversity_reading, selective_universities, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(equal_protection_commitment__diversity_reading, selective_universities, beneficiary).

% Their racial identity can count in their favor at institutions practicing holistic review, and they are simultaneously classified, ranked, and often told their admission is attributable to race. They cannot opt out of being racially sorted, cannot observe the weight their race carried, and face the same opaque file review as everyone else. They may gain admission and still carry the classification and its stigma.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__diversity_reading, underrepresented_minority_applicants, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(equal_protection_commitment__diversity_reading, underrepresented_minority_applicants, payer).

% Every applicant's file is read under a process whose weights are not disclosed. An applicant who suspects race displaced them cannot see the calculation, cannot easily show individual injury, and must apply elsewhere or accept the outcome. The cost is diffuse and borne by the whole pool: opacity, racial classification, and displaced seats.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__diversity_reading, individual_applicants, payer,
    powerless, biographical, constrained, national).

% Interpret the equal protection commitment and fix the boundaries within which universities may consider race. They neither collect the admissions discretion nor pay the classification cost; they adjudicate it, and their holdings determine whether the practice survives at all.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__diversity_reading, constitutional_courts, agenda_setter,
    institutional, generational, analytical, national).

% Organizations and individual claimants who argue that racial classification in admissions is unlawful. Under this reading their objections are overruled doctrinally, and their individual claims are hard to sustain against holistic review's opacity; they are procedurally in the courtroom but structurally outside the arrangement's design. Their position strengthened only as the doctrine itself moved.
narrative_ontology:constraint_stakeholder(equal_protection_commitment__diversity_reading, admissions_opponents, excluded,
    organized, generational, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(equal_protection_commitment__diversity_reading, selective_universities).
narrative_ontology:fixing_cost_class(equal_protection_commitment__diversity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one shared legal standard for when an educational institution may treat racial identity as a consideration in allocating scarce admissions seats, so that pluralistic institutions can pursue their educational missions without each improvising its own racial sorting rule, and applicants face a single framework rather than a patchwork.
% TRANSFER_FUNCTION: Moves admissions discretion and mission authority to universities; moves a share of scarce seats toward applicants from underrepresented groups; and moves the costs of opacity, racial classification, and displaced seats onto the applicant pool as a whole.
% ABSENT_VOICES: Rejected applicants who cannot see what weight their race carried, and constituencies that object to race-conscious classification altogether. They are overruled by the doctrine and, before organizational standing, could rarely sustain individual injury claims against holistic review; voters in several jurisdictions banned the practice outright, and that position is not represented in the arrangement's design.
% DISAPPEARANCE_RATIONALE: If the reading vanished overnight, selective universities would immediately re-sort their pools using the remaining permissible proxies (socioeconomic status, first-generation status, geography, essays), admissions staff would shrink their race-conscious review apparatus, litigation would migrate to proxy-sorting claims, and the composition of entering classes at selective institutions would shift. The educational mission does not disappear, but the legal architecture around it does.
% FOUNDING_PROBLEM: After generations of formal exclusion, selective institutions needed a lawful way to enroll racially diverse classes without imposing the fixed quotas the equal protection commitment forbids; the doctrine had to mark a principled middle path between exclusion and quota.
% FOUNDING_PROBLEM_CORROBORATION: The universities, which benefit from the arrangement, attest the problem is still live. Outside that beneficiary set: the Supreme Court and the plaintiffs challenging the practice attest the problem is resolved by prohibiting racial classification, while independent enrollment data from jurisdictions that banned it (California, Michigan, Washington) corroborates that the compositional problem persists and shifts rather than disappears.
narrative_ontology:disappearance_verdict(equal_protection_commitment__diversity_reading, world_rearranges).
narrative_ontology:founding_problem_status(equal_protection_commitment__diversity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(equal_protection_commitment__diversity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(equal_protection_commitment__diversity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(equal_protection_commitment__diversity_reading, 0.28, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(equal_protection_commitment__diversity_reading_tests).
:- end_tests(equal_protection_commitment__diversity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored as procedural. Extractiveness 0.28 because the constraint governs how a decision is made rather than what is transferred, so extraction is diffuse and hard to attribute. Suppression 0.26: no direct coercion, but opacity makes individual challenge difficult and race-blind admissions are foreclosed inside participating institutions. Theater 0.32: individualized assessment is partly ritual, and the post-2023 pursuit of the same goals through race-neutral proxies suggests the racial factor was doing less work than the ritual claimed. Accessibility collapse 0.40: alternatives (other institutions, race-neutral policies, legal challenge) persist. Resistance 0.72: referenda, legislation and litigation have opposed the practice continuously across the interval. Claim and metrics are authored independently; if the engine computes a different type from this data, that divergence is the measurement, not an error.
 *
 * PERSPECTIVAL GAP:
 *   From the university's seat the arrangement is a bounded, defensible way to pursue a mission. From the applicant's seat it is an opaque classification system in which the weights are invisible and injury is nearly impossible to establish. From the court's seat it is a doctrinal boundary that can be redrawn. The engine derives per-seat types from power and exit, so these perspectives diverge structurally rather than by editorial choice.
 *
 * DIRECTIONALITY LOGIC:
 *   Universities are beneficiaries and agenda-setters: the constraint subsidizes their discretion, so their d sits near the beneficiary end. Applicants from underrepresented groups gain consideration but carry classification, so their d sits near the middle. The applicant pool as a whole is the target: it pays opacity and displaced seats with constrained exit, so its d sits toward the target end. Courts are analytical, neither collecting nor paying. No overrides are declared because the beneficiary/victim declarations plus exit options already carry these relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   Classification prevents mislabeling in both directions. A pure-extraction account would dismiss the diversity interest as cover and miss the genuine coordination service the standard provides; a pure-coordination account would miss that discretion accrues to institutions while costs fall on applicants. After 2023 the live question is mandatrophy: the doctrinal mandate is formally dead, yet the admissions apparatus persists through race-neutral proxies. Whether what remains is a tangled rope under a new rule or a piton maintained by institutional inertia is exactly what the metrics and the theater ratio are meant to discriminate.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    committer_reading_location,
    'This constraint is one reading (diversity_reading) of the equal_protection_commitment kernel; where is the disagreement with the sibling readings (colorblind_reading, remedial_reading) structurally located?',
    'Historical and doctrinal analysis of the Fourteenth Amendment''s framing and of the consequences of each reading, plus comparison of the beneficiary and victim sets each reading produces.',
    'If the colorblind reading is adopted, this constraint becomes a prohibition and extraction relocates onto classified applicants; if the remedial reading is adopted, the beneficiary set shifts from universities to subordinated groups and epsilon is assessed against a different standing arrangement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(committer_reading_location, conceptual, 'Which reading of the equal protection commitment governs; the disagreement is at the permissibility and purpose of race-conscious classification, not at the commitment itself.').

omega_variable(
    victim_set_breadth,
    'Is the victim set the whole applicant pool (opacity, classification, displaced seats) or only the applicants who would have been admitted under a race-blind rule?',
    'Admissions and enrollment data before and after race-neutral mandates (California, Michigan, Washington), broken out by group and socioeconomic band, together with file-level evidence on how much weight race carried.',
    'If the cost falls only on displaced applicants, extractiveness falls substantially; if classification and opacity cost every applicant, it holds at the authored level.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_breadth, empirical, 'How wide the victim set is.').

omega_variable(
    diversity_interest_genuine_or_cover,
    'Is educational diversity a genuine coordination function, or a cover for institutional prestige and racial balancing?',
    'Compare entering-class composition under holistic review with the composition achievable under exhausted race-neutral alternatives; the narrow-tailoring requirement''s own workable-alternatives test supplies the standard.',
    'If cover, the constraint shifts toward pure extraction with universities as capturers; if genuine, it shifts toward coordination with the extraction attributable to procedural opacity rather than bad faith.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(diversity_interest_genuine_or_cover, empirical, 'Whether the compelling interest is real or a justification layer.').

omega_variable(
    sunset_expectation_status,
    'The doctrine expected race-conscious admissions to end within 25 years; does that expectation make the arrangement transitional (scaffold) or is it aspirational language with no enforcement?',
    'Whether race-conscious admissions are actually abandoned by the horizon or persist through race-neutral proxies, and whether any enforcement mechanism attaches to the sunset language.',
    'If the sunset is real and enforced, the claimed type moves to scaffold; if it is theater, the theater ratio is understated and the arrangement is a steady-state tangled rope.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunset_expectation_status, conceptual, 'Whether the 25-year sunset is structural or rhetorical.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(equal_protection_commitment__diversity_reading, 0, 45).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(equa_tr_t0, equal_protection_commitment__diversity_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(equa_tr_t9, equal_protection_commitment__diversity_reading, theater_ratio, 9, 0.13).
narrative_ontology:measurement(equa_tr_t18, equal_protection_commitment__diversity_reading, theater_ratio, 18, 0.17).
narrative_ontology:measurement(equa_tr_t27, equal_protection_commitment__diversity_reading, theater_ratio, 27, 0.22).
narrative_ontology:measurement(equa_tr_t36, equal_protection_commitment__diversity_reading, theater_ratio, 36, 0.28).
narrative_ontology:measurement(equa_tr_t45, equal_protection_commitment__diversity_reading, theater_ratio, 45, 0.32).

% Extraction over time
narrative_ontology:measurement(equa_be_t0, equal_protection_commitment__diversity_reading, base_extractiveness, 0, 0.12).
narrative_ontology:measurement(equa_be_t9, equal_protection_commitment__diversity_reading, base_extractiveness, 9, 0.16).
narrative_ontology:measurement(equa_be_t18, equal_protection_commitment__diversity_reading, base_extractiveness, 18, 0.2).
narrative_ontology:measurement(equa_be_t27, equal_protection_commitment__diversity_reading, base_extractiveness, 27, 0.25).
narrative_ontology:measurement(equa_be_t36, equal_protection_commitment__diversity_reading, base_extractiveness, 36, 0.3).
narrative_ontology:measurement(equa_be_t45, equal_protection_commitment__diversity_reading, base_extractiveness, 45, 0.28).

% Suppression requirement over time
narrative_ontology:measurement(equa_su_t0, equal_protection_commitment__diversity_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(equa_su_t9, equal_protection_commitment__diversity_reading, suppression_requirement, 9, 0.14).
narrative_ontology:measurement(equa_su_t18, equal_protection_commitment__diversity_reading, suppression_requirement, 18, 0.18).
narrative_ontology:measurement(equa_su_t27, equal_protection_commitment__diversity_reading, suppression_requirement, 27, 0.24).
narrative_ontology:measurement(equa_su_t36, equal_protection_commitment__diversity_reading, suppression_requirement, 36, 0.3).
narrative_ontology:measurement(equa_su_t45, equal_protection_commitment__diversity_reading, suppression_requirement, 45, 0.26).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(equal_protection_commitment__diversity_reading, resource_allocation).
narrative_ontology:affects_constraint(equal_protection_commitment__diversity_reading, equal_protection_commitment__colorblind_reading).
narrative_ontology:affects_constraint(equal_protection_commitment__diversity_reading, equal_protection_commitment__remedial_reading).

% DUAL FORMULATION NOTE:
% One of three readings of the equal_protection_commitment kernel. This reading authorizes race as one factor among many for educational diversity; the colorblind reading forbids state racial classification entirely; the remedial reading authorizes race-consciousness to dismantle a caste system. Each is a separate constraint with its own epsilon because the standing arrangement each describes, and the beneficiary/victim sets each produces, differ structurally.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
