% ============================================================================
% CONSTRAINT STORY: coercion_legitimacy_boundary__proportionality_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_coercion_legitimacy_boundary__proportionality_reading, []).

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
 *   constraint_id: coercion_legitimacy_boundary__proportionality_reading
 *   human_readable: Severity-Graded Coercion Legitimacy Standard (Proportionality Reading)
 *   domain: public_health_policy/medical_ethics/constitutional_law
 *
 * SUMMARY:
 *   The severity-graded coercion standard is the working test for when a
 *   state may compel a medical intervention: coercion is legitimate in
 *   proportion to a pathogen's severity and transmissibility, which is why
 *   measles (R0 roughly 12 to 18, high complication rate) supports
 *   school-entry mandates while seasonal influenza (R0 roughly 1 to 2, low
 *   mortality outside high-risk groups) does not support compulsory
 *   vaccination. It is administered by public health agencies, enforced
 *   through schools and employers, reviewed by courts, and justified by the
 *   herd-immunity protection it affords people who cannot be vaccinated. The
 *   constraint is claimed as tangled rope: a genuine coordination function (a
 *   shared test that both licenses and limits coercion) operating together
 *   with asymmetric extraction (coerced families, children, healthcare
 *   workers, and objectors bear the costs; agencies and manufacturers collect
 *   authority and revenue). The metrics are authored descriptively and
 *   independently of the claim; the engine measures whether they agree.
 *
 * KEY AGENTS:
 *   - public_health_authorities: agenda setter (institutional power, administrative exit) - administers the severity grading and enforcement
 *   - mandated_families: payer (moderate power, constrained exit) - bear school-entry coercion for high-severity pathogens
 *   - unvaccinated_children: payer/excluded (powerless, trapped) - bear the injection or the exclusion with no voice
 *   - healthcare_workers_under_seasonal_mandates: payer (organized power, constrained exit) - bear compulsion for a low-severity pathogen
 *   - conscientious_objectors: payer (moderate power, constrained exit) - lose exemptions and pay penalties
 *   - immunocompromised_dependents: beneficiary (powerless, trapped) - receive herd immunity they cannot produce
 *   - vaccine_manufacturers: beneficiary (organized power, mobile exit) - collect mandate-driven demand
 *   - adjudicating_courts: observer (institutional power, analytical exit) - review the standard's application
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(coercion_legitimacy_boundary__proportionality_reading, 0.52).
domain_priors:suppression_score(coercion_legitimacy_boundary__proportionality_reading, 0.62).
domain_priors:theater_ratio(coercion_legitimacy_boundary__proportionality_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__proportionality_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__proportionality_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__proportionality_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__proportionality_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(coercion_legitimacy_boundary__proportionality_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(coercion_legitimacy_boundary__proportionality_reading, tangled_rope).
narrative_ontology:human_readable(coercion_legitimacy_boundary__proportionality_reading, "Severity-Graded Coercion Legitimacy Standard (Proportionality Reading)").
narrative_ontology:topic_domain(coercion_legitimacy_boundary__proportionality_reading, "public_health_policy/medical_ethics/constitutional_law").

domain_priors:requires_active_enforcement(coercion_legitimacy_boundary__proportionality_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(coercion_legitimacy_boundary__proportionality_reading, '6192530a-8a83-4ab4-8029-a3094d2168a8').
narrative_ontology:cs_kernel_codification('6192530a-8a83-4ab4-8029-a3094d2168a8', distributed).
narrative_ontology:cs_authority_grounding('6192530a-8a83-4ab4-8029-a3094d2168a8', expertise).
narrative_ontology:cs_interpretation_layer_present('6192530a-8a83-4ab4-8029-a3094d2168a8').
narrative_ontology:cs_reading_relation('6192530a-8a83-4ab4-8029-a3094d2168a8', coercion_legitimacy_boundary__bodily_autonomy_primary, forecloses).
narrative_ontology:cs_reading_relation('6192530a-8a83-4ab4-8029-a3094d2168a8', coercion_legitimacy_boundary__public_health_primary, influences).
narrative_ontology:cs_axiom('6192530a-8a83-4ab4-8029-a3094d2168a8', foundational, coercion_legitimacy_tracks_pathogen_severity_and_transmissibility).
narrative_ontology:cs_axiom_status(coercion_legitimacy_tracks_pathogen_severity_and_transmissibility, holdable).
narrative_ontology:cs_axiom_grounding('6192530a-8a83-4ab4-8029-a3094d2168a8', coercion_legitimacy_tracks_pathogen_severity_and_transmissibility, empirically_contingent).
narrative_ontology:cs_axiom('6192530a-8a83-4ab4-8029-a3094d2168a8', secondary, least_restrictive_alternative_presumption).
narrative_ontology:cs_axiom_status(least_restrictive_alternative_presumption, holdable).
narrative_ontology:cs_axiom_grounding('6192530a-8a83-4ab4-8029-a3094d2168a8', least_restrictive_alternative_presumption, instrumental).
narrative_ontology:cs_reference_frame('6192530a-8a83-4ab4-8029-a3094d2168a8', severity_graded_police_power).
narrative_ontology:cs_drift_state('6192530a-8a83-4ab4-8029-a3094d2168a8', post_covid_mandate_era, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('6192530a-8a83-4ab4-8029-a3094d2168a8', '').
narrative_ontology:cs_kernel_id(coercion_legitimacy_boundary__proportionality_reading, coercion_legitimacy_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(coercion_legitimacy_boundary__proportionality_reading, immunocompromised_dependents).
narrative_ontology:constraint_beneficiary(coercion_legitimacy_boundary__proportionality_reading, public_health_authorities).
narrative_ontology:constraint_beneficiary(coercion_legitimacy_boundary__proportionality_reading, vaccine_manufacturers).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__proportionality_reading, mandated_families).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__proportionality_reading, unvaccinated_children).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__proportionality_reading, healthcare_workers_under_seasonal_mandates).
narrative_ontology:constraint_victim(coercion_legitimacy_boundary__proportionality_reading, conscientious_objectors).
narrative_ontology:constraint_vindicates(coercion_legitimacy_boundary__proportionality_reading, proportionality_review_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the severity grading: compiles epidemiological evidence, sets the recommended immunization schedule, and issues the orders that schools and employers enforce. Its budget, jurisdiction, and credibility expand when mandates are upheld and contract when courts or legislatures revoke them. It can revise the standard it applies, so its own position is administrative rather than personal.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__proportionality_reading, public_health_authorities, agenda_setter,
    institutional, generational, arbitrage, national).

% Parents of school-age children who must document vaccination or obtain an exemption to keep a child enrolled. They weigh disease risk against vaccine risk and against the disruption of exclusion, and their practical options are compliance, exemption navigation, litigation, or changing schools or jurisdictions. They make the decision but do not receive the injection.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__proportionality_reading, mandated_families, payer,
    moderate, biographical, constrained, regional).

% The children who receive the injection or the exclusion. They cannot consent, have no seat in any adjudication, and bear whichever cost the adult decision produces: rare serious vaccine reactions or loss of schooling. Their situation does not vary with the severity of the pathogen; only the adults' options do.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__proportionality_reading, unvaccinated_children, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(coercion_legitimacy_boundary__proportionality_reading, unvaccinated_children, excluded).

% Hospital and clinic staff required to accept annual influenza vaccination, mask continuously, or leave employment. For influenza the severity-graded reasoning does not justify compulsion, so they face coercion without the justifying condition the standard promises. Their professional associations give them more collective leverage than a parent has, but the individual exit is the employer or the profession.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__proportionality_reading, healthcare_workers_under_seasonal_mandates, payer,
    organized, biographical, constrained, regional).

% People who refuse on religious or ethical grounds and who must litigate or relocate for an exemption. They carry penalties, exclusion, and legal costs, and their objection receives little weight precisely when severity is high and their costs are largest. They are heard in court but not in the design of the mandates.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__proportionality_reading, conscientious_objectors, payer,
    moderate, biographical, constrained, national).

% People who cannot be vaccinated because of treatment, transplant, or immune condition, and who rely on others' vaccination for protection. They receive the protective good without producing it, cannot escape the risk if others refuse, and have almost no bargaining power. Their situation is the strongest justification for the mandate and the weakest position in any negotiation over it.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__proportionality_reading, immunocompromised_dependents, beneficiary,
    powerless, biographical, trapped, national).

% Produce and sell the vaccines that mandates require. Revenue rises with mandate-driven demand and falls when exemptions expand; they benefit from the standard's application without administering it, are mobile across jurisdictions, and do not bear the coercion they profit from.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__proportionality_reading, vaccine_manufacturers, beneficiary,
    organized, generational, mobile, global).

% Review challenges to mandates and exemptions, interpret the severity standard with varying deference, and can strike or sustain the coercion. They neither receive vaccine revenue nor bear the coercion; their institutional interest is the authority of the standard they apply.
narrative_ontology:constraint_stakeholder(coercion_legitimacy_boundary__proportionality_reading, adjudicating_courts, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(coercion_legitimacy_boundary__proportionality_reading, vaccine_manufacturers).
narrative_ontology:fixing_cost_class(coercion_legitimacy_boundary__proportionality_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, severity-graded test for when coercion is justified, so that jurisdictions facing the same pathogen reach comparable answers, and so that vaccination is coordinated enough to maintain herd immunity for those who cannot be vaccinated. It also coordinates expectations between schools, employers, courts, and agencies that would otherwise each improvise.
% TRANSFER_FUNCTION: Moves liberty and bodily integrity from the coerced (families, children, healthcare workers, objectors) toward herd immunity held by the immunocompromised and the wider population; moves money toward vaccine manufacturers through guaranteed demand; and moves administrative authority toward public health agencies.
% ABSENT_VOICES: Children subject to school-entry mandates have no seat at the table; residents of low-income countries with the highest measles mortality are absent from the rich-world debate that sets the threshold; people with contraindications are structurally excluded from the trial evidence the standard uses. Objectors are present in litigation but excluded from mandate design.
% DISAPPEARANCE_RATIONALE: If the standard vanished overnight, school-entry requirements and healthcare-worker mandates would lose their shared justification test: some jurisdictions would keep coercion for mild pathogens (influenza mandates would persist), others would drop measles requirements, courts would fall back on raw emergency-power claims, and exemption policy would fragment further. Uptake in mandate-heavy jurisdictions would likely fall and litigation would shift from proportionality to bare authority.
% FOUNDING_PROBLEM: Epidemic response had no principled limit on state compulsion: authorities could over-coerce for trivial risk or under-coerce against a dangerous pathogen, and there was no shared test to distinguish the cases or to say when compulsion may resume.
% FOUNDING_PROBLEM_CORROBORATION: Courts attest it from outside the beneficiary set (Jacobson v. Massachusetts's own necessity limits, and later decisions narrowing deference), as do objectors and independent epidemiologists who dispute whether the standard is applied consistently (influenza mandates persist despite low severity). The agencies and manufacturers that benefit from mandates attest that the standard works; their attestation is the interested one.
narrative_ontology:disappearance_verdict(coercion_legitimacy_boundary__proportionality_reading, world_rearranges).
narrative_ontology:founding_problem_status(coercion_legitimacy_boundary__proportionality_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(coercion_legitimacy_boundary__proportionality_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(coercion_legitimacy_boundary__proportionality_reading, 'none', 1).
narrative_ontology:epsilon_provenance(coercion_legitimacy_boundary__proportionality_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(coercion_legitimacy_boundary__proportionality_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(coercion_legitimacy_boundary__proportionality_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(coercion_legitimacy_boundary__proportionality_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate at interval end (0.52): the standard both licenses and limits coercion, so the coerced bear real costs without the arrangement being pure extraction. Suppression is higher (0.62) because school exclusion and employment termination are hard barriers rather than preferences, and they are enforced. Theater is moderate (0.34): adjudication is real, but much of it ratifies prior agency decisions, and the ritual of case-by-case review grows as authority erodes. Accessibility collapse is comparatively low (0.45) because exemptions, jurisdictional variation, and judicial review remain open; resistance (0.55) is substantial, coming from objectors, from healthcare workers under low-severity mandates, and from autonomy litigants. All three temporal series share one eight-point grid over 0 to 120 so that no metric is sampled on a different clock: suppression and extraction rise through the school-entry era, peak during the COVID emergency, and partially retreat afterward while theater continues to climb.
 *
 * PERSPECTIVAL GAP:
 *   From the administrative seat this is a coordination structure: a shared evidentiary test that makes coercion predictable and reviewable. From an objector's seat the same structure is coercion without a voice, since severity is decided by the authority that benefits from the mandate. From the immunocompromised seat it is protection produced by others' coercion and the one structure that addresses their risk. From the child's seat it is compulsion with no representation at all. The engine computes each seat's type from power, exit, and role; the divergence is the point, not an inconsistency.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the immunocompromised receive herd immunity they cannot produce (directionality near the beneficiary end, though their power is nil); vaccine manufacturers receive mandate-driven demand (low directionality, mobile exit); public health authorities receive jurisdiction and budget (low to middle, since their authority is also constrained by the standard). Targets: families and children under school-entry mandates (high directionality; children trapped); healthcare workers under influenza mandates (high directionality; their coercion is not justified by the standard's own severity criterion); conscientious objectors (high directionality; constrained exit). Courts sit near the analytical pole: they neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is contested, not dead: the coercion-limit problem is live and the standard still does some of the work, which is why the claim is tangled rope rather than snare or piton. A snare reading would be correct if the severity criterion were pure cover, that is, if the same coercion were applied regardless of pathogen or if adjudication never changed an outcome. A rope reading would be correct if the coerced were net beneficiaries with real alternatives. Neither fits: the standard demonstrably limits (low-severity mandates are controversial precisely because the criterion names them as unjustified) while costs fall asymmetrically and beneficiaries include parties with no stake in the limiting. The arrangement is not a piton either: enforcement is not merely theatrical (exclusion is real), even though theater rises as authority erodes. The founding problem status (contested) paired with the disappearance verdict (world rearranges) does not produce the dead-plus-rearranges capture flag; the genealogy question is genuinely open because the standard's remit has expanded to pathogens it was not designed around.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_frame_underdetermination,
    'This constraint is the proportionality_reading of kernel coercion_legitimacy_boundary. Where is the disagreement with the sibling readings located, and what would a sibling reading change structurally?',
    'Compare the emitted constraints of the three readings: proportionality varies the victim set by pathogen; public_health_primary keeps state authority largely intact across pathogens; bodily_autonomy_primary makes consent the gate and the victim set universal to any compelled intervention.',
    'If a sibling frame dominates in the relevant jurisdiction, this story''s epsilon is mis-stated for that jurisdiction: much higher under autonomy_primary, lower under public_health_primary.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_frame_underdetermination, conceptual, 'Reading-frame under-determination of the coercion legitimacy boundary kernel.').

omega_variable(
    pathogen_severity_threshold,
    'Where exactly does the severity and transmission threshold sit, and is it principled or post hoc?',
    'A pre-registered decision rule (for example, expected hospitalizations averted per coerced person) fixed before the fact, tested on pathogens with intermediate profiles such as varicella, pertussis, RSV, and mpox.',
    'If the threshold is post hoc, the conclusion that influenza does not justify coercion is an artifact, and the compulsion of healthcare workers is unjustified by the reading''s own lights, raising effective extraction for that seat.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(pathogen_severity_threshold, empirical, 'Whether the measles/influenza boundary is principled.').

omega_variable(
    adjudication_vs_ratification,
    'Is case-by-case adjudication genuine deliberation on severity and transmission, or ratification of pre-set agency policy?',
    'Compare agency recommendations with adjudicated outcomes across cases; check whether adjudication ever rejected a high-severity mandate or approved a low-severity one against agency preference.',
    'If ratification dominates, the theater ratio is higher than authored and the standard functions less as a limit than as a legitimation ritual.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(adjudication_vs_ratification, empirical, 'Whether adjudication is functional or theatrical.').

omega_variable(
    suppression_mechanism,
    'For the coerced, is suppression structural (legal exclusion, penalties) or internalized (normative compliance)?',
    'Post-mandate persistence: whether uptake and exclusion effects persist after mandates are lifted.',
    'If internalized compliance dominates, effective suppression is higher than the scalar suggests and exit does not relieve it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression in mandate compliance.').

omega_variable(
    exemption_access_equity,
    'Are exemptions distributed by need or by the ability to navigate the system?',
    'Administrative data on exemption grants by income, race, and region.',
    'If access is unequal, the victim set is determined less by pathogen severity than by class position, shifting directionality toward the powerless.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exemption_access_equity, empirical, 'Exemption access equity.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(coercion_legitimacy_boundary__proportionality_reading, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(coer_tr_t0, coercion_legitimacy_boundary__proportionality_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(coer_tr_t20, coercion_legitimacy_boundary__proportionality_reading, theater_ratio, 20, 0.12).
narrative_ontology:measurement(coer_tr_t40, coercion_legitimacy_boundary__proportionality_reading, theater_ratio, 40, 0.15).
narrative_ontology:measurement(coer_tr_t60, coercion_legitimacy_boundary__proportionality_reading, theater_ratio, 60, 0.18).
narrative_ontology:measurement(coer_tr_t80, coercion_legitimacy_boundary__proportionality_reading, theater_ratio, 80, 0.22).
narrative_ontology:measurement(coer_tr_t100, coercion_legitimacy_boundary__proportionality_reading, theater_ratio, 100, 0.27).
narrative_ontology:measurement(coer_tr_t115, coercion_legitimacy_boundary__proportionality_reading, theater_ratio, 115, 0.3).
narrative_ontology:measurement(coer_tr_t120, coercion_legitimacy_boundary__proportionality_reading, theater_ratio, 120, 0.34).

% Extraction over time
narrative_ontology:measurement(coer_be_t0, coercion_legitimacy_boundary__proportionality_reading, base_extractiveness, 0, 0.2).
narrative_ontology:measurement(coer_be_t20, coercion_legitimacy_boundary__proportionality_reading, base_extractiveness, 20, 0.24).
narrative_ontology:measurement(coer_be_t40, coercion_legitimacy_boundary__proportionality_reading, base_extractiveness, 40, 0.28).
narrative_ontology:measurement(coer_be_t60, coercion_legitimacy_boundary__proportionality_reading, base_extractiveness, 60, 0.33).
narrative_ontology:measurement(coer_be_t80, coercion_legitimacy_boundary__proportionality_reading, base_extractiveness, 80, 0.38).
narrative_ontology:measurement(coer_be_t100, coercion_legitimacy_boundary__proportionality_reading, base_extractiveness, 100, 0.44).
narrative_ontology:measurement(coer_be_t115, coercion_legitimacy_boundary__proportionality_reading, base_extractiveness, 115, 0.58).
narrative_ontology:measurement(coer_be_t120, coercion_legitimacy_boundary__proportionality_reading, base_extractiveness, 120, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(coer_su_t0, coercion_legitimacy_boundary__proportionality_reading, suppression_requirement, 0, 0.15).
narrative_ontology:measurement(coer_su_t20, coercion_legitimacy_boundary__proportionality_reading, suppression_requirement, 20, 0.18).
narrative_ontology:measurement(coer_su_t40, coercion_legitimacy_boundary__proportionality_reading, suppression_requirement, 40, 0.22).
narrative_ontology:measurement(coer_su_t60, coercion_legitimacy_boundary__proportionality_reading, suppression_requirement, 60, 0.3).
narrative_ontology:measurement(coer_su_t80, coercion_legitimacy_boundary__proportionality_reading, suppression_requirement, 80, 0.38).
narrative_ontology:measurement(coer_su_t100, coercion_legitimacy_boundary__proportionality_reading, suppression_requirement, 100, 0.48).
narrative_ontology:measurement(coer_su_t115, coercion_legitimacy_boundary__proportionality_reading, suppression_requirement, 115, 0.68).
narrative_ontology:measurement(coer_su_t120, coercion_legitimacy_boundary__proportionality_reading, suppression_requirement, 120, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(coercion_legitimacy_boundary__proportionality_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(coercion_legitimacy_boundary__proportionality_reading, coercion_legitimacy_boundary__public_health_primary).
narrative_ontology:affects_constraint(coercion_legitimacy_boundary__proportionality_reading, coercion_legitimacy_boundary__bodily_autonomy_primary).

% DUAL FORMULATION NOTE:
% The three readings instantiate the same kernel under different gating premises: pathogen severity (this reading), collective benefit (public_health_primary), consent (bodily_autonomy_primary). They are separate constraints because their epsilon values and victim sets differ structurally; the network links let contamination propagate between them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
