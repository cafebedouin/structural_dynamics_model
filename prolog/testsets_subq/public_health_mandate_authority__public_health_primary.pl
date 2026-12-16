% ============================================================================
% CONSTRAINT STORY: public_health_mandate_authority__public_health_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_public_health_mandate_authority__public_health_primary, []).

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
 *   constraint_id: public_health_mandate_authority__public_health_primary
 *   human_readable: Public Health Mandate Authority (Public-Health-Primary Reading)
 *   domain: public_health/constitutional_law/bioethics
 *
 * SUMMARY:
 *   The public health mandate authority is the legal and institutional power
 *   of health agencies to impose vaccination, testing, masking, or isolation
 *   requirements, enforced through conditions on employment, schooling, and
 *   service access. This story is one reading of the contested kernel
 *   public_health_mandate_authority. The public_health_primary reading holds
 *   that the mandate is an obligation to protect the vulnerable commons:
 *   immunocompromised people who cannot mount protective immunity, and
 *   healthcare infrastructure that must absorb surge. Sibling readings are
 *   separate constraints, not parts of this one: bodily_autonomy_primary
 *   treats the mandate as a categorical violation of bodily sovereignty, and
 *   proportionality_reading treats legitimacy as a sliding scale over threat
 *   severity, alternatives, coercion magnitude, and duration. They are linked
 *   via network.affects_constraints. The referent is the same standing
 *   arrangement in all three; the readings differ in how they assess it: this
 *   reading authors moderate extractiveness (0.45) because it sees the
 *   mandate as protective coordination carrying a real but bounded coercion
 *   cost concentrated on the resistant, while the autonomy reading would
 *   author substantially higher extractiveness (the coercion is the essence)
 *   and the proportionality reading authors threat-conditional
 *   extractiveness.
 *
 * KEY AGENTS:
 *   - public_health_agencies: agenda setter (institutional/constrained) - issue, administer, and defend mandates at legal and political risk
 *   - immunocompromised_population: primary beneficiary (powerless/trapped) - their safety depends on other people's immunity and they cannot buy that protection privately
 *   - healthcare_infrastructure: beneficiary (institutional/constrained) - absorbs surge and enforces mandates on its own workforce
 *   - vaccinated_public: beneficiary (organized/mobile) - receives herd protection but can exit risk expectations more easily than anyone else
 *   - mandate_resistant_individuals: payer (moderate/constrained) - bear exclusion and compulsion; this reading treats that cost as chosen rather than inflicted
 *   - frontline_healthcare_workers: payer and beneficiary (organized/constrained) - protected by and subject to the same instrument
 *   - people_with_medical_contraindications: payer (powerless/trapped) - cannot comply at any price but are swept by exclusion when exemptions are narrow
 *   - unvaccinated_low_income_workers: payer, excluded (powerless/trapped) - least buffer against exclusion and least represented in either side of the debate
 *   - courts_constitutional_review: observer (institutional/analytical) - balance necessity against rights without paying any of the costs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(public_health_mandate_authority__public_health_primary, 0.45).
domain_priors:suppression_score(public_health_mandate_authority__public_health_primary, 0.58).
domain_priors:theater_ratio(public_health_mandate_authority__public_health_primary, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(public_health_mandate_authority__public_health_primary, extractiveness, 0.45).
narrative_ontology:constraint_metric(public_health_mandate_authority__public_health_primary, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(public_health_mandate_authority__public_health_primary, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(public_health_mandate_authority__public_health_primary, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(public_health_mandate_authority__public_health_primary, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(public_health_mandate_authority__public_health_primary, tangled_rope).
narrative_ontology:human_readable(public_health_mandate_authority__public_health_primary, "Public Health Mandate Authority (Public-Health-Primary Reading)").
narrative_ontology:topic_domain(public_health_mandate_authority__public_health_primary, "public_health/constitutional_law/bioethics").

domain_priors:requires_active_enforcement(public_health_mandate_authority__public_health_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(public_health_mandate_authority__public_health_primary, 'bcdec778-9e7c-477a-8d14-51aa879c7188').
narrative_ontology:cs_kernel_codification('bcdec778-9e7c-477a-8d14-51aa879c7188', formalized).
narrative_ontology:cs_authority_grounding('bcdec778-9e7c-477a-8d14-51aa879c7188', lineage).
narrative_ontology:cs_interpretation_layer_present('bcdec778-9e7c-477a-8d14-51aa879c7188').
narrative_ontology:cs_reading_relation('bcdec778-9e7c-477a-8d14-51aa879c7188', public_health_mandate_authority__bodily_autonomy_primary, coexists_with).
narrative_ontology:cs_reading_relation('bcdec778-9e7c-477a-8d14-51aa879c7188', public_health_mandate_authority__proportionality_reading, influences).
narrative_ontology:cs_axiom('bcdec778-9e7c-477a-8d14-51aa879c7188', foundational, collective_protection_obligation).
narrative_ontology:cs_axiom_status(collective_protection_obligation, holdable).
narrative_ontology:cs_axiom_grounding('bcdec778-9e7c-477a-8d14-51aa879c7188', collective_protection_obligation, deontological).
narrative_ontology:cs_axiom('bcdec778-9e7c-477a-8d14-51aa879c7188', foundational, epidemic_externality_grounds_compulsion).
narrative_ontology:cs_axiom_status(epidemic_externality_grounds_compulsion, holdable).
narrative_ontology:cs_axiom_grounding('bcdec778-9e7c-477a-8d14-51aa879c7188', epidemic_externality_grounds_compulsion, instrumental).
narrative_ontology:cs_reference_frame('bcdec778-9e7c-477a-8d14-51aa879c7188', vulnerable_commons_protection_obligation).
narrative_ontology:cs_drift_state('bcdec778-9e7c-477a-8d14-51aa879c7188', post_emergency_legal_reversal, gap(authority_erosion, substantial, true)).
narrative_ontology:cs_created_at('bcdec778-9e7c-477a-8d14-51aa879c7188', '').
narrative_ontology:cs_kernel_id(public_health_mandate_authority__public_health_primary, public_health_mandate_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__public_health_primary, immunocompromised_population).
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__public_health_primary, healthcare_infrastructure).
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__public_health_primary, vaccinated_public).
narrative_ontology:constraint_victim(public_health_mandate_authority__public_health_primary, frontline_healthcare_workers).
narrative_ontology:constraint_victim(public_health_mandate_authority__public_health_primary, people_with_medical_contraindications).
narrative_ontology:constraint_victim(public_health_mandate_authority__public_health_primary, unvaccinated_low_income_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(public_health_mandate_authority__public_health_primary, frontline_healthcare_workers).
narrative_ontology:constraint_victim(public_health_mandate_authority__public_health_primary, mandate_resistant_individuals).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hold statutory and constitutional authority to declare emergencies, issue orders, and enforce them through licensing, funding, and employment conditions. They carry the legal risk of every order, depend on political tolerance and court deference, and cannot abandon the role without forfeiting institutional credibility. Their authority expands in emergencies and contracts under litigation.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__public_health_primary, public_health_agencies, agenda_setter,
    institutional, generational, constrained, national).

% People whose immune response is weakened by treatment, transplant, or disease. They cannot fully protect themselves: their risk depends on other people's immunity. The mandate's protection reaches them as a non-excludable good they cannot buy privately, and their risk rises first when others decline. They have no exit from shared air and public infrastructure.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__public_health_primary, immunocompromised_population, beneficiary,
    powerless, biographical, trapped, national).

% Hospitals and clinics absorb the surge. They cannot refuse unwell patients, cannot relocate, and must triage when capacity fills. The mandate protects their operating margin against surge cost and staff illness; they also bear the administrative cost of enforcing it on their own workforce.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__public_health_primary, healthcare_infrastructure, beneficiary,
    institutional, generational, constrained, national).

% People who complied and receive herd protection. They can move, change jobs, and opt out of risk more easily than the powerless. They benefit from others' compliance, carry some intervention risk themselves, and expect reciprocity; their exit options make them the least committed to maintaining the mandate.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__public_health_primary, vaccinated_public, beneficiary,
    organized, biographical, mobile, national).

% People who decline the required intervention for reasons of conscience, risk belief, or mistrust. They face exclusion from jobs, schooling, and services plus legal penalties, but they are organized, litigate, and can sometimes relocate or obtain exemptions. This reading treats their cost as the price of a chosen refusal rather than a harm inflicted on them.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__public_health_primary, mandate_resistant_individuals, payer,
    moderate, biographical, constrained, national).

% Work inside the institution the mandate protects, bear high exposure, and are also subject to the mandate as an employment condition. They enforce it at intake and carry its staffing consequences. Their protection and their coercion come from the same instrument.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__public_health_primary, frontline_healthcare_workers, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(public_health_mandate_authority__public_health_primary, frontline_healthcare_workers, beneficiary).

% Cannot safely take the required intervention but are still swept by the mandate's exclusions when exemption processes are narrow or slow. Their cost is imposed with no corresponding choice, and they have little capacity to litigate or change employers. They are the seat where the protection rationale and the coercion most sharply diverge.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__public_health_primary, people_with_medical_contraindications, payer,
    powerless, biographical, trapped, national).

% Workers in shift-based and in-person jobs who face exclusion with the least buffer: no savings, no remote option, no legal resources, and administrative burdens in obtaining records or exemptions. Their situation is rarely represented in either the public-health defense or the autonomy objection, and they bear the cost first.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__public_health_primary, unvaccinated_low_income_workers, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(public_health_mandate_authority__public_health_primary, unvaccinated_low_income_workers, excluded).

% Review mandates against constitutional limits, weigh public health necessity against individual rights, and can stay or void orders. They hear testimony from the other seats but pay none of the costs themselves; their decisions reset the legal environment for everyone else.
narrative_ontology:constraint_stakeholder(public_health_mandate_authority__public_health_primary, courts_constitutional_review, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(public_health_mandate_authority__public_health_primary, immunocompromised_population).
narrative_ontology:fixing_cost_class(public_health_mandate_authority__public_health_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Raises population immunity and reduces transmission of a communicable disease, solving the collective-action problem in which each person's privately rational non-participation degrades a non-excludable protective good that the most vulnerable cannot produce for themselves.
% TRANSFER_FUNCTION: Moves risk and cost: the protective burden is transferred from the vulnerable commons (immunocompromised people, hospital capacity) onto the able-bodied who must produce immunity, and exclusion transfers cost from the complying public onto those who decline. Compliance sends protection outward; the mandate sends the burden of producing it inward.
% ABSENT_VOICES: Low-income unvaccinated workers and people with medical contraindications are absent from the policy conversation: they bear exclusion but are represented neither by the public-health defense nor by the organized autonomy objection. Future patients who would need the protected hospital capacity are also absent, having no present seat.
% DISAPPEARANCE_RATIONALE: If the mandate authority vanished overnight, employment and service-access conditions, hospital staffing requirements, litigation dockets, and state emergency statutes would reorganize within months; the protective burden would shift back to voluntary compliance and private precautions, and the immunocompromised would face immediately higher exposure. The authority is a human arrangement rather than a natural fact, but many arrangements depend on it.
% FOUNDING_PROBLEM: A fast-spreading pathogen threatened to overwhelm hospital capacity and kill people who could not protect themselves through their own immune response, while the cost of protection could be deferred by those less exposed.
% FOUNDING_PROBLEM_CORROBORATION: Public health agencies and hospital-load data attest the problem persists in endemic form; courts and civil-liberties litigants attest the acute problem has passed and the authority now outlives it. Outside the benefiting agencies, no comprehensive source attests that the mandate is still necessary at its original scope, and independent epidemiologists are split - so no corroboration from outside the beneficiary set is presently unified.
narrative_ontology:disappearance_verdict(public_health_mandate_authority__public_health_primary, world_rearranges).
narrative_ontology:founding_problem_status(public_health_mandate_authority__public_health_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(public_health_mandate_authority__public_health_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(public_health_mandate_authority__public_health_primary, 'none', 1).
narrative_ontology:epsilon_provenance(public_health_mandate_authority__public_health_primary, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(public_health_mandate_authority__public_health_primary_tests).
:- end_tests(public_health_mandate_authority__public_health_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.45 because the referent is the standing mandate arrangement: the coercion is real and concentrated (exclusion from employment, schooling, and services, plus legal penalties), but it is bounded by exemption processes, litigation, and exit for most of the population, and the protection it buys is a non-excludable good the vulnerable cannot produce for themselves. Suppression is 0.58 - compliance is produced substantially by the cost of exclusion rather than persuasion, although resistance was organized and legal. Theater is 0.30 at the interval end and rising across the series: as the acute emergency closed, the protective function attenuated while the authority structure and its enforcement apparatus persisted, so a growing share of mandate activity is institutional maintenance rather than transmission control. Accessibility collapse is 0.42 because alternatives to mandates (targeted prophylaxis, ventilation, antivirals, voluntary uptake) were available; the mandate did not close off every option. Resistance is 0.62: litigation, state legislation, and organized refusal. The claimed type is tangled_rope: a genuine coordination function (externality reduction, surge protection) and an asymmetric extraction (coercion concentrated on those least able to absorb it) run through the same instrument. Claim and metrics are authored independently; where the reading's own framing would say pure coordination, the metrics record the divergence and the engine measures it.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is an obligation discharged at legal risk; from the immunocompromised seat it is an insufficient shield that never reaches zero risk; from the resistant seat it is compulsion; from the contraindicated and low-income seats it is a trap with no compliant path; from the courts' seat it is doctrine to be balanced. The same structure carries opposite signs of effective extraction depending on where a seat stands, and that divergence is exactly what the engine computes from the declared beneficiary and victim positions rather than from the claim.
 *
 * DIRECTIONALITY LOGIC:
 *   The immunocompromised population, hospital capacity, and the vaccinated public are net beneficiaries: protection flows toward them and their reduction in risk is what the mandate manufactures, so their directionality sits near the beneficiary end. Mandate-resistant individuals, contraindicated people, and low-income workers bear the transfer and face constrained or trapped exits, so their directionality sits near the target end; the contraindicated and low-income seats sit highest because they cannot buy compliance at any price. Agencies are mid-low: they administer the arrangement but also absorb litigation and political cost. Courts are analytic: neither collecting nor paying.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem's status is contested: agencies attest it persists in endemic form, while courts and litigants attest the acute phase has passed and the authority now outlives its justification. Because the status is contested rather than dead, the mismatch consumer does not flag capture or zombie persistence; but the rising theater series documents the drift independently - enforcement effort increasingly defends institutional authority rather than transmission control. The tangled_rope classification prevents two errors: reading the protective function as pure extraction (the snare mislabel) and reading the coercion as pure coordination (the rope mislabel). Fixing cost is prohibitive in consequence rather than in effort: the mandate can be rescinded cheaply, as courts did, but the cost of doing so falls on the vulnerable commons, who cannot absorb it.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Is the public-health-primary reading the correct structure of the mandate authority, or does the kernel resolve better under the bodily-autonomy or proportionality readings?',
    'Cross-reading comparison of the sibling constraints'' computed seat classifications against the legal doctrines each reading predicts, plus observed judicial outcomes across jurisdictions.',
    'If another reading fits the kernel better, this story''s moderate extractiveness and its victim set (contraindicated people and low-income workers rather than the unvaccinated) would shift toward the autonomy reading''s high extractiveness with the unvaccinated as victims.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Committer-frame under-determination: this is one reading of the public_health_mandate_authority kernel among three.').

omega_variable(
    protective_efficacy_of_mandates,
    'How much of the observed decline in severe outcomes is attributable to mandates rather than to prior infection, voluntary uptake, or viral evolution?',
    'Natural experiments across jurisdictions with and without mandates, adjusting for prior immunity, vaccine timing, and variant mix.',
    'If the marginal protective effect is small, the coordination function shrinks and the coercion borne by the resistant dominates the ledger; if large, the coercion is more nearly proportionate to the protection bought.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(protective_efficacy_of_mandates, empirical, 'Whether mandates measurably protect the vulnerable commons.').

omega_variable(
    free_rider_vs_dissenter,
    'Should the unvaccinated be counted as free-riders imposing an externality, or as dissenters bearing a protected cost?',
    'Normative adjudication, not data: it turns on whether population immunity is treated as a public good to which all owe contribution, or medical intervention as something requiring consent.',
    'Determines whether the unvaccinated appear in the victim set at all: this reading excludes them, the bodily-autonomy reading includes them, and the proportionality reading weighs them.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(free_rider_vs_dissenter, preference, 'Status of the unvaccinated: free-rider or dissenter.').

omega_variable(
    immunocompromised_dependency,
    'Do mandates actually reduce risk to the immunocompromised, or do they mainly shift risk in time and function as symbolic reassurance?',
    'Serosurveillance and outcome data for immunocompromised cohorts during and after mandate periods, compared with alternative protections (antivirals, prophylaxis, ventilation, shielding support).',
    'If mandates protect them poorly, the beneficiary declaration weakens and the arrangement moves closer to extraction justified by an invoked commons.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(immunocompromised_dependency, empirical, 'Whether the vulnerable commons is genuinely protected or symbolically invoked.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(public_health_mandate_authority__public_health_primary, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(publ_tr_t0, public_health_mandate_authority__public_health_primary, theater_ratio, 0, 0.12).
narrative_ontology:measurement(publ_tr_t5, public_health_mandate_authority__public_health_primary, theater_ratio, 5, 0.15).
narrative_ontology:measurement(publ_tr_t10, public_health_mandate_authority__public_health_primary, theater_ratio, 10, 0.18).
narrative_ontology:measurement(publ_tr_t15, public_health_mandate_authority__public_health_primary, theater_ratio, 15, 0.22).
narrative_ontology:measurement(publ_tr_t20, public_health_mandate_authority__public_health_primary, theater_ratio, 20, 0.26).
narrative_ontology:measurement(publ_tr_t24, public_health_mandate_authority__public_health_primary, theater_ratio, 24, 0.3).

% Extraction over time
narrative_ontology:measurement(publ_be_t0, public_health_mandate_authority__public_health_primary, base_extractiveness, 0, 0.28).
narrative_ontology:measurement(publ_be_t5, public_health_mandate_authority__public_health_primary, base_extractiveness, 5, 0.45).
narrative_ontology:measurement(publ_be_t10, public_health_mandate_authority__public_health_primary, base_extractiveness, 10, 0.55).
narrative_ontology:measurement(publ_be_t15, public_health_mandate_authority__public_health_primary, base_extractiveness, 15, 0.52).
narrative_ontology:measurement(publ_be_t20, public_health_mandate_authority__public_health_primary, base_extractiveness, 20, 0.47).
narrative_ontology:measurement(publ_be_t24, public_health_mandate_authority__public_health_primary, base_extractiveness, 24, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(publ_su_t0, public_health_mandate_authority__public_health_primary, suppression_requirement, 0, 0.38).
narrative_ontology:measurement(publ_su_t5, public_health_mandate_authority__public_health_primary, suppression_requirement, 5, 0.6).
narrative_ontology:measurement(publ_su_t10, public_health_mandate_authority__public_health_primary, suppression_requirement, 10, 0.7).
narrative_ontology:measurement(publ_su_t15, public_health_mandate_authority__public_health_primary, suppression_requirement, 15, 0.62).
narrative_ontology:measurement(publ_su_t20, public_health_mandate_authority__public_health_primary, suppression_requirement, 20, 0.5).
narrative_ontology:measurement(publ_su_t24, public_health_mandate_authority__public_health_primary, suppression_requirement, 24, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(public_health_mandate_authority__public_health_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(public_health_mandate_authority__public_health_primary, public_health_mandate_authority__bodily_autonomy_primary).
narrative_ontology:affects_constraint(public_health_mandate_authority__public_health_primary, public_health_mandate_authority__proportionality_reading).

% DUAL FORMULATION NOTE:
% The three stories are readings of one kernel, not components of one mechanism: they share the referent (the standing mandate arrangement) but instantiate different constraints with different extractiveness, victim sets, and beneficiaries. They are linked for contamination analysis because a legitimacy shift in one propagates to the others - a court ruling that strengthens public-health authority weakens the autonomy reading's legal footing, and vice versa.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
