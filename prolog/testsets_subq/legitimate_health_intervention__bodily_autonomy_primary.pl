% ============================================================================
% CONSTRAINT STORY: legitimate_health_intervention__bodily_autonomy_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimate_health_intervention__bodily_autonomy_primary, []).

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
 *   constraint_id: legitimate_health_intervention__bodily_autonomy_primary
 *   human_readable: Coercive Public Health Mandate and Compulsory Treatment Authority
 *   domain: public_health/medical_ethics/constitutional_law
 *
 * SUMMARY:
 *   The standing arrangement under contest is the state's authority to impose
 *   medical interventions without individual consent: vaccination
 *   requirements conditioned on school entry, employment, or healthcare
 *   access; compulsory testing, isolation, and treatment; and emergency
 *   health powers exercised during outbreaks. This constraint is the
 *   bodily_autonomy_primary reading of the legitimate_health_intervention
 *   kernel: on this reading, legitimacy requires informed consent, and state
 *   coercion violates bodily integrity regardless of the public benefit it
 *   produces. Per the epsilon-referent rule, extractiveness is authored for
 *   the coercive arrangement itself as this reading sees it, not for the
 *   consent-respecting alternative the reading would put in place. The
 *   sibling readings (public_health_primary, proportionality_reading) assess
 *   the same referent from different premises and are separate linked
 *   constraints; this story does not describe their contest.
 *
 * KEY AGENTS:
 *   - state_public_health_authority: administers and enforces the mandates (institutional/arbitrage) â agenda setter
 *   - mandate_coerced_individuals: subject to vaccination, testing, isolation, and treatment; bears bodily risk without consent (powerless/constrained) â payer
 *   - healthcare_workers: subject to employment-conditioned mandates; bears risk and loses livelihood on refusal (moderate/trapped) â payer
 *   - parents_of_minor_children: consent by proxy for children under school-entry mandates (powerless/constrained) â payer
 *   - immunocompromised_patients: depend on population-level protection they cannot produce for themselves (powerless/constrained) â beneficiary
 *   - pharmaceutical_manufacturers: capture demand and liability shields from mandate-driven uptake (powerful/mobile) â beneficiary
 *   - constitutional_courts: adjudicate the boundary between police power and bodily integrity (institutional/analytical) â observer
 *   - conscientious_objectors: hold reasons of conscience or contraindication that the regime treats as exemptions to be narrowed (powerless/constrained) â excluded
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimate_health_intervention__bodily_autonomy_primary, 0.66).
domain_priors:suppression_score(legitimate_health_intervention__bodily_autonomy_primary, 0.72).
domain_priors:theater_ratio(legitimate_health_intervention__bodily_autonomy_primary, 0.33).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimate_health_intervention__bodily_autonomy_primary, extractiveness, 0.66).
narrative_ontology:constraint_metric(legitimate_health_intervention__bodily_autonomy_primary, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(legitimate_health_intervention__bodily_autonomy_primary, theater_ratio, 0.33).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimate_health_intervention__bodily_autonomy_primary, accessibility_collapse, 0.48).
narrative_ontology:constraint_metric(legitimate_health_intervention__bodily_autonomy_primary, resistance, 0.52).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimate_health_intervention__bodily_autonomy_primary, tangled_rope).
narrative_ontology:human_readable(legitimate_health_intervention__bodily_autonomy_primary, "Coercive Public Health Mandate and Compulsory Treatment Authority").
narrative_ontology:topic_domain(legitimate_health_intervention__bodily_autonomy_primary, "public_health/medical_ethics/constitutional_law").

domain_priors:requires_active_enforcement(legitimate_health_intervention__bodily_autonomy_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimate_health_intervention__bodily_autonomy_primary, '8634628f-9819-4915-a400-6d994730c5b7').
narrative_ontology:cs_kernel_codification('8634628f-9819-4915-a400-6d994730c5b7', distributed).
narrative_ontology:cs_authority_grounding('8634628f-9819-4915-a400-6d994730c5b7', extraction).
narrative_ontology:cs_interpretation_layer_present('8634628f-9819-4915-a400-6d994730c5b7').
narrative_ontology:cs_reading_relation('8634628f-9819-4915-a400-6d994730c5b7', legitimate_health_intervention__public_health_primary, forecloses).
narrative_ontology:cs_reading_relation('8634628f-9819-4915-a400-6d994730c5b7', legitimate_health_intervention__proportionality_reading, influences).
narrative_ontology:cs_axiom('8634628f-9819-4915-a400-6d994730c5b7', foundational, informed_consent_necessary_for_legitimate_intervention).
narrative_ontology:cs_axiom_status(informed_consent_necessary_for_legitimate_intervention, holdable).
narrative_ontology:cs_axiom_grounding('8634628f-9819-4915-a400-6d994730c5b7', informed_consent_necessary_for_legitimate_intervention, deontological).
narrative_ontology:cs_axiom('8634628f-9819-4915-a400-6d994730c5b7', foundational, bodily_integrity_not_tradeable_against_population_benefit).
narrative_ontology:cs_axiom_status(bodily_integrity_not_tradeable_against_population_benefit, holdable).
narrative_ontology:cs_axiom_grounding('8634628f-9819-4915-a400-6d994730c5b7', bodily_integrity_not_tradeable_against_population_benefit, deontological).
narrative_ontology:cs_reference_frame('8634628f-9819-4915-a400-6d994730c5b7', informed_consent_bodily_integrity_frame).
narrative_ontology:cs_drift_state('8634628f-9819-4915-a400-6d994730c5b7', contemporary_mandate_expansion, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8634628f-9819-4915-a400-6d994730c5b7', '').
narrative_ontology:cs_kernel_id(legitimate_health_intervention__bodily_autonomy_primary, legitimate_health_intervention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimate_health_intervention__bodily_autonomy_primary, immunocompromised_patients).
narrative_ontology:constraint_beneficiary(legitimate_health_intervention__bodily_autonomy_primary, pharmaceutical_manufacturers).
narrative_ontology:constraint_victim(legitimate_health_intervention__bodily_autonomy_primary, mandate_coerced_individuals).
narrative_ontology:constraint_victim(legitimate_health_intervention__bodily_autonomy_primary, healthcare_workers).
narrative_ontology:constraint_victim(legitimate_health_intervention__bodily_autonomy_primary, parents_of_minor_children).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets and enforces the conditions under which medical interventions are required: school-entry and employment vaccination requirements, isolation and testing orders, compulsory treatment in defined circumstances, and emergency health powers. It writes the exemptions it grants, staffs the adjudication of appeals, and speaks for the population benefit in constitutional litigation. Nothing in the arrangement binds it the way it binds the individuals it governs; it can change the rule it administers.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__bodily_autonomy_primary, state_public_health_authority, agenda_setter,
    institutional, generational, arbitrage, national).

% Must accept vaccination, testing, isolation, or treatment to keep a job, a school placement, a medical appointment, or ordinary access to public spaces. Refusal is formally available but priced: loss of employment, exclusion from schooling, restricted movement, or denied care. They bear the medical risk of the intervention without having consented to it, and their objection is heard in an appeals process administered by the same authority.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__bodily_autonomy_primary, mandate_coerced_individuals, payer,
    powerless, biographical, constrained, national).

% Face vaccination and treatment conditions attached to licensure and employment, with termination or loss of clinical privileges on refusal. Their professional identity, training investment, and credentialing make exit from the regime costlier than for most workers, and their bargaining power is bounded because the requirement is sustained by employers and regulators rather than by customers.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__bodily_autonomy_primary, healthcare_workers, payer,
    moderate, biographical, trapped, national).

% Must exercise consent by proxy for children subject to school-entry mandates, where the child cannot consent and the parent's refusal risks the child's exclusion from schooling. They carry the decision burden for a third party's bodily risk, and their conscientious or medical reasons pass through exemption machinery that can be narrowed administratively.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__bodily_autonomy_primary, parents_of_minor_children, payer,
    powerless, biographical, constrained, national).

% Depend on population-level immunity and on others being kept out of circulation while infectious, because their own protection from vaccination is limited or medically unavailable. The mandate regime serves them directly, yet they have little voice in setting it and would bear its failure more heavily than any other seat.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__bodily_autonomy_primary, immunocompromised_patients, beneficiary,
    powerless, biographical, constrained, national).

% Supply the products that mandates make compulsory and capture the demand guaranteed by them, while statutory liability shields limit exposure for adverse outcomes. They do not administer the mandates, but the mandates secure their market, and they operate across jurisdictions with the option to exit any one of them.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__bodily_autonomy_primary, pharmaceutical_manufacturers, beneficiary,
    powerful, biographical, mobile, global).

% Adjudicate whether the police power to protect health justifies unconsented intervention against the constitutional interest in bodily integrity. They set the doctrinal boundary the authority operates within, take testimony from the other seats, and can narrow or expand the arrangement without administering it.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__bodily_autonomy_primary, constitutional_courts, observer,
    institutional, generational, analytical, national).

% Hold religious, ethical, or medical-contraindication reasons against the mandated intervention. They are structurally outside the conversation that sets the mandate: exemption categories are defined by the same authority, narrowed after each challenge, and objection is generally admissible only as an application for exemption, never as a veto. They would contest the coercion if seated where the rules are made.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__bodily_autonomy_primary, conscientious_objectors, excluded,
    powerless, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimate_health_intervention__bodily_autonomy_primary, state_public_health_authority).
narrative_ontology:fixing_cost_class(legitimate_health_intervention__bodily_autonomy_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates protection against communicable-disease externalities: one's infection risk depends on others' behavior, those who cannot be vaccinated (immunocompromised patients, infants) depend on collective coverage, and outbreak response requires simultaneous compliance that no bilateral arrangement can produce.
% TRANSFER_FUNCTION: Moves bodily compliance, health risk, and labor availability from coerced individuals, parents, and clinicians to the state apparatus and protected beneficiaries, with vaccine revenue flowing to manufacturers; what is transferred is the authority to decide what happens to a person's body and the risk that decision imposes.
% ABSENT_VOICES: Those whose consent this reading treats as necessary are not seated where mandates are made: conscientious objectors, patients with contraindications, prisoners and others subject to compulsory treatment, and children under school-entry mandates whose consent is supplied by proxy. They appear at most as exemption applicants or litigation witnesses, never as rule-setters.
% DISAPPEARANCE_RATIONALE: The state contends that removing coercive authority would collapse coverage and outbreak control and that the world would rearrange around renewed preventable disease; the autonomy-primary reading contends that voluntary uptake, treatment, surveillance, targeted protection, and liability regimes would absorb most of the function, so mainly the coercive apparatus would disappear. Both agree the administrative machinery would vanish; they dispute whether the protective outcome would.
% FOUNDING_PROBLEM: Epidemic disease in dense populations: when individual uptake is insufficient and infections spill onto those who cannot protect themselves, the state claimed authority to compel measures rather than rely on persuasion.
% FOUNDING_PROBLEM_CORROBORATION: Epidemiologists and public health historians outside the benefiting parties attest the historical disease burden was real and that coverage falls when mandates are removed in comparative studies. Constitutional scholars and autonomy-primary advocates outside the state apparatus attest that treatment, surveillance, and voluntary uptake now carry most of the protection and that coercion persists for institutional reasons. The state authority and manufacturers are self-interested parties and are not counted as corroboration of their own genealogy.
narrative_ontology:disappearance_verdict(legitimate_health_intervention__bodily_autonomy_primary, contested).
narrative_ontology:founding_problem_status(legitimate_health_intervention__bodily_autonomy_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimate_health_intervention__bodily_autonomy_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimate_health_intervention__bodily_autonomy_primary, 'none', 1).
narrative_ontology:epsilon_provenance(legitimate_health_intervention__bodily_autonomy_primary, 0.66, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimate_health_intervention__bodily_autonomy_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimate_health_intervention__bodily_autonomy_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimate_health_intervention__bodily_autonomy_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. Claimed type is tangled_rope: the arrangement performs a genuine coordination function (infectious-disease externalities are real, and those who cannot be protected depend on collective coverage) while simultaneously extracting from identifiable parties (unconsented bodily risk, livelihood-conditioned compliance), and it persists only through active enforcement. Extractiveness 0.66: substantial but not total, since most interventions are administered through ordinary employment and access leverage rather than physical compulsion. Suppression 0.72: refusal routes are narrowed by exemption machinery and administrative discretion. Theater 0.33: a real share of enforcement activity is procedural ritual (waiver processing, emergency declarations renewed after the emergency rationale weakened) alongside functioning coercion. Accessibility collapse 0.48 and resistance 0.52: refusal stays formally possible at a price, and litigation plus refusal movements are active, so neither alternatives nor opposition are fully collapsed. Temporal data run on a single shared grid at 0, 5, 10, 15, 20, 25, 30 for all three metrics; suppression_requirement is tracked because the interval records enforcement-capacity growth (mandates extended across employment and school sectors and applied during emergent outbreaks), not a static enforcement picture.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently from the same data. From the state and beneficiary seats the arrangement is protective coordination: a real externality problem solved by a rule most people comply with. From the coerced seats the identical structure is unconsented imposition, with the benefit accruing to third parties and the cost landing on those who did not choose it. Immunocompromised patients experience the mandate as protection with no alternative; manufacturers experience it as guaranteed market access with no exposure. The engine derives these per-seat types from power, exit, and beneficiary/victim position; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The state public health authority sits near the beneficiary end: it sets the rule, can change it, and collects compliance. Mandate-coerced individuals sit near the target end: they pay the intervention and the risk with constrained exit. Healthcare workers are nearer the target end than their moderate power would suggest because licensure and training make exit costly (trapped). Parents of minor children are targets burdened with third-party consent. Immunocompromised patients sit between: beneficiaries of the mandate with constrained exit and no power over it. Manufacturers sit at the beneficiary end with mobile exit. Conscientious objectors are excluded rather than coordinated: their objection enters only as a petition. No directionality overrides are authored because the beneficiary/victim declarations plus exit options already produce these positions.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandatrophy question is whether the mandate's coercion still serves the founding disease-control problem or persists past its function on institutional inertia. The coordination half is real, so the arrangement is not a pure snare; the extraction half is real, so it is not a pure rope. The R5 status is contested: the state attests the problem is live, while critics outside the benefiting parties attest that treatment, surveillance, voluntary uptake, and targeted protection have absorbed much of it. If the problem were dead while the arrangement persisted and the world would rearrange without it, the mismatch would flag a zombie/capture structure; here the verdict is contested because the parties genuinely dispute whether the world would rearrange. The kernel readings differ precisely on where that line falls.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_indeterminacy,
    'Which reading of the legitimate_health_intervention kernel correctly characterizes the standing arrangement: bodily_autonomy_primary (this reading), public_health_primary, or proportionality_reading?',
    'Comparative evidence across the kernel family: whether morbidity reduction can be separated from coercion, and whether consent-preserving regimes achieve comparable protection. The sibling constraints record the same referent under the other readings.',
    'Under public_health_primary the coerced individuals leave the victim set and epsilon falls toward the coordination floor; under proportionality epsilon is intermediate and the victim set is conditional on disease severity. This story''s epsilon of 0.66 is indexed to the autonomy-primary reading of the shared referent, not to the kernel as such.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_indeterminacy, conceptual, 'This constraint is one reading of a contested kernel; sibling readings would classify the same referent differently.').

omega_variable(
    marginal_mandate_benefit,
    'How much population-level morbidity and mortality reduction is attributable to the coercive component of the mandate, over and above voluntary uptake, targeted protection, and treatment?',
    'Natural experiments from jurisdictions that removed or added mandates, with coverage and outcome data; quasi-experimental studies of exemption rates against outbreak incidence.',
    'If the marginal benefit is large, the coordination half of the tangled_rope claim is strong and the extraction is partly the price of a real public good. If it is small, the coercion is mostly extraction riding on a coordination function that voluntary measures sustain, and the arrangement moves toward snare.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginal_mandate_benefit, empirical, 'Whether the coercive component produces the benefit the authority claims for it.').

omega_variable(
    consent_under_structural_leverage,
    'Is consent meaningful when the alternative to accepting an intervention is losing employment, schooling, or healthcare access?',
    'Normative analysis of duress doctrine and baseline entitlements: whether the conditioned good is a necessity the state owes or an optional benefit it may condition. Comparative legal analysis of how duress is treated in other contracting contexts.',
    'If consent under leverage is counted as consent, the victim set shrinks and the arrangement reads as a consensual coordination regime. If it is not, every access-conditioned mandate is unconsented intervention and suppression scores rise further.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_under_structural_leverage, conceptual, 'Whether acceptance under employment or access leverage is consent.').

omega_variable(
    access_conditioning_as_coercion,
    'Is conditioning a public good (schooling, employment, medical care) on medical intervention state coercion, or a permissible condition of participation?',
    'Constitutional and philosophical analysis of the coercion/condition distinction, tested against the baseline: what individuals would have absent the state''s provision of the conditioned good.',
    'If mere conditions, the state''s directionality drops toward the beneficiary end and extractiveness falls. If coercion, the state is the extractor and the moderate-to-high epsilon of this reading is warranted. The sibling readings locate this boundary differently.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(access_conditioning_as_coercion, preference, 'Whether access-conditioning is coercion or a condition of participation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimate_health_intervention__bodily_autonomy_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimate_health_intervention__bodily_autonomy_primary, theater_ratio, 0, 0.1).
narrative_ontology:measurement(legi_tr_t5, legitimate_health_intervention__bodily_autonomy_primary, theater_ratio, 5, 0.14).
narrative_ontology:measurement(legi_tr_t10, legitimate_health_intervention__bodily_autonomy_primary, theater_ratio, 10, 0.18).
narrative_ontology:measurement(legi_tr_t15, legitimate_health_intervention__bodily_autonomy_primary, theater_ratio, 15, 0.22).
narrative_ontology:measurement(legi_tr_t20, legitimate_health_intervention__bodily_autonomy_primary, theater_ratio, 20, 0.26).
narrative_ontology:measurement(legi_tr_t25, legitimate_health_intervention__bodily_autonomy_primary, theater_ratio, 25, 0.3).
narrative_ontology:measurement(legi_tr_t30, legitimate_health_intervention__bodily_autonomy_primary, theater_ratio, 30, 0.33).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimate_health_intervention__bodily_autonomy_primary, base_extractiveness, 0, 0.46).
narrative_ontology:measurement(legi_be_t5, legitimate_health_intervention__bodily_autonomy_primary, base_extractiveness, 5, 0.51).
narrative_ontology:measurement(legi_be_t10, legitimate_health_intervention__bodily_autonomy_primary, base_extractiveness, 10, 0.56).
narrative_ontology:measurement(legi_be_t15, legitimate_health_intervention__bodily_autonomy_primary, base_extractiveness, 15, 0.6).
narrative_ontology:measurement(legi_be_t20, legitimate_health_intervention__bodily_autonomy_primary, base_extractiveness, 20, 0.63).
narrative_ontology:measurement(legi_be_t25, legitimate_health_intervention__bodily_autonomy_primary, base_extractiveness, 25, 0.65).
narrative_ontology:measurement(legi_be_t30, legitimate_health_intervention__bodily_autonomy_primary, base_extractiveness, 30, 0.66).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t0, legitimate_health_intervention__bodily_autonomy_primary, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(legi_su_t5, legitimate_health_intervention__bodily_autonomy_primary, suppression_requirement, 5, 0.55).
narrative_ontology:measurement(legi_su_t10, legitimate_health_intervention__bodily_autonomy_primary, suppression_requirement, 10, 0.6).
narrative_ontology:measurement(legi_su_t15, legitimate_health_intervention__bodily_autonomy_primary, suppression_requirement, 15, 0.64).
narrative_ontology:measurement(legi_su_t20, legitimate_health_intervention__bodily_autonomy_primary, suppression_requirement, 20, 0.67).
narrative_ontology:measurement(legi_su_t25, legitimate_health_intervention__bodily_autonomy_primary, suppression_requirement, 25, 0.7).
narrative_ontology:measurement(legi_su_t30, legitimate_health_intervention__bodily_autonomy_primary, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimate_health_intervention__bodily_autonomy_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(legitimate_health_intervention__bodily_autonomy_primary, legitimate_health_intervention__public_health_primary).
narrative_ontology:affects_constraint(legitimate_health_intervention__bodily_autonomy_primary, legitimate_health_intervention__proportionality_reading).

% DUAL FORMULATION NOTE:
% The label 'legitimate health intervention' covers structurally distinct claims: whether legitimacy requires consent (this reading), whether it derives from population benefit (public_health_primary), or whether it requires proportionality (proportionality_reading). Each reading has its own epsilon over the same referent, so they are separate constraints linked as a family rather than one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
