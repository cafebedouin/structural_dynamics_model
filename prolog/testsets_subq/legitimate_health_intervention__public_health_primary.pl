% ============================================================================
% CONSTRAINT STORY: legitimate_health_intervention__public_health_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-27
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_legitimate_health_intervention__public_health_primary, []).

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
 *   constraint_id: legitimate_health_intervention__public_health_primary
 *   human_readable: Compulsory Population-Health Intervention Authority
 *   domain: public_health/medical_ethics/constitutional_law
 *
 * SUMMARY:
 *   This constraint is the public_health_primary reading of the kernel
 *   legitimate_health_intervention. The standing arrangement under contest is
 *   the authority of health agencies to compel medical interventions and to
 *   restrict access for those who decline, justified by measured population
 *   morbidity and mortality. From this reading's seat, legitimacy is an
 *   outcome question: an intervention is warranted when it demonstrably
 *   reduces death and disease at the population level, and an individual's
 *   refusal is not a private preference but an externality imposed on people
 *   who cannot protect themselves. The story authors the arrangement's
 *   operation, not the reading's advocacy: extraction is substantial because
 *   compliance is enforced through employment termination, exclusion from
 *   schooling and services, and professional licensing; coordination is real
 *   because immunocompromised people genuinely depend on others' immunity.
 *   Per the epsilon-invariance principle this is one reading of the kernel,
 *   not the kernel itself: sibling readings bodily_autonomy_primary and
 *   proportionality_reading are separate constraints with different
 *   extractiveness and different beneficiary/victim structures, linked
 *   through the network section.
 *
 * KEY AGENTS:
 *   - - public_health_agencies: Primary administrator (institutional/constrained) â sets the intervention schedule, defines exemptions, defends measures in court, and accrues authority and budget from the regime.
 *   - - constitutional_courts: Analytical observer (institutional/analytical) â adjudicates the boundary between police power and individual liberty without collecting or paying.
 *   - - vaccine_manufacturers: Secondary beneficiary (powerful/mobile) â receives guaranteed demand and statutory liability protection.
 *   - - immunocompromised_people: Primary beneficiary (powerless/constrained) â depend on others' immunity for protection they cannot generate themselves.
 *   - - general_public: Mass beneficiary (organized/mobile) â receives reduced transmission risk and shares the intervention's residual risks.
 *   - - unvaccinated_individuals: Primary target (moderate/constrained) â bear exclusion from employment, schooling, and services as the price of refusal.
 *   - - healthcare_workers: Dual-positioned target (moderate/constrained) â protected by infection control while facing license-linked mandates.
 *   - - adverse_event_claimants: Secondary target (powerless/trapped) â complied, were injured, and face a causation standard built on population-benefit reasoning.
 *   - - previously_infected_people: Excluded voice (moderate/constrained) â carry natural immunity but were largely outside exemption criteria.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(legitimate_health_intervention__public_health_primary, 0.68).
domain_priors:suppression_score(legitimate_health_intervention__public_health_primary, 0.6).
domain_priors:theater_ratio(legitimate_health_intervention__public_health_primary, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(legitimate_health_intervention__public_health_primary, extractiveness, 0.68).
narrative_ontology:constraint_metric(legitimate_health_intervention__public_health_primary, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(legitimate_health_intervention__public_health_primary, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(legitimate_health_intervention__public_health_primary, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(legitimate_health_intervention__public_health_primary, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(legitimate_health_intervention__public_health_primary, tangled_rope).
narrative_ontology:human_readable(legitimate_health_intervention__public_health_primary, "Compulsory Population-Health Intervention Authority").
narrative_ontology:topic_domain(legitimate_health_intervention__public_health_primary, "public_health/medical_ethics/constitutional_law").

domain_priors:requires_active_enforcement(legitimate_health_intervention__public_health_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(legitimate_health_intervention__public_health_primary, 'ea6a93c1-2e27-4bf3-9ebb-9139e70889e9').
narrative_ontology:cs_kernel_codification('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', formalized).
narrative_ontology:cs_authority_grounding('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', expertise).
narrative_ontology:cs_interpretation_layer_present('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9').
narrative_ontology:cs_reading_relation('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', legitimate_health_intervention__bodily_autonomy_primary, forecloses).
narrative_ontology:cs_reading_relation('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', legitimate_health_intervention__proportionality_reading, influences).
narrative_ontology:cs_axiom('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', foundational, population_outcome_grounds_legitimacy).
narrative_ontology:cs_axiom_status(population_outcome_grounds_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', population_outcome_grounds_legitimacy, empirically_contingent).
narrative_ontology:cs_axiom('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', foundational, refusal_is_externality_imposition).
narrative_ontology:cs_axiom_status(refusal_is_externality_imposition, holdable).
narrative_ontology:cs_axiom_grounding('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', refusal_is_externality_imposition, empirically_contingent).
narrative_ontology:cs_axiom('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', secondary, vaccination_blocks_transmission).
narrative_ontology:cs_axiom_status(vaccination_blocks_transmission, overridden).
narrative_ontology:cs_axiom_grounding('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', vaccination_blocks_transmission, empirically_contingent).
narrative_ontology:cs_reference_frame('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', population_outcome_legitimacy).
narrative_ontology:cs_drift_state('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', post_emergency_evidence_review, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('ea6a93c1-2e27-4bf3-9ebb-9139e70889e9', '').
narrative_ontology:cs_kernel_id(legitimate_health_intervention__public_health_primary, legitimate_health_intervention).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(legitimate_health_intervention__public_health_primary, immunocompromised_people).
narrative_ontology:constraint_beneficiary(legitimate_health_intervention__public_health_primary, general_public).
narrative_ontology:constraint_beneficiary(legitimate_health_intervention__public_health_primary, vaccine_manufacturers).
narrative_ontology:constraint_victim(legitimate_health_intervention__public_health_primary, unvaccinated_individuals).
narrative_ontology:constraint_victim(legitimate_health_intervention__public_health_primary, healthcare_workers).
narrative_ontology:constraint_victim(legitimate_health_intervention__public_health_primary, adverse_event_claimants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(legitimate_health_intervention__public_health_primary, healthcare_workers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Surveillance bodies and health ministries that declare emergencies, set the intervention schedule, define who counts as exempt, and defend the measures in court. They read population data continuously and justify each measure by projected cases and deaths averted. Their authority, budgets, and standing expand when mandates survive challenge, and they cannot easily abandon the regime without conceding that earlier compulsion was unjustified.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__public_health_primary, public_health_agencies, agenda_setter,
    institutional, generational, constrained, national).

% Hear challenges to mandates and choose between deferential police-power doctrine and a demanding major-questions standard. They neither collect from nor pay into the arrangement, but their doctrinal choices determine how much coercion agencies may administer. Their exit is analytical: they can reframe the doctrine without leaving their seats.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__public_health_primary, constitutional_courts, observer,
    institutional, generational, analytical, national).

% Produce the countermeasures for which mandates guarantee demand, shielded from most tort liability by statutory immunity. They collect public revenue and bear little of the downside when a product causes harm; their market position strengthens as mandates widen the pool of required buyers.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__public_health_primary, vaccine_manufacturers, beneficiary,
    powerful, generational, mobile, global).

% Depend on other people's immunity to avoid exposures their bodies cannot resist. A failed immune response means the population effect is their main protection, and they cannot compel compliance themselves; they also bear prolonged isolation when others refuse. What flows to them is protection they cannot produce alone.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__public_health_primary, immunocompromised_people, beneficiary,
    powerless, biographical, constrained, national).

% Receive reduced transmission risk and shared disease-control infrastructure without administering it. Most comply and some carry the intervention's small risks; their political support sustains or withdraws the agency's authority.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__public_health_primary, general_public, beneficiary,
    organized, biographical, mobile, national).

% Decline or delay the intervention and carry the consequence: exclusion from employment, schooling, and in some settings healthcare access. They argue that waning immunity among the vaccinated undercuts the claim that their refusal uniquely endangers others, and that they bear the burden alone. Their exit is compliance or exclusion; some leave professions they trained years for.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__public_health_primary, unvaccinated_individuals, payer,
    moderate, biographical, constrained, national).

% Work at high exposure and face mandates from employers and licensing bodies simultaneously. They gain a protected workplace from the arrangement and lose license and livelihood if they refuse it; their professional credentials make exit costlier than for most workers.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__public_health_primary, healthcare_workers, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(legitimate_health_intervention__public_health_primary, healthcare_workers, beneficiary).

% Complied, then suffered claimed injuries, and now face a compensation process whose causation standard requires them to prove an individual link against a population-benefit frame that treats their injury as statistical residue. They cannot exit the process without abandoning compensation, and the justification offered for the arrangement is collective rather than individual.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__public_health_primary, adverse_event_claimants, payer,
    powerless, biographical, trapped, national).

% Carry immunity from prior infection but were largely outside the exemption criteria. They would argue that the mandate's target set was not drawn from transmission evidence, and they have no seat in the advisory or exemption conversations; their exit from the mandate is compliance or exclusion, not recognition.
narrative_ontology:constraint_stakeholder(legitimate_health_intervention__public_health_primary, previously_infected_people, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(legitimate_health_intervention__public_health_primary, public_health_agencies).
narrative_ontology:fixing_cost_class(legitimate_health_intervention__public_health_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains population immunity, surveillance, and countermeasure distribution so that people who cannot mount an immune response are protected by the immunity of others, and so that intervention intensity can be matched to measured disease burden instead of to individual preference.
% TRANSFER_FUNCTION: Moves bodily decision authority from individuals to health agencies; moves labor-market and educational access from those who refuse to those who comply; moves public funds to manufacturers; and shifts disease risk from the immunocompromised to the general population.
% ABSENT_VOICES: Previously infected people with natural immunity, dissenting members of advisory committees, and adverse-event claimants are outside the exemption and compensation conversations. They would argue that transmission among the vaccinated undercuts the externality premise and that the causation standard inverts the burden of proof; their absence is what makes the intervention's justification look unanimous.
% DISAPPEARANCE_RATIONALE: If the mandate regime vanished overnight, employment and access exclusions would lift immediately, agencies would lose the legal authority on which their budgets and programs rest, manufacturers would lose guaranteed demand, and immunocompromised people would face a changed risk environment. Voluntary vaccination, testing, and isolation would continue, but the enforcement structure and its beneficiaries would reorganize.
% FOUNDING_PROBLEM: Infectious disease transmits from people who decline countermeasures to people who cannot be protected by their own immune response; without collective action on uptake, preventable death and disability fall on the most vulnerable.
% FOUNDING_PROBLEM_CORROBORATION: Public health agencies and WHO attest that the problem remains live for ongoing pathogens. Independent evidence from outside the benefiting institutions attests that the marginal effect of coercion is smaller than claimed and that the externality is not one-directional: systematic reviews of mandate effects, transmission studies showing comparable infectiousness across immunity status, and courts that have struck mandates. No single attestation settles the status; that is why it is contested.
narrative_ontology:disappearance_verdict(legitimate_health_intervention__public_health_primary, world_rearranges).
narrative_ontology:founding_problem_status(legitimate_health_intervention__public_health_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(legitimate_health_intervention__public_health_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(legitimate_health_intervention__public_health_primary, 'none', 1).
narrative_ontology:epsilon_provenance(legitimate_health_intervention__public_health_primary, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(legitimate_health_intervention__public_health_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(legitimate_health_intervention__public_health_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(legitimate_health_intervention__public_health_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.68 at the end of the interval: the arrangement transfers bodily decision authority and labor-market access, not merely the cost of a medical product. Suppression 0.60: exclusion is administered rather than physically forced, so coercion runs through employers, schools, and licensing bodies. Theater 0.32: the surveillance and advisory machinery is functional, but a growing share of activity defends the mandate's form rather than improving outcomes. Accessibility collapse 0.45: legal challenge, exemptions, and voluntary alternatives remain available but costly. Resistance 0.62: sustained refusal, litigation, and political reversal. The temporal series is authored on one shared grid (t = 0, 5, 10, 15, 20, 25, 30) so every metric has a value at every examined point; extractiveness and suppression rise through the emergency period and only partly recede afterward, and the final measurements equal the base values.
 *
 * PERSPECTIVAL GAP:
 *   From the agency's seat the regime is coordination: a shared infrastructure producing measurable survival gains that no individual can provide alone. From the unvaccinated seat the same structure is extraction: a condition of employment and social participation imposed for a benefit that others already capture and that wanes among the compliant. From the immunocompromised seat it is protection that is simultaneously insufficient. From the manufacturer's seat it is guaranteed demand with limited liability. The engine computes these per-seat differences from power, exit, and beneficiary/victim position; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Immunocompromised people, the general public, and manufacturers sit toward the beneficiary end: the constraint subsidizes them with protection, risk reduction, and revenue respectively. Unvaccinated individuals, healthcare workers, and adverse-event claimants sit toward the target end: they carry the exclusion, the license risk, and the causation burden. Agencies are administrators rather than declared beneficiaries, so their extraction relationship is not fixed by the beneficiary/victim declarations; courts are analytical with no extraction relationship at all. No overrides are declared because the beneficiary/victim declarations already differentiate the seats that the derivation can distinguish.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, epidemic infectious disease killing people who cannot protect themselves, is real and has not disappeared, so this is not a simple case of a dead mandate. The mandatrophic question is narrower: does the enforcement apparatus that grew around the problem still serve it? The coercion machinery persists past the acute emergency, and its beneficiaries include institutions whose authority and revenue are tied to its continuation. Classifying the constraint as tangled rope rather than pure snare keeps the genuine coordination visible; classifying it as tangled rope rather than pure rope keeps the extraction visible. The mismatch consumer reads the (contested x world_rearranges) pair: no capture flag is asserted, because the founding problem is disputed rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Which reading of legitimate_health_intervention governs: population-outcome legitimacy, consent-based legitimacy, or proportional balancing?',
    'Cross-reading comparison across the constraint family: each reading authors its own extractiveness and beneficiary/victim structure over the same standing arrangement, and the comparison shows how much of the classification is reading-dependent.',
    'If the public-health reading is not the operative one, this constraint''s extractiveness, victim set, and type shift toward the bodily-autonomy or proportionality story; the kernel''s classification is then a distribution over readings rather than a single value.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This constraint is one reading (public_health_primary) of kernel legitimate_health_intervention; siblings bodily_autonomy_primary and proportionality_reading locate legitimacy elsewhere.').

omega_variable(
    marginal_coercive_yield,
    'How much additional uptake and disease reduction does coercion produce beyond voluntary measures, information, and access?',
    'Natural experiments across jurisdictions with and without mandates, corrected for confounding; systematic review of mandate studies.',
    'If the marginal yield is small, the coordination justification for the extraction shrinks and the constraint moves toward the snare side; if large, the tangled-rope reading is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(marginal_coercive_yield, empirical, 'Whether the enforcement component earns its extraction.').

omega_variable(
    transmission_asymmetry,
    'Is the unvaccinated individual a dominant transmission vector compared with vaccinated individuals, as the externality premise requires?',
    'Contact-tracing and household-transmission studies comparing infectiousness by immunity status and time since exposure.',
    'If transmission is comparable across immunity status, the victim-set placement of unvaccinated people as disease vectors is empirically weak and the externality justification for exclusion loses its foundation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transmission_asymmetry, empirical, 'Whether refusal uniquely imposes risk on others.').

omega_variable(
    adverse_event_attribution,
    'What share of claimed injuries following mandated interventions are causally attributable to the intervention rather than to background incidence or the disease itself?',
    'Pharmacovigilance signal evaluation, controlled studies, and comparison of compensation adjudication standards with epidemiological base rates.',
    'High attribution would move adverse_event_claimants from statistical residue to recognized victims and would raise the measured extraction of the arrangement; low attribution would support the population-benefit frame that dismisses them.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(adverse_event_attribution, empirical, 'Whether the claimants are victims of the intervention or of the disease.').

omega_variable(
    receipt_concentration,
    'Do the gains of the arrangement accrue to a concentrated seat (agencies, manufacturers) or diffuse to the population?',
    'Budget, procurement, and authority analysis: who receives compliance, revenue, and expanded jurisdiction, compared with measured population health gains.',
    'If gains are concentrated, the receipt surface should name that seat and the constraint reads closer to a snare with a coordination cover; if diffuse, the tangled-rope reading holds and the receipt is affirmatively diffuse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(receipt_concentration, empirical, 'Whether the extraction is captured or diffuse.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(legitimate_health_intervention__public_health_primary, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(legi_tr_t0, legitimate_health_intervention__public_health_primary, theater_ratio, 0, 0.12).
narrative_ontology:measurement(legi_tr_t5, legitimate_health_intervention__public_health_primary, theater_ratio, 5, 0.14).
narrative_ontology:measurement(legi_tr_t10, legitimate_health_intervention__public_health_primary, theater_ratio, 10, 0.16).
narrative_ontology:measurement(legi_tr_t15, legitimate_health_intervention__public_health_primary, theater_ratio, 15, 0.18).
narrative_ontology:measurement(legi_tr_t20, legitimate_health_intervention__public_health_primary, theater_ratio, 20, 0.22).
narrative_ontology:measurement(legi_tr_t25, legitimate_health_intervention__public_health_primary, theater_ratio, 25, 0.28).
narrative_ontology:measurement(legi_tr_t30, legitimate_health_intervention__public_health_primary, theater_ratio, 30, 0.32).

% Extraction over time
narrative_ontology:measurement(legi_be_t0, legitimate_health_intervention__public_health_primary, base_extractiveness, 0, 0.35).
narrative_ontology:measurement(legi_be_t5, legitimate_health_intervention__public_health_primary, base_extractiveness, 5, 0.39).
narrative_ontology:measurement(legi_be_t10, legitimate_health_intervention__public_health_primary, base_extractiveness, 10, 0.43).
narrative_ontology:measurement(legi_be_t15, legitimate_health_intervention__public_health_primary, base_extractiveness, 15, 0.48).
narrative_ontology:measurement(legi_be_t20, legitimate_health_intervention__public_health_primary, base_extractiveness, 20, 0.55).
narrative_ontology:measurement(legi_be_t25, legitimate_health_intervention__public_health_primary, base_extractiveness, 25, 0.64).
narrative_ontology:measurement(legi_be_t30, legitimate_health_intervention__public_health_primary, base_extractiveness, 30, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(legi_su_t0, legitimate_health_intervention__public_health_primary, suppression_requirement, 0, 0.25).
narrative_ontology:measurement(legi_su_t5, legitimate_health_intervention__public_health_primary, suppression_requirement, 5, 0.29).
narrative_ontology:measurement(legi_su_t10, legitimate_health_intervention__public_health_primary, suppression_requirement, 10, 0.33).
narrative_ontology:measurement(legi_su_t15, legitimate_health_intervention__public_health_primary, suppression_requirement, 15, 0.38).
narrative_ontology:measurement(legi_su_t20, legitimate_health_intervention__public_health_primary, suppression_requirement, 20, 0.47).
narrative_ontology:measurement(legi_su_t25, legitimate_health_intervention__public_health_primary, suppression_requirement, 25, 0.63).
narrative_ontology:measurement(legi_su_t30, legitimate_health_intervention__public_health_primary, suppression_requirement, 30, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(legitimate_health_intervention__public_health_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(legitimate_health_intervention__public_health_primary, legitimate_health_intervention__bodily_autonomy_primary).
narrative_ontology:affects_constraint(legitimate_health_intervention__public_health_primary, legitimate_health_intervention__proportionality_reading).

% DUAL FORMULATION NOTE:
% The kernel legitimate_health_intervention decomposes into three readings with structurally different extractiveness over the same standing arrangement: public_health_primary (this story), bodily_autonomy_primary, and proportionality_reading. They are not one constraint seen from three angles: their beneficiary/victim structures and their classification differ, so they are linked as a family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
