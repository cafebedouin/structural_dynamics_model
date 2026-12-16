% ============================================================================
% CONSTRAINT STORY: mandate_legitimacy_scope__bodily_autonomy_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_mandate_legitimacy_scope__bodily_autonomy_primary, []).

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
 *   constraint_id: mandate_legitimacy_scope__bodily_autonomy_primary
 *   human_readable: Compulsory Medical Intervention Regime (Vaccination Mandates)
 *   domain: public_health/legal/constitutional
 *
 * SUMMARY:
 *   The constraint is the compulsory medical intervention regime, chiefly
 *   vaccination mandates, read through the bodily_autonomy_primary reading:
 *   non-consensual medical intervention violates bodily integrity regardless
 *   of the collective benefit it produces. The regime is layered and real:
 *   school-entry rules, employer conditions, emergency statutes, advisory
 *   committees, manufacturer liability shields, and a century of
 *   constitutional precedent from Jacobson v. Massachusetts (1905) through
 *   the COVID-era mandates and the litigation that narrowed them. The reading
 *   does not deny that infectious disease is a genuine coordination problem;
 *   it denies that collective benefit can supply the consent that medical
 *   intervention requires. The structural result is a tangled rope: a real
 *   coordination function and asymmetric extraction run through the same
 *   machinery, held in place by active enforcement. Metrics are authored for
 *   the standing arrangement under contest (the mandate regime), assessed
 *   from this reading's seat, not for the arrangement the reading would
 *   prefer.
 *
 * KEY AGENTS:
 *   - public_health_authorities: mandate setter and enforcer (institutional/mobile) â administers the regime and defines exemptions
 *   - vaccine_manufacturers: market beneficiary (institutional/arbitrage) â collects guaranteed purchases under a liability shield
 *   - immunocompromised_population: protected beneficiary (powerless/constrained) â receives herd protection without setting rules
 *   - unvaccinated_coerced_individuals: primary target (powerless/constrained) â bears exclusion, penalties, or forced uptake
 *   - medical_contraindication_patients: target without escape (powerless/trapped) â excluded despite inability to comply
 *   - conscientious_objectors: identity-locked target (powerless/identity_locked) â trades conscience for participation
 *   - adverse_event_survivors: post-hoc target (powerless/trapped) â injured by the mandated product and barred from recovery
 *   - courts_constitutional_reviewers: analytical observer (institutional/analytical) â adjudicates legitimacy, defers in emergencies
 *   - dissenting_clinicians: excluded voice (moderate/constrained) â dispute the evidence, kept from advisory bodies
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(mandate_legitimacy_scope__bodily_autonomy_primary, 0.76).
domain_priors:suppression_score(mandate_legitimacy_scope__bodily_autonomy_primary, 0.82).
domain_priors:theater_ratio(mandate_legitimacy_scope__bodily_autonomy_primary, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(mandate_legitimacy_scope__bodily_autonomy_primary, extractiveness, 0.76).
narrative_ontology:constraint_metric(mandate_legitimacy_scope__bodily_autonomy_primary, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(mandate_legitimacy_scope__bodily_autonomy_primary, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(mandate_legitimacy_scope__bodily_autonomy_primary, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(mandate_legitimacy_scope__bodily_autonomy_primary, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(mandate_legitimacy_scope__bodily_autonomy_primary, tangled_rope).
narrative_ontology:human_readable(mandate_legitimacy_scope__bodily_autonomy_primary, "Compulsory Medical Intervention Regime (Vaccination Mandates)").
narrative_ontology:topic_domain(mandate_legitimacy_scope__bodily_autonomy_primary, "public_health/legal/constitutional").

domain_priors:requires_active_enforcement(mandate_legitimacy_scope__bodily_autonomy_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(mandate_legitimacy_scope__bodily_autonomy_primary, '286e33cf-1fb8-45bf-bced-059191ae2cd6').
narrative_ontology:cs_kernel_codification('286e33cf-1fb8-45bf-bced-059191ae2cd6', fixed_text).
narrative_ontology:cs_authority_grounding('286e33cf-1fb8-45bf-bced-059191ae2cd6', lineage).
narrative_ontology:cs_interpretation_layer_present('286e33cf-1fb8-45bf-bced-059191ae2cd6').
narrative_ontology:cs_reading_relation('286e33cf-1fb8-45bf-bced-059191ae2cd6', mandate_legitimacy_scope__public_health_primary, coexists_with).
narrative_ontology:cs_reading_relation('286e33cf-1fb8-45bf-bced-059191ae2cd6', mandate_legitimacy_scope__proportionality_reading, influences).
narrative_ontology:cs_axiom('286e33cf-1fb8-45bf-bced-059191ae2cd6', foundational, informed_consent_is_necessary_condition).
narrative_ontology:cs_axiom_status(informed_consent_is_necessary_condition, holdable).
narrative_ontology:cs_axiom_grounding('286e33cf-1fb8-45bf-bced-059191ae2cd6', informed_consent_is_necessary_condition, deontological).
narrative_ontology:cs_axiom('286e33cf-1fb8-45bf-bced-059191ae2cd6', secondary, coerced_consent_is_not_consent).
narrative_ontology:cs_axiom_status(coerced_consent_is_not_consent, holdable).
narrative_ontology:cs_axiom_grounding('286e33cf-1fb8-45bf-bced-059191ae2cd6', coerced_consent_is_not_consent, deontological).
narrative_ontology:cs_reference_frame('286e33cf-1fb8-45bf-bced-059191ae2cd6', informed_consent_baseline).
narrative_ontology:cs_drift_state('286e33cf-1fb8-45bf-bced-059191ae2cd6', post_emergency_mandate_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('286e33cf-1fb8-45bf-bced-059191ae2cd6', '').
narrative_ontology:cs_kernel_id(mandate_legitimacy_scope__bodily_autonomy_primary, mandate_legitimacy_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(mandate_legitimacy_scope__bodily_autonomy_primary, vaccine_manufacturers).
narrative_ontology:constraint_beneficiary(mandate_legitimacy_scope__bodily_autonomy_primary, immunocompromised_population).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__bodily_autonomy_primary, unvaccinated_coerced_individuals).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__bodily_autonomy_primary, medical_contraindication_patients).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__bodily_autonomy_primary, conscientious_objectors).
narrative_ontology:constraint_victim(mandate_legitimacy_scope__bodily_autonomy_primary, adverse_event_survivors).
narrative_ontology:constraint_vindicates(mandate_legitimacy_scope__bodily_autonomy_primary, informed_consent_doctrine).
narrative_ontology:constraint_vindicates(mandate_legitimacy_scope__bodily_autonomy_primary, bodily_integrity_primacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets the mandate schedule, defines who qualifies for exemptions, staffs the advisory committees, and enforces through school, employer, and health-system entry rules. It bears no clinical risk from the products it requires and can revise policy, though its legitimacy, budget, and credibility rise and fall with the program.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__bodily_autonomy_primary, public_health_authorities, agenda_setter,
    institutional, generational, mobile, national).

% Produces the mandated products under expedited authorization with limited liability and receives guaranteed public and private purchases. It can move production and legal venue across jurisdictions, does not bear the health risks it distributes, and litigates few claims because most are barred before the merits.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__bodily_autonomy_primary, vaccine_manufacturers, beneficiary,
    institutional, biographical, arbitrage, global).

% Depends on other people's immunity because it cannot mount a protective response itself, and often cannot be vaccinated at all. It receives the protective benefit without setting any rule, and its vulnerability is invoked by the authority to justify mandates even though it sits in no decision seat.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__bodily_autonomy_primary, immunocompromised_population, beneficiary,
    powerless, biographical, constrained, national).

% Faces exclusion from school, work, or services, fines, or forced uptake. They carry medical risk without informed consent, and the only exits are compliance, a narrow discretionary exemption, testing regimes, or leaving the jurisdiction or labor market. Many are unvaccinated because of prior injury, documented historical abuse, or risk profile rather than indifference.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__bodily_autonomy_primary, unvaccinated_coerced_individuals, payer,
    powerless, biographical, constrained, national).

% Cannot safely take the product but are caught by the same exclusion regime because durable medical exemptions are narrow and often denied. They have no compliant path and no reliable exempt path; the mandate holds them between a documented clinical risk and the loss of schooling, employment, or care.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__bodily_autonomy_primary, medical_contraindication_patients, payer,
    powerless, biographical, trapped, national).

% Refuse on religious or moral grounds they experience as non-negotiable. Once exemptions narrow, participation in ordinary institutions requires renouncing a commitment they hold at the level of identity, so each mandate converts a religious or moral question into a choice between conscience and livelihood.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__bodily_autonomy_primary, conscientious_objectors, payer,
    powerless, biographical, identity_locked, national).

% Were seriously injured after taking a mandated product. They must establish causation against a liability shield and a limited compensation fund, usually without the discovery or expert resources available in ordinary litigation. The cost of their injury falls on them and their families while the arrangement's beneficiaries and administrators are insulated.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__bodily_autonomy_primary, adverse_event_survivors, payer,
    powerless, biographical, trapped, national).

% Adjudicate whether mandates stay within state authority and respect constitutional limits. They apply a structured proportionality test but defer heavily to agencies in declared emergencies, and their doctrine rests on a 1905 precedent. Their rulings widen or narrow every other seat's options.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__bodily_autonomy_primary, courts_constitutional_reviewers, observer,
    institutional, generational, analytical, national).

% Dispute the evidentiary basis for specific mandates and the framing of risk and benefit. They are largely kept off advisory committees and out of official communication, though some hold university or hospital positions. They have analyses to offer on each mandate's scope but are not part of the decision process.
narrative_ontology:constraint_stakeholder(mandate_legitimacy_scope__bodily_autonomy_primary, dissenting_clinicians, excluded,
    moderate, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(mandate_legitimacy_scope__bodily_autonomy_primary, vaccine_manufacturers).
narrative_ontology:fixing_cost_class(mandate_legitimacy_scope__bodily_autonomy_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Suppresses transmission of contagious pathogens by raising population immunity, addressing the free-rider problem in which each person bears the cost and risk of vaccination while protection is shared, and gives schools and workplaces one standardized entry criterion instead of ad hoc judgment.
% TRANSFER_FUNCTION: Moves bodily risk and medical decision-making from individuals to state judgment, moves money from the public and the coerced to manufacturers and providers, and distributes protective benefit broadly while excluding the non-compliant from schooling, employment, and sometimes care.
% ABSENT_VOICES: Dissenting clinicians kept off advisory committees; vaccine-injured people whose claims are barred; pregnant and lactating patients who were excluded from trials but included in mandates; people who cannot vaccinate for medical reasons yet are swept into the exclusion regime. They would argue the evidentiary basis for their groups was never established.
% DISAPPEARANCE_RATIONALE: School-entry rules, employment conditions, manufacturer revenue, compensation law, and emergency-power doctrine all reference the mandate; its overnight disappearance would shift burdens back to voluntary uptake, reopen liability questions the shield currently forecloses, and force institutions to re-derive their entry criteria.
% FOUNDING_PROBLEM: Serious infectious disease, historically smallpox and polio, killed children at scale and posed a coordination problem no individual could solve alone.
% FOUNDING_PROBLEM_CORROBORATION: The historical epidemiological record attests the founding problem for classical vaccines from outside the current beneficiary set. For recent emergency mandates, independent Cochrane reviews and dissenting clinicians attest that the transmission benefit is smaller than asserted and that mandates outlived the emergency, while public health authorities attest continued necessity. Vaccine-injured people attest that compensation was never part of the founding problem's solution.
narrative_ontology:disappearance_verdict(mandate_legitimacy_scope__bodily_autonomy_primary, world_rearranges).
narrative_ontology:founding_problem_status(mandate_legitimacy_scope__bodily_autonomy_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(mandate_legitimacy_scope__bodily_autonomy_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(mandate_legitimacy_scope__bodily_autonomy_primary, 'none', 1).
narrative_ontology:epsilon_provenance(mandate_legitimacy_scope__bodily_autonomy_primary, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(mandate_legitimacy_scope__bodily_autonomy_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(mandate_legitimacy_scope__bodily_autonomy_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(mandate_legitimacy_scope__bodily_autonomy_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.76) is high because the coerced person bears unchosen medical risk while the protective benefit is shared and the financial gain concentrates with manufacturers and institutions. Suppression (0.82) is higher still because persistence depends on exclusion from school, work, and services and on narrow discretionary exemptions, not on the unvaccinated preferring to comply. Theater (0.42) is moderate: disease control is real, but a growing share of activity defends mandates for products whose transmission-blocking is contested and that persisted beyond the emergency that justified them. Accessibility collapse (0.55) is middling: exits exist (comply, qualify for an exemption, test instead, relocate) but each is costly. Resistance (0.65) is substantial, from litigants, objectors, dissenting clinicians, and injured people. The temporal series runs on one shared grid (1905, 1922, 1947, 1986, 2010, 2020, 2024): extraction rises as mandates expanded and liability was shielded, peaks in the 2020 emergency, and suppression requirement decays after 2022 as mandates were withdrawn or struck while the underlying legal structure remained.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is large. From the authority seat the regime is a coordination success with a standard evidentiary process; from the manufacturer seat it is a guaranteed market with limited exposure; from the immunocompromised seat it is protection; from the coerced seat it is an unchosen risk with a discretionary exit; from the injured seat it is a closed door, because the shield bars recovery. The same structure computes differently because exit options and beneficiary/victim positions differ, not because the seats observe different facts.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared where benefit genuinely flows: manufacturers (guaranteed purchases, liability limits) and immunocompromised people (herd protection). Victims are declared where coercion genuinely lands: unvaccinated people facing exclusion or forced uptake, people with contraindications who cannot comply, conscientious objectors, and those injured by the product. Authorities are the agenda setter, declared neither beneficiary nor victim, though they administer the arrangement. The derivation should place the coerced and injured seats near the full-target end (powerless with trapped or constrained exit), the beneficiaries near the subsidy end, and the courts at the analytical midpoint.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is a rope (pure coordination), a tangled rope (coordination plus extraction), or a snare (extraction wearing coordination as cover). Two facts keep it off the pure-rope shelf: extraction is asymmetric (risk to the coerced, revenue to manufacturers, protection to the public), and persistence depends on enforcement and exemption narrowing rather than voluntary uptake alone. One fact keeps it off the pure-snare shelf: infectious disease suppression is a real public good that individuals under-provide on their own. The reading's normative claim, that consent is a side constraint regardless of benefit, is a claim about legitimacy, not about whether coordination exists, and this story keeps those separate. If transmission-blocking proved negligible the coordination function would atrophy and the constraint would drift toward snare; if exemptions were honored and compensation adequate it would drift toward rope. The omegas track exactly those questions.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings located structurally?',
    'Compare the three kernel-family stories: if their epsilon values diverge while beneficiary and victim sets coincide, the contest is normative (the weight of consent against benefit); if the victim sets differ, the contest is structural (who counts as coerced).',
    'Locates the kernel contest on the normative axis versus the structural axis, which determines whether the readings can be meaningfully compared or must be kept as separate constraints.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the mandate_legitimacy_scope readings diverge.').

omega_variable(
    transmission_externality_magnitude,
    'How large is the transmission externality the mandate addresses, and does the mandated product block transmission or only attenuate severity?',
    'Independent (non-manufacturer, non-agency) trials and observational studies of transmission-blocking efficacy, plus economic estimates of the externality.',
    'If transmission-blocking is small or absent, the coordination function collapses and the constraint moves toward snare; if large, a substantial part of epsilon is the price of genuine coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(transmission_externality_magnitude, empirical, 'Whether the mandate solves a real externality problem or only asserts one.').

omega_variable(
    exemption_scope_enforced,
    'Are meaningful medical and conscientious exemptions available and honored in practice, or is the mandate effectively universal?',
    'Administrative data on exemption grants and denials, litigation outcomes, and the share of the population under hard mandates versus opt-out with testing.',
    'Honored exemptions mean alternatives exist (lower suppression, lower accessibility collapse); effectively universal mandates with no exit raise suppression and push classification toward snare.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(exemption_scope_enforced, empirical, 'Whether exits exist in practice.').

omega_variable(
    suppression_mechanism_structural_or_internalized,
    'Is the observed compliance suppression structural (exclusion, penalties) or internalized (trust, stigma, moralization)?',
    'Post-mandate uptake trajectories: if uptake persists after mandates are lifted the pressure was partly internalized; if it collapses, the mandate was the operative force.',
    'If internalized, the constraint carries its suppression with the individual after formal exit, raising effective suppression above the structural measure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_structural_or_internalized, empirical, 'Structural versus internalized suppression.').

omega_variable(
    liability_incidence,
    'Does the manufacturer liability shield, with its limited compensation fund, shift the cost of adverse events onto injured individuals?',
    'Compare compensation paid by the fund against estimated injury costs, and against litigation outcomes in jurisdictions without shields.',
    'If the shield is materially under-compensatory, extraction is concentrated on a small victim class with effectively no exit, raising per-seat directionality and supporting the high-epsilon reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(liability_incidence, empirical, 'Who bears the cost of adverse events.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(mandate_legitimacy_scope__bodily_autonomy_primary, 1905, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(mand_tr_t1905, mandate_legitimacy_scope__bodily_autonomy_primary, theater_ratio, 1905, 0.15).
narrative_ontology:measurement(mand_tr_t1922, mandate_legitimacy_scope__bodily_autonomy_primary, theater_ratio, 1922, 0.18).
narrative_ontology:measurement(mand_tr_t1947, mandate_legitimacy_scope__bodily_autonomy_primary, theater_ratio, 1947, 0.22).
narrative_ontology:measurement(mand_tr_t1986, mandate_legitimacy_scope__bodily_autonomy_primary, theater_ratio, 1986, 0.3).
narrative_ontology:measurement(mand_tr_t2010, mandate_legitimacy_scope__bodily_autonomy_primary, theater_ratio, 2010, 0.33).
narrative_ontology:measurement(mand_tr_t2020, mandate_legitimacy_scope__bodily_autonomy_primary, theater_ratio, 2020, 0.47).
narrative_ontology:measurement(mand_tr_t2024, mandate_legitimacy_scope__bodily_autonomy_primary, theater_ratio, 2024, 0.42).

% Extraction over time
narrative_ontology:measurement(mand_be_t1905, mandate_legitimacy_scope__bodily_autonomy_primary, base_extractiveness, 1905, 0.45).
narrative_ontology:measurement(mand_be_t1922, mandate_legitimacy_scope__bodily_autonomy_primary, base_extractiveness, 1922, 0.5).
narrative_ontology:measurement(mand_be_t1947, mandate_legitimacy_scope__bodily_autonomy_primary, base_extractiveness, 1947, 0.55).
narrative_ontology:measurement(mand_be_t1986, mandate_legitimacy_scope__bodily_autonomy_primary, base_extractiveness, 1986, 0.62).
narrative_ontology:measurement(mand_be_t2010, mandate_legitimacy_scope__bodily_autonomy_primary, base_extractiveness, 2010, 0.68).
narrative_ontology:measurement(mand_be_t2020, mandate_legitimacy_scope__bodily_autonomy_primary, base_extractiveness, 2020, 0.78).
narrative_ontology:measurement(mand_be_t2024, mandate_legitimacy_scope__bodily_autonomy_primary, base_extractiveness, 2024, 0.76).

% Suppression requirement over time
narrative_ontology:measurement(mand_su_t1905, mandate_legitimacy_scope__bodily_autonomy_primary, suppression_requirement, 1905, 0.6).
narrative_ontology:measurement(mand_su_t1922, mandate_legitimacy_scope__bodily_autonomy_primary, suppression_requirement, 1922, 0.64).
narrative_ontology:measurement(mand_su_t1947, mandate_legitimacy_scope__bodily_autonomy_primary, suppression_requirement, 1947, 0.66).
narrative_ontology:measurement(mand_su_t1986, mandate_legitimacy_scope__bodily_autonomy_primary, suppression_requirement, 1986, 0.7).
narrative_ontology:measurement(mand_su_t2010, mandate_legitimacy_scope__bodily_autonomy_primary, suppression_requirement, 2010, 0.74).
narrative_ontology:measurement(mand_su_t2020, mandate_legitimacy_scope__bodily_autonomy_primary, suppression_requirement, 2020, 0.9).
narrative_ontology:measurement(mand_su_t2024, mandate_legitimacy_scope__bodily_autonomy_primary, suppression_requirement, 2024, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(mandate_legitimacy_scope__bodily_autonomy_primary, enforcement_mechanism).
narrative_ontology:affects_constraint(mandate_legitimacy_scope__bodily_autonomy_primary, mandate_legitimacy_scope__public_health_primary).
narrative_ontology:affects_constraint(mandate_legitimacy_scope__bodily_autonomy_primary, mandate_legitimacy_scope__proportionality_reading).

% DUAL FORMULATION NOTE:
% The three mandate_legitimacy_scope stories are one constraint family: same kernel (the scope of state authority to compel medical intervention), same referent (the mandate regime), different readings that assign the burden of justification differently. They are linked rather than merged because epsilon is reading-indexed over a fixed referent: merging them would average incompatible judgments and destroy each reading's stable epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
