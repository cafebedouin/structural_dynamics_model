% ============================================================================
% CONSTRAINT STORY: federation_membership_obligations__integration_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership_obligations__integration_primary, []).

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
 *   constraint_id: federation_membership_obligations__integration_primary
 *   human_readable: Union Free Movement and the Yielding of Member-State Welfare Boundaries
 *   domain: political_economy/federalism/migration
 *
 * SUMMARY:
 *   Union citizenship and the single market together produce a standing
 *   arrangement in which a person lawfully residing in a member state other
 *   than their own holds a claim on that state's welfare institutions on
 *   terms of nationality non-discrimination. The claim is enforced by the
 *   Commission, by national courts applying Court of Justice judgments, and
 *   by individuals litigating. The arrangement allocates real resources:
 *   welfare benefits, health care, child allowances, and labor-market access
 *   move toward mobile individuals and their families; labor supply moves
 *   toward employers; remittances move toward source regions; adjustment
 *   costs land on local low-wage workers and on the welfare budgets of
 *   net-receiving states. The claim is made in the currency of a fundamental
 *   status; its operation is a negotiated boundary between twenty-seven
 *   welfare systems with no common budget behind them.
 *
 * KEY AGENTS:
 *   - ecj_legal_order: institutional interpreter and enforcer (institutional/constrained) â expands the acquis and absorbs political reaction
 *   - mobile_eu_workers: primary beneficiary (moderate/mobile) â receive portable entitlements and welfare access
 *   - local_low_wage_labor: cost bearer in receiving states (moderate/trapped) â wage and housing adjustment
 *   - net_contributor_welfare_states: cost-bearing administrations (institutional/constrained) â fund benefits without a Union budget
 *   - labor_source_member_states: beneficiary states (institutional/constrained) â remittances and reduced labor surplus against human-capital loss
 *   - cross_border_employers: beneficiary firms (organized/arbitrage) â enlarged labor pool at low friction
 *   - mobile_economically_inactive_citizens: excluded seat (powerless/constrained) â same status, thin access
 *   - national_constitutional_courts: competing institutional agenda setters (institutional/constrained) â reserve ultra vires and identity review
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership_obligations__integration_primary, 0.48).
domain_priors:suppression_score(federation_membership_obligations__integration_primary, 0.45).
domain_priors:theater_ratio(federation_membership_obligations__integration_primary, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership_obligations__integration_primary, extractiveness, 0.48).
narrative_ontology:constraint_metric(federation_membership_obligations__integration_primary, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(federation_membership_obligations__integration_primary, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership_obligations__integration_primary, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(federation_membership_obligations__integration_primary, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership_obligations__integration_primary, tangled_rope).
narrative_ontology:human_readable(federation_membership_obligations__integration_primary, "Union Free Movement and the Yielding of Member-State Welfare Boundaries").
narrative_ontology:topic_domain(federation_membership_obligations__integration_primary, "political_economy/federalism/migration").

domain_priors:requires_active_enforcement(federation_membership_obligations__integration_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership_obligations__integration_primary, '9a0a4191-8e8e-459b-928d-57ea228d9b93').
narrative_ontology:cs_kernel_codification('9a0a4191-8e8e-459b-928d-57ea228d9b93', fixed_text).
narrative_ontology:cs_authority_grounding('9a0a4191-8e8e-459b-928d-57ea228d9b93', lineage).
narrative_ontology:cs_interpretation_layer_present('9a0a4191-8e8e-459b-928d-57ea228d9b93').
narrative_ontology:cs_reading_relation('9a0a4191-8e8e-459b-928d-57ea228d9b93', federation_membership_obligations__member_sovereignty_primary, influences).
narrative_ontology:cs_reading_relation('9a0a4191-8e8e-459b-928d-57ea228d9b93', federation_membership_obligations__selective_solidarity, coexists_with).
narrative_ontology:cs_axiom('9a0a4191-8e8e-459b-928d-57ea228d9b93', foundational, union_citizenship_uniform_status).
narrative_ontology:cs_axiom_status(union_citizenship_uniform_status, holdable).
narrative_ontology:cs_axiom_grounding('9a0a4191-8e8e-459b-928d-57ea228d9b93', union_citizenship_uniform_status, deontological).
narrative_ontology:cs_axiom('9a0a4191-8e8e-459b-928d-57ea228d9b93', secondary, portable_entitlements_constitutive_of_market_access).
narrative_ontology:cs_axiom_status(portable_entitlements_constitutive_of_market_access, holdable).
narrative_ontology:cs_axiom_grounding('9a0a4191-8e8e-459b-928d-57ea228d9b93', portable_entitlements_constitutive_of_market_access, instrumental).
narrative_ontology:cs_reference_frame('9a0a4191-8e8e-459b-928d-57ea228d9b93', union_citizenship_equal_treatment).
narrative_ontology:cs_drift_state('9a0a4191-8e8e-459b-928d-57ea228d9b93', post_enlargement_backlash, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('9a0a4191-8e8e-459b-928d-57ea228d9b93', '').
narrative_ontology:cs_kernel_id(federation_membership_obligations__integration_primary, federation_membership_obligations).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership_obligations__integration_primary, mobile_eu_workers).
narrative_ontology:constraint_beneficiary(federation_membership_obligations__integration_primary, labor_source_member_states).
narrative_ontology:constraint_beneficiary(federation_membership_obligations__integration_primary, cross_border_employers).
narrative_ontology:constraint_victim(federation_membership_obligations__integration_primary, local_low_wage_labor).
narrative_ontology:constraint_victim(federation_membership_obligations__integration_primary, net_contributor_welfare_states).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(federation_membership_obligations__integration_primary, ecj_legal_order).
narrative_ontology:constraint_vindicates(federation_membership_obligations__integration_primary, union_citizenship_fundamental_status).
narrative_ontology:constraint_vindicates(federation_membership_obligations__integration_primary, non_discrimination_on_grounds_of_nationality).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets the free-movement and citizenship provisions and has built a body of case law holding that a Union citizen lawfully resident in another member state may not be excluded from the social advantages that make integration possible. Its judgments bind national courts and administrations. It is itself exposed to political reaction from member-state governments, and has narrowed its own doctrine when that reaction became acute; its authority grows with each expansion of the acquis and contracts when member states refuse to comply.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__integration_primary, ecj_legal_order, agenda_setter,
    institutional, generational, constrained, continental).
narrative_ontology:stakeholder_secondary_role(federation_membership_obligations__integration_primary, ecj_legal_order, beneficiary).

% Move between member states for work and carry social security records, family entitlements, and pension rights with them. In the receiving state they pay taxes and contributions and claim child benefits, health care, and social assistance where eligible. Their exit option is to return home or move to a third member state, at the cost of accumulated entitlements and established ties.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__integration_primary, mobile_eu_workers, beneficiary,
    moderate, biographical, mobile, continental).

% Compete in the same housing markets, service sectors, and entry-level occupations as arriving workers. Wages at the bottom of the distribution and rents in high-demand cities are affected by the scale of arrivals. Language, skills, and family ties hold them to the region; they have no cross-border option and express their demand for housing and welfare protection through national elections.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__integration_primary, local_low_wage_labor, payer,
    moderate, biographical, trapped, regional).

% Administer social assistance, child benefit, and health systems that must serve all lawful residents, including mobile citizens, without a corresponding Union budget to fund them. Their finance ministries estimate the fiscal balance of intra-Union mobility and negotiate for benefit indexation, waiting periods, and residence tests. They are bound by the Treaties and by Court judgments, and can contest them only through litigation, negotiation, and Treaty amendment.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__integration_primary, net_contributor_welfare_states, payer,
    institutional, generational, constrained, national).

% Export working-age populations and receive remittances, which support household consumption and reduce unemployment pressure. They also lose young and skilled workers, bear demographic costs, and receive returning migrants with Union-accrued entitlements. Their governments generally support free movement and oppose restrictions on it.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__integration_primary, labor_source_member_states, beneficiary,
    institutional, generational, constrained, national).

% Recruit from the whole Union labor pool without visa costs and hire posted workers under the services directive. They gain wage flexibility and labor availability, and are largely indifferent to which state administers welfare. They lobby against restrictions that would shrink labor supply.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__integration_primary, cross_border_employers, beneficiary,
    organized, biographical, arbitrage, continental).

% Students, job-seekers, retirees, caregivers, and family members who reside in another member state without economic activity. They hold the same citizenship status as workers but are routinely excluded from social assistance by residence and contribution tests that courts have upheld. They are present and affected but weakly represented in the negotiation over benefit rules.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__integration_primary, mobile_economically_inactive_citizens, excluded,
    powerless, biographical, constrained, continental).

% Review whether Union measures stay within the competences conferred by the Treaties. Several have reserved the right to review ultra vires acts and constitutional identity. They accept primacy in ordinary cases while asserting a last word on fundamental constitutional structure, which shapes how far the Court of Justice's welfare jurisprudence can actually be enforced.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__integration_primary, national_constitutional_courts, agenda_setter,
    institutional, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(federation_membership_obligations__integration_primary, mobile_eu_workers).
narrative_ontology:fixing_cost_class(federation_membership_obligations__integration_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates mutual recognition of workers' social entitlements across twenty-seven welfare systems so that labor can allocate to where it is most productive without losing pension, health, and family rights, and coordinates a common legal standard of equal treatment on the basis of nationality.
% TRANSFER_FUNCTION: Moves social security entitlements and welfare claims from member-state welfare systems to mobile individuals and their families in receiving states; moves labor supply from labor-surplus to labor-demand states; moves remittance income back to source regions; and moves adjustment costs onto local low-wage labor and net-contributor welfare budgets.
% ABSENT_VOICES: Would-be migrants from outside the Union, who bear the external border that makes internal mobility generous; mobile citizens without economic activity, who are affected by benefit rules they do not negotiate; and local welfare claimants without cross-border voice. Future generations of out-migration communities, who bear the demographic cost, are also unrepresented.
% DISAPPEARANCE_RATIONALE: If the mobility-and-welfare arrangement vanished overnight, several million Union citizens resident outside their home state would lose legal status and benefit access; construction, agriculture, care, and hospitality labor markets would contract sharply; remittance flows would stop; receiving welfare systems would gain fiscal savings and lose labor supply. Bilateral agreements would have to rebuild what a common legal order now provides.
% FOUNDING_PROBLEM: Post-war European labor migration without a common legal status produced under-protected migrants and asymmetric bilateral bargaining, while the single market needed a mobile workforce that did not lose social security entitlements when it moved.
% FOUNDING_PROBLEM_CORROBORATION: The Commission and the Court attest the mobility need from inside the legal order; independent corroboration comes from Eurostat mobility statistics, labor-economics research on posted work and care-sector dependence, and member-state finance ministries' own fiscal estimates. Sending-state demographic analysis attests the human-capital drain. No single party controls the attestation, and the parties disagree about whether the problem is the mobility or the welfare access.
narrative_ontology:disappearance_verdict(federation_membership_obligations__integration_primary, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership_obligations__integration_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership_obligations__integration_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership_obligations__integration_primary, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership_obligations__integration_primary, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership_obligations__integration_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership_obligations__integration_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership_obligations__integration_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.48 at interval end) because the arrangement genuinely transfers resources and genuinely allocates labor: it is not a pure rent, but a substantial share of what moves is a transfer from receiving welfare budgets and local labor to mobile claimants and employers. Suppression is comparable (0.45) and is administrative rather than physical: residence documentation, habitual-residence tests, waiting periods, and benefit indexation, all of which member states built up over the interval as mobility and case law expanded. Theater is moderate (0.42): the language of fundamental status does real work in adjudication, but an increasing share of institutional activity is the maintenance of a boundary the rhetoric says should not exist. Accessibility collapse is moderate-low (0.4) because alternatives exist for individuals (other member states, return) and for states (negotiation, litigation, withdrawal), though each is costly. Resistance is high (0.65) because member-state governments and national courts actively contest the reach of the entitlement. The claimed type is a hybrid coordination-extraction structure; the metrics are authored independently of that claim, and the engine's computed type is the measurement, not something the claim predetermines. The temporal series runs on a single shared grid (1992, 1997, 2002, 2007, 2012, 2017, 2022) so every metric is asserted at every examined point rather than interpolated.
 *
 * PERSPECTIVAL GAP:
 *   From the Court's seat and the mobile worker's seat, the arrangement is a legal order delivering equal treatment and making integration possible; the costs are diffuse and the rights are concrete. From the receiving welfare administration's seat and the local worker's seat, the same arrangement is a transfer they cannot decline, administered by authorities they did not elect and cannot countermand without leaving the Union. From the employer's seat it is simply a labor supply condition. These are the same structure read from different positions; the engine derives the divergence from roles and exit options rather than from the authored claim.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations (mobile_eu_workers, labor_source_member_states, cross_border_employers) produce low directionality: entitlements flow toward them and they can shift position or jurisdiction. Victim declarations (local_low_wage_labor, net_contributor_welfare_states) produce high directionality: costs flow toward them and their exit is trapped or constrained. The Court sits as enforcer rather than target, and its constrained exit reflects that its authority depends on member-state compliance; the national constitutional courts sit in the same power class with a different structural relation, since they can refuse enforcement rather than merely contest it. No override is needed: the roles and exit options already distinguish the two institutional seats, and the two payer seats, from each other.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, protecting mobile workers' social security without fragmenting welfare systems, remains live by any external reading; what is contested is whether the institutional form still serves it or has drifted into rights-adjudication for its own sake. The R5 mismatch test matters here: if the founding problem were declared dead while the disappearance verdict says the world rearranges, that would flag a capture structure, an arrangement persisting on the authority it generates rather than the problem it solved. The current reading declares the status contested rather than dead precisely because the evidence is genuinely split between a mobility-enabling function and an authority-expanding one. A constraint that only performed integration while its welfare-access function atrophied would show a rising theater ratio and declining enforcement of substantive claims; the authored series show the opposite in enforcement capacity and a rising theater ratio, which is the honest ambiguous state rather than a clean verdict.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the federation_membership_obligations kernel; where exactly do the readings diverge structurally?',
    'Compare the compiled structures of the three readings: whether the divergence sits in who holds decision competence (member state versus Union legal order) or in who qualifies for the entitlement (citizen versus contributor).',
    'If the disagreement is competence-allocation, this reading''s identity turns on its claim that citizenship status, not member-state competence, is the source of the obligation; if it is entitlement-criteria, this reading is closer to a variant of the contribution tier and the family should be read as a single axis. Here the reading locates the obligation in status, so the competence question is the load-bearing one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the sibling readings of the kernel structurally diverge.').

omega_variable(
    court_authority_ratchet_reversibility,
    'Is the Court''s expansion of welfare access a durable ratchet or a politically reversible oscillation?',
    'Track the post-restriction case law and member-state compliance over a further decade: whether expansive equal-treatment judgments resume, hold, or are further narrowed.',
    'If reversible, the suppression and resistance values describe a contested equilibrium rather than a settled legal order, and the integration function is substantially weaker than the case-law record suggests. If ratcheted, the constraint''s extractiveness is locked in regardless of political majorities.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(court_authority_ratchet_reversibility, empirical, 'Whether expanding welfare-access jurisdiction is durable or politically reversible.').

omega_variable(
    fiscal_incidence_of_mobility,
    'Do mobile workers and their families generate net fiscal costs or net contributions in receiving states?',
    'Household-level fiscal incidence studies using survey and administrative data, separating short-run from lifetime contributions and disaggregating by skill level.',
    'If net contributors, extractiveness borne by receiving welfare states is overstated and the structure tilts toward coordination. If costs are concentrated at the low-skill margin, the extraction is real and falls on the weakest welfare budgets, raising the victim-seat weight.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fiscal_incidence_of_mobility, empirical, 'Net fiscal balance of intra-Union mobility for receiving states.').

omega_variable(
    counterfactual_coordination_benefit,
    'How much of single-market labor allocation depends on entitlement portability rather than wage differentials alone?',
    'Natural experiments from bilateral agreements, posted-work regimes, and sectors where portability is administratively blocked.',
    'If mobility survives without portability, the coordination function is thinner than claimed and the arrangement is closer to pure transfer. If mobility collapses, the coordination component dominates and the extractiveness measure should be read against a large counterfactual benefit.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(counterfactual_coordination_benefit, empirical, 'Counterfactual coordination benefit of portable social entitlements.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership_obligations__integration_primary, 1992, 2022).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fede_tr_t1992, federation_membership_obligations__integration_primary, theater_ratio, 1992, 0.18).
narrative_ontology:measurement(fede_tr_t1997, federation_membership_obligations__integration_primary, theater_ratio, 1997, 0.22).
narrative_ontology:measurement(fede_tr_t2002, federation_membership_obligations__integration_primary, theater_ratio, 2002, 0.26).
narrative_ontology:measurement(fede_tr_t2007, federation_membership_obligations__integration_primary, theater_ratio, 2007, 0.3).
narrative_ontology:measurement(fede_tr_t2012, federation_membership_obligations__integration_primary, theater_ratio, 2012, 0.35).
narrative_ontology:measurement(fede_tr_t2017, federation_membership_obligations__integration_primary, theater_ratio, 2017, 0.39).
narrative_ontology:measurement(fede_tr_t2022, federation_membership_obligations__integration_primary, theater_ratio, 2022, 0.42).

% Extraction over time
narrative_ontology:measurement(fede_be_t1992, federation_membership_obligations__integration_primary, base_extractiveness, 1992, 0.3).
narrative_ontology:measurement(fede_be_t1997, federation_membership_obligations__integration_primary, base_extractiveness, 1997, 0.34).
narrative_ontology:measurement(fede_be_t2002, federation_membership_obligations__integration_primary, base_extractiveness, 2002, 0.38).
narrative_ontology:measurement(fede_be_t2007, federation_membership_obligations__integration_primary, base_extractiveness, 2007, 0.41).
narrative_ontology:measurement(fede_be_t2012, federation_membership_obligations__integration_primary, base_extractiveness, 2012, 0.45).
narrative_ontology:measurement(fede_be_t2017, federation_membership_obligations__integration_primary, base_extractiveness, 2017, 0.47).
narrative_ontology:measurement(fede_be_t2022, federation_membership_obligations__integration_primary, base_extractiveness, 2022, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(fede_su_t1992, federation_membership_obligations__integration_primary, suppression_requirement, 1992, 0.12).
narrative_ontology:measurement(fede_su_t1997, federation_membership_obligations__integration_primary, suppression_requirement, 1997, 0.16).
narrative_ontology:measurement(fede_su_t2002, federation_membership_obligations__integration_primary, suppression_requirement, 2002, 0.22).
narrative_ontology:measurement(fede_su_t2007, federation_membership_obligations__integration_primary, suppression_requirement, 2007, 0.27).
narrative_ontology:measurement(fede_su_t2012, federation_membership_obligations__integration_primary, suppression_requirement, 2012, 0.33).
narrative_ontology:measurement(fede_su_t2017, federation_membership_obligations__integration_primary, suppression_requirement, 2017, 0.39).
narrative_ontology:measurement(fede_su_t2022, federation_membership_obligations__integration_primary, suppression_requirement, 2022, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership_obligations__integration_primary, resource_allocation).
narrative_ontology:affects_constraint(federation_membership_obligations__integration_primary, federation_membership_obligations__member_sovereignty_primary).
narrative_ontology:affects_constraint(federation_membership_obligations__integration_primary, federation_membership_obligations__selective_solidarity).

% DUAL FORMULATION NOTE:
% The federation_membership_obligations kernel decomposes into three readings because the same Treaty commitment supports different Îµ values depending on where the obligation is located: in citizenship status (integration_primary), in national welfare closure (member_sovereignty_primary), or in contribution history (selective_solidarity). Each reading is a separate constraint with its own beneficiary and victim structure and its own stability of Îµ; they are linked rather than averaged. The upstream integration reading influences the other two because its case law is the evidence each of them argues about.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
