% ============================================================================
% CONSTRAINT STORY: federation_membership_obligations__selective_solidarity
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership_obligations__selective_solidarity, []).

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
 *   constraint_id: federation_membership_obligations__selective_solidarity
 *   human_readable: Tiered Free Movement: Welfare Access by Contribution Status
 *   domain: political_economy/federalism/migration_policy/welfare_state
 *
 * SUMMARY:
 *   Within a federation of welfare states, free movement is guaranteed but
 *   social protection remains national. Access is tiered by contribution
 *   history and economic activity: a mobile worker who is employed
 *   accumulates rights, while a mobile citizen who is inactive, caring,
 *   studying, or ill faces residence conditions and exclusion from
 *   non-contributory benefits. This story is one reading of the kernel
 *   federation_membership_obligations, the selective_solidarity reading:
 *   welfare access follows the contributory principle rather than
 *   citizenship. It is not integration_primary (mobility rights override
 *   welfare boundaries) and not member_sovereignty_primary (member states
 *   retain closure authority). The constraint is claimed as a tangled rope:
 *   it coordinates social security across states and simultaneously extracts
 *   from those whose contributions are unpaid, interrupted, or credited
 *   elsewhere, and from the states that raised them.
 *
 * KEY AGENTS:
 *   - member_state_welfare_administrations: agenda setter (institutional/constrained) â administer residence and benefit conditions between national electorates and federal courts
 *   - federation_court_of_justice: agenda setter (institutional/analytical) â sets the outer bounds of welfare exclusion through case law
 *   - mobile_employed_workers: mixed seat (moderate/constrained) â contribute in the host state, gain portability, lose continuity
 *   - economically_inactive_mobile_workers: primary target (powerless/trapped) â no recent contribution record, conditional residence, excluded from non-contributory benefits
 *   - mobile_family_caregivers_and_dependents: primary target (powerless/trapped) â unpaid care without contribution credit, derivative residence
 *   - posted_and_seasonal_workers: primary target (powerless/constrained) â contributions credited to the home state, counted as non-contributors in the host state
 *   - host_member_state_welfare_funds: primary beneficiary (institutional/constrained) â receive contributions before claims become admissible
 *   - employing_sectors: beneficiary (organized/mobile) â gain a labor supply without carrying its social reproduction costs
 *   - sedentary_welfare_recipients_and_contributors: beneficiary (organized/constrained) â protected boundary, also dependent on mobile labor
 *   - sending_member_state_governments: cost bearer (moderate/constrained) â raise the workers whose working years are taxed elsewhere
 *   - third_country_national_family_members: excluded (powerless/trapped) â derivative residence under a separate and narrower welfare regime
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership_obligations__selective_solidarity, 0.55).
domain_priors:suppression_score(federation_membership_obligations__selective_solidarity, 0.61).
domain_priors:theater_ratio(federation_membership_obligations__selective_solidarity, 0.31).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership_obligations__selective_solidarity, extractiveness, 0.55).
narrative_ontology:constraint_metric(federation_membership_obligations__selective_solidarity, suppression_requirement, 0.61).
narrative_ontology:constraint_metric(federation_membership_obligations__selective_solidarity, theater_ratio, 0.31).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership_obligations__selective_solidarity, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(federation_membership_obligations__selective_solidarity, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership_obligations__selective_solidarity, tangled_rope).
narrative_ontology:human_readable(federation_membership_obligations__selective_solidarity, "Tiered Free Movement: Welfare Access by Contribution Status").
narrative_ontology:topic_domain(federation_membership_obligations__selective_solidarity, "political_economy/federalism/migration_policy/welfare_state").

domain_priors:requires_active_enforcement(federation_membership_obligations__selective_solidarity).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership_obligations__selective_solidarity, '691fa582-bb93-4d68-8f87-0698c7d7c4ba').
narrative_ontology:cs_kernel_codification('691fa582-bb93-4d68-8f87-0698c7d7c4ba', formalized).
narrative_ontology:cs_authority_grounding('691fa582-bb93-4d68-8f87-0698c7d7c4ba', distributed).
narrative_ontology:cs_reading_relation('691fa582-bb93-4d68-8f87-0698c7d7c4ba', federation_membership_obligations__integration_primary, coexists_with).
narrative_ontology:cs_reading_relation('691fa582-bb93-4d68-8f87-0698c7d7c4ba', federation_membership_obligations__member_sovereignty_primary, influences).
narrative_ontology:cs_axiom('691fa582-bb93-4d68-8f87-0698c7d7c4ba', foundational, solidarity_conditioned_on_contribution).
narrative_ontology:cs_axiom_status(solidarity_conditioned_on_contribution, holdable).
narrative_ontology:cs_axiom_grounding('691fa582-bb93-4d68-8f87-0698c7d7c4ba', solidarity_conditioned_on_contribution, deontological).
narrative_ontology:cs_axiom('691fa582-bb93-4d68-8f87-0698c7d7c4ba', secondary, contribution_standard_applies_regardless_of_nationality).
narrative_ontology:cs_axiom_status(contribution_standard_applies_regardless_of_nationality, holdable).
narrative_ontology:cs_axiom_grounding('691fa582-bb93-4d68-8f87-0698c7d7c4ba', contribution_standard_applies_regardless_of_nationality, deontological).
narrative_ontology:cs_reference_frame('691fa582-bb93-4d68-8f87-0698c7d7c4ba', reciprocal_social_insurance_federation).
narrative_ontology:cs_drift_state('691fa582-bb93-4d68-8f87-0698c7d7c4ba', contemporary_precarious_mobility_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('691fa582-bb93-4d68-8f87-0698c7d7c4ba', '').
narrative_ontology:cs_kernel_id(federation_membership_obligations__selective_solidarity, federation_membership_obligations).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership_obligations__selective_solidarity, host_member_state_welfare_funds).
narrative_ontology:constraint_beneficiary(federation_membership_obligations__selective_solidarity, employing_sectors).
narrative_ontology:constraint_beneficiary(federation_membership_obligations__selective_solidarity, sedentary_welfare_recipients_and_contributors).
narrative_ontology:constraint_victim(federation_membership_obligations__selective_solidarity, economically_inactive_mobile_workers).
narrative_ontology:constraint_victim(federation_membership_obligations__selective_solidarity, mobile_family_caregivers_and_dependents).
narrative_ontology:constraint_victim(federation_membership_obligations__selective_solidarity, posted_and_seasonal_workers).
narrative_ontology:constraint_victim(federation_membership_obligations__selective_solidarity, sending_member_state_governments).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(federation_membership_obligations__selective_solidarity, mobile_employed_workers).
narrative_ontology:constraint_beneficiary(federation_membership_obligations__selective_solidarity, sending_member_state_governments).
narrative_ontology:constraint_victim(federation_membership_obligations__selective_solidarity, mobile_employed_workers).
narrative_ontology:constraint_vindicates(federation_membership_obligations__selective_solidarity, contributory_insurance_reciprocity).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Register residence, test habitual residence, verify contribution records and sickness insurance, and decide benefit eligibility case by case. They answer to national electorates and to federal courts at the same time: a grant can be politically costly, a refusal can be litigated. Their discretion is real but bounded by treaty rights, directives, and case law, and their caseloads concentrate on people who cannot document continuous employment.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, member_state_welfare_administrations, agenda_setter,
    institutional, generational, constrained, continental).

% Adjudicates whether residence and benefit conditions breach free movement and citizenship rights. It has upheld the exclusion of economically inactive persons who neither work nor seek work, while protecting claims of workers who lost employment involuntarily. Its rulings define the outer bounds within which administrations and legislatures operate; it neither pays benefits nor collects contributions.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, federation_court_of_justice, agenda_setter,
    institutional, generational, analytical, continental).

% Pay social insurance contributions in whichever state they currently work. Their records are coordinated across systems but not merged, so entitlements accrue in fragments; leaving a job can mean losing residence rights for themselves and their families, while staying means accepting the host system's terms. They gain genuine portability and lose continuity.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, mobile_employed_workers, payer,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(federation_membership_obligations__selective_solidarity, mobile_employed_workers, beneficiary).

% Job-seekers, people with illness or disability, and those who left work to care for others. They must demonstrate sufficient resources and sickness insurance to reside, and they are commonly excluded from non-contributory benefits because they have no recent contribution record. Their alternative to staying is returning to a place where housing, employment, and family ties may be gone.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, economically_inactive_mobile_workers, payer,
    powerless, biographical, trapped, continental).

% Care for children, elderly relatives, or disabled family members without pay or contribution credit. Their residence derives from the worker's status; divorce, bereavement, or the worker's job loss can collapse the household's rights at once. Their work is real to the household and to the host economy but invisible to the social insurance record.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, mobile_family_caregivers_and_dependents, payer,
    powerless, biographical, trapped, continental).

% Work in a host state for weeks or months while remaining attached to the home state's insurance scheme, so contributions accumulate elsewhere and the host state counts them as non-contributors. Agricultural, construction, and logistics work is often seasonal, and breaks in employment reset the clock that determines benefit access.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, posted_and_seasonal_workers, payer,
    powerless, biographical, constrained, continental).

% Receive contributions and taxes from mobile workers, frequently before those workers can claim anything, and are relieved of the costs of their upbringing and of the care of those they left behind. Their fiscal position improves most where mobile workers are young, employed, and short-tenured, and worsens where workers stay, age, and claim pensions.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, host_member_state_welfare_funds, beneficiary,
    institutional, generational, constrained, national).

% Hire mobile labor in agriculture, construction, hospitality, care, and logistics. They gain a workforce whose education and children's care were paid for elsewhere, and they are not obligated to support the welfare access of the people they employ. Their capital moves between states more easily than the workers can.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, employing_sectors, beneficiary,
    organized, biographical, mobile, global).

% Participate in the host welfare system as contributors, recipients, or both. The constraint defends them against claims they believe would dilute their benefits, and they also rely on mobile workers for care, food production, and services. Their exit is political rather than personal: they can vote, but they cannot leave the system.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, sedentary_welfare_recipients_and_contributors, beneficiary,
    organized, biographical, constrained, national).

% Educate and raise people who then contribute elsewhere, and receive remittances in return. They have no authority over host-state benefit rules and little leverage to demand portability. Aging populations at home depend on workers who may not return, while host states receive their working years.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, sending_member_state_governments, payer,
    moderate, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(federation_membership_obligations__selective_solidarity, sending_member_state_governments, beneficiary).

% Family members who are not federation citizens hold derivative residence through the citizen they join, and their welfare access is governed by a separate and narrower regime than the tiering this story describes. They have the most to lose from any tightening of family-based residence, but they speak in the debate only through the citizen whose status they depend on.
narrative_ontology:constraint_stakeholder(federation_membership_obligations__selective_solidarity, third_country_national_family_members, excluded,
    powerless, biographical, trapped, continental).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Coordinates social security across separate welfare states so that a person who works in one federation member and lives in another is insured somewhere: one set of rules determines which system is competent, contributions are aggregated for certain benefits, and insured persons can move without losing coverage. It also allocates responsibility for people who are not working, which no single member's system can do for a mobile population.
% TRANSFER_FUNCTION: Moves contributions, taxes, and unpaid care labor from mobile workers and their states of origin toward host-state welfare funds and employers of mobile labor; moves benefit eligibility from a residence-and-citizenship basis toward an employment-and-contribution basis, transferring risk onto those with interrupted, unpaid, or foreign-credited work histories.
% ABSENT_VOICES: Economically inactive migrants, family caregivers, disabled people, seasonal workers, and third-country family members appear in the policy debate mostly through litigation and NGOs rather than as participants; sending-state communities are represented by migration ministries, if at all. The mobility right itself is usually argued by lawyers on behalf of individuals who cannot afford the process.
% DISAPPEARANCE_RATIONALE: If residence conditions and contribution thresholds vanished overnight, several million mobile citizens' status and benefit entitlements would change at once, host welfare budgets would face immediate claims, national electorates would react, and employers' labor supply would shift. Coordination of social security (which state pays for whom) would remain necessary, but the tiering and its enforcement machinery would be gone.
% FOUNDING_PROBLEM: How to open internal borders to labor mobility among welfare states that are separately financed and differently generous, without creating a common welfare budget or letting access to the most generous system become the reason to move. The federation needed a rule for deciding which state is responsible for a person's social protection.
% FOUNDING_PROBLEM_CORROBORATION: Member state governments attest that the sustainability problem is live and cite fiscal exposure; the federal court's case law treats it as a legitimate concern. Independent empirical research on benefit receipt among mobile citizens, using national administrative and Eurostat data, finds small effects relative to host populations and attests that the welfare-magnet problem is far less acute than political actors claim. The parties disagree about whether the problem persists in a different form (short tenure, in-work poverty) rather than disappearing.
narrative_ontology:disappearance_verdict(federation_membership_obligations__selective_solidarity, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership_obligations__selective_solidarity, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership_obligations__selective_solidarity, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership_obligations__selective_solidarity, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership_obligations__selective_solidarity, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership_obligations__selective_solidarity_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership_obligations__selective_solidarity, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership_obligations__selective_solidarity_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.55 (the series' end value): substantial but not total, because the coordination half delivers real portability for continuous workers while the tiering imposes real losses on the discontinuous. Suppression is 0.61 and rises across the interval: persistence depends on administrative verification (registration, habitual residence tests, contribution records, sickness insurance) rather than on participants' preference, and the case law tightened conditions over the period. Theater is 0.31: the genuine-link and reasonable-prospect-of-employment assessments have a partly performative character, since outcomes are largely determined by the contribution record, but the administration is not mostly theater. Accessibility collapse is 0.55: return to the state of origin, family dependency, informal work, or another member state remain available alternatives, each costly. Resistance is 0.45: litigation, advocacy, and some member states and courts contest the tiering, while host electorates contest its generosity. The three metric series share one time grid (0, 6, 12, 18, 24, 30) so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the host welfare fund's seat the arrangement looks like sound allocation: mobile workers contribute before they claim, and the system's finances are protected. From the economically inactive migrant's seat the same arrangement looks like exclusion from a system that counts her care, her illness, or her job search as nothing while counting a seasonal contract as everything. From the employing sector's seat it is simply a labor supply. The same structural data produces different per-seat classifications; the engine computes them and the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   host_member_state_welfare_funds is the named gain seat: contributions and taxes flow in before claims are admissible, and the fund is relieved of the costs of the workers' upbringing and partly of their dependents' care. employing_sectors benefit without running the arrangement, since the labor supply is flexible and the social costs are carried by workers and sending states. sedentary_welfare_recipients_and_contributors benefit from the protective boundary. economically_inactive_mobile_workers, family caregivers and dependents, and posted and seasonal workers are targets: their contributions are unpaid or credited elsewhere, their residence is conditional, and their exit is costly. sending_member_state_governments bear the cost of training people whose working years are taxed elsewhere, partly offset by remittances. Mobile employed workers are the mixed case: payers of contributions whose portability is incomplete, and beneficiaries of the mobility right.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (allocating social protection responsibility across separately financed welfare states) is contested rather than dead. The portability half is still functional; the exclusion half is justified by a fiscal-burden premise that independent evidence treats as much weaker than political actors claim. The classification prevents two mislabelings: reading the arrangement as pure coordination would ignore that the exclusion falls systematically on those whose contributions are unpaid or foreign; reading it as pure extraction would ignore that coordinating social security across dozens of systems is a genuine service the excluded also rely on when they work. The contested status of the founding problem is what keeps this a tangled rope rather than a piton.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement among the readings of federation_membership_obligations structurally located, and what would a sibling reading change?',
    'Compare the readings'' structural deltas: integration_primary relocates welfare-boundary authority to the federal mobility right; member_sovereignty_primary keeps it with member states; this reading relocates it to contribution status, which cuts across both. The disagreement is located at the access criterion, not at the existence of free movement.',
    'If the disagreement is at the access criterion, the readings are distinct constraints with distinct beneficiary and victim sets and must not be averaged into one epsilon. A sibling reading would change the beneficiary set (integration_primary: mobile workers as rights-holders), the authority grounding (member_sovereignty_primary: member-state practice), and the classification at the economically inactive seat.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading (selective_solidarity) of the kernel federation_membership_obligations; the disagreement is located at the welfare access criterion.').

omega_variable(
    welfare_magnet_empirical_status,
    'Is the fiscal burden that justifies tiering welfare access by contribution status empirically real for host member states?',
    'Administrative and Eurostat data on benefit receipt, employment, and fiscal contribution of mobile citizens by member state, plus research on whether benefit levels influence mobility decisions.',
    'If the burden is negligible, the contribution tiering is extraction rather than coordination and the seat at the economically inactive migrant computes as far more extractive; if substantial, the coordination function is real and part of the measured extraction is the price of coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_magnet_empirical_status, empirical, 'Whether the fiscal-burden premise of selective solidarity is empirically supported.').

omega_variable(
    contribution_measurement_boundary,
    'What counts as contribution for the purposes of the tiering: only paid, declared employment, or also unpaid care, study, disability, and job search?',
    'Counterfactual eligibility modeling that recomputes the bifurcation if care work and job search received contribution credit, compared with member states that already credit care years.',
    'If care and job search were credited, much of the economically inactive class would move into the contributing class and the bifurcation would collapse; the constraint''s extraction would then concentrate on the discontinuity of records across states rather than on inactivity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contribution_measurement_boundary, conceptual, 'The boundary of what counts as contribution determines who is inside solidarity.').

omega_variable(
    employed_worker_net_directionality,
    'For the mobile worker in employment, does portability of social security roughly balance the losses from fragmented records and short-tenure exclusion, or does the worker remain a net target?',
    'Longitudinal data on contribution records, benefit receipt, and return migration across member states; comparison of workers who move once with those who move repeatedly.',
    'If the worker is a net target, that seat sits nearer the full-target end and the classification at moderate power shifts toward the more extractive type; if roughly symmetric, the worker is a genuine beneficiary of the coordination half and the extraction falls mainly on non-workers and dependents.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(employed_worker_net_directionality, empirical, 'Whether the employed mobile worker is a net beneficiary or net target of the tiering.').

omega_variable(
    coordination_extraction_separability,
    'Is the coordination function (allocating social security responsibility across states and making contributions portable) structurally separable from the tiering that excludes the economically inactive?',
    'Natural experiment from member states with residence-based or universal minimum income for mobile citizens, and from periods before the case-law tightening: does portability hold without exclusion?',
    'If separable, the tiering is extraction riding on a genuine coordination function and the coordination half could survive removal of the tiering; if inseparable, the exclusion is part of what makes the coordination financeable.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the coordination and extraction halves of the arrangement can be separated.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership_obligations__selective_solidarity, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fede_tr_t0, federation_membership_obligations__selective_solidarity, theater_ratio, 0, 0.12).
narrative_ontology:measurement(fede_tr_t6, federation_membership_obligations__selective_solidarity, theater_ratio, 6, 0.15).
narrative_ontology:measurement(fede_tr_t12, federation_membership_obligations__selective_solidarity, theater_ratio, 12, 0.19).
narrative_ontology:measurement(fede_tr_t18, federation_membership_obligations__selective_solidarity, theater_ratio, 18, 0.23).
narrative_ontology:measurement(fede_tr_t24, federation_membership_obligations__selective_solidarity, theater_ratio, 24, 0.27).
narrative_ontology:measurement(fede_tr_t30, federation_membership_obligations__selective_solidarity, theater_ratio, 30, 0.31).

% Extraction over time
narrative_ontology:measurement(fede_be_t0, federation_membership_obligations__selective_solidarity, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(fede_be_t6, federation_membership_obligations__selective_solidarity, base_extractiveness, 6, 0.39).
narrative_ontology:measurement(fede_be_t12, federation_membership_obligations__selective_solidarity, base_extractiveness, 12, 0.44).
narrative_ontology:measurement(fede_be_t18, federation_membership_obligations__selective_solidarity, base_extractiveness, 18, 0.48).
narrative_ontology:measurement(fede_be_t24, federation_membership_obligations__selective_solidarity, base_extractiveness, 24, 0.52).
narrative_ontology:measurement(fede_be_t30, federation_membership_obligations__selective_solidarity, base_extractiveness, 30, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(fede_su_t0, federation_membership_obligations__selective_solidarity, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(fede_su_t6, federation_membership_obligations__selective_solidarity, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(fede_su_t12, federation_membership_obligations__selective_solidarity, suppression_requirement, 12, 0.46).
narrative_ontology:measurement(fede_su_t18, federation_membership_obligations__selective_solidarity, suppression_requirement, 18, 0.53).
narrative_ontology:measurement(fede_su_t24, federation_membership_obligations__selective_solidarity, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(fede_su_t30, federation_membership_obligations__selective_solidarity, suppression_requirement, 30, 0.61).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership_obligations__selective_solidarity, resource_allocation).
narrative_ontology:affects_constraint(federation_membership_obligations__selective_solidarity, federation_membership_obligations__integration_primary).
narrative_ontology:affects_constraint(federation_membership_obligations__selective_solidarity, federation_membership_obligations__member_sovereignty_primary).

% DUAL FORMULATION NOTE:
% Constraint family: federation_membership_obligations is decomposed into three readings (integration_primary, member_sovereignty_primary, selective_solidarity). This story is the selective_solidarity reading. The readings share the referent (the free movement and welfare coordination arrangement) but author different epsilons because the arrangement extracts differently under each reading: integration_primary treats welfare closure as the extraction and the mobility right as near-zero cost; member_sovereignty_primary treats the mobility right as the extraction imposed on host welfare states; this reading treats the contribution tiering as a coordination/extraction hybrid distributing cost by activity status. Do not average epsilons across the family.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
