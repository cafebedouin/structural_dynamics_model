% ============================================================================
% CONSTRAINT STORY: federation_membership_kernel__welfare_coordination_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_federation_membership_kernel__welfare_coordination_reading, []).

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
 *   constraint_id: federation_membership_kernel__welfare_coordination_reading
 *   human_readable: EU Welfare Coordination and Posted-Worker Enforcement Regime
 *   domain: political_economy/federalism/migration_policy/welfare_state
 *
 * SUMMARY:
 *   Free movement inside the EU is administered less as one welfare state
 *   than as a coordination protocol among many. Coordination regulations
 *   aggregate insurance periods and assign a single applicable legislation
 *   instead of harmonizing benefit levels, while the treaties reserve welfare
 *   design to member states. Alongside this the EU enforces labor standards
 *   against social dumping through the Posted Workers Directive, the
 *   Enforcement Directive, and the European Labour Authority. This reading
 *   holds that the combination is the correct structure of federation
 *   membership: coordination rather than harmonization, with EU-level
 *   protection against cost-competition posting. The structural record shows
 *   the coordination half is genuine and the enforcement half substantially
 *   incomplete: posted workers keep home-state social security for up to 24
 *   months, contribution differentials therefore sustain wage competition,
 *   cabotage checks are weak, sending states bear human-capital costs without
 *   fiscal compensation, and host labor markets absorb posted-worker
 *   undercutting alongside permanent migration. Third-country nationals sit
 *   outside the regime entirely.
 *
 * KEY AGENTS:
 *   - posting_firms: Primary beneficiary (organized/arbitrage) - capture the posting wage and levy differential
 *   - posted_workers: Primary target (moderate/constrained) - bear the levy differential and housing dependence
 *   - host_state_workers: Primary target (organized/constrained) - face wage undercutting in construction, transport, meat processing
 *   - host_state_welfare_institutions: Secondary target (institutional/constrained) - carry benefit claims while contributions stay abroad
 *   - sending_member_states: Secondary target (institutional/constrained) - lose working-age contributors, receive remittances
 *   - permanent_mobile_workers: Secondary beneficiary (moderate/constrained) - portable entitlements, contested benefit access
 *   - receiving_state_labour_inspectorates: Agenda setter and enforcer (organized/constrained)
 *   - eu_coordination_institutions: Agenda setter (institutional/constrained)
 *   - european_court_of_justice: Agenda setter (institutional/constrained)
 *   - third_country_nationals: Excluded (powerless/trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(federation_membership_kernel__welfare_coordination_reading, 0.62).
domain_priors:suppression_score(federation_membership_kernel__welfare_coordination_reading, 0.58).
domain_priors:theater_ratio(federation_membership_kernel__welfare_coordination_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(federation_membership_kernel__welfare_coordination_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(federation_membership_kernel__welfare_coordination_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(federation_membership_kernel__welfare_coordination_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(federation_membership_kernel__welfare_coordination_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(federation_membership_kernel__welfare_coordination_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(federation_membership_kernel__welfare_coordination_reading, tangled_rope).
narrative_ontology:human_readable(federation_membership_kernel__welfare_coordination_reading, "EU Welfare Coordination and Posted-Worker Enforcement Regime").
narrative_ontology:topic_domain(federation_membership_kernel__welfare_coordination_reading, "political_economy/federalism/migration_policy/welfare_state").

domain_priors:requires_active_enforcement(federation_membership_kernel__welfare_coordination_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(federation_membership_kernel__welfare_coordination_reading, '14f085ef-0347-4aff-b600-970f080b17ed').
narrative_ontology:cs_kernel_codification('14f085ef-0347-4aff-b600-970f080b17ed', formalized).
narrative_ontology:cs_authority_grounding('14f085ef-0347-4aff-b600-970f080b17ed', lineage).
narrative_ontology:cs_interpretation_layer_present('14f085ef-0347-4aff-b600-970f080b17ed').
narrative_ontology:cs_reading_relation('14f085ef-0347-4aff-b600-970f080b17ed', federation_membership_kernel__integration_reading, influences).
narrative_ontology:cs_reading_relation('14f085ef-0347-4aff-b600-970f080b17ed', federation_membership_kernel__member_sovereignty_reading, coexists_with).
narrative_ontology:cs_axiom('14f085ef-0347-4aff-b600-970f080b17ed', foundational, welfare_design_remains_member_state_competence).
narrative_ontology:cs_axiom_status(welfare_design_remains_member_state_competence, holdable).
narrative_ontology:cs_axiom_grounding('14f085ef-0347-4aff-b600-970f080b17ed', welfare_design_remains_member_state_competence, conventional).
narrative_ontology:cs_axiom('14f085ef-0347-4aff-b600-970f080b17ed', foundational, coordination_legitimacy_requires_host_state_labour_protection).
narrative_ontology:cs_axiom_status(coordination_legitimacy_requires_host_state_labour_protection, holdable).
narrative_ontology:cs_axiom_grounding('14f085ef-0347-4aff-b600-970f080b17ed', coordination_legitimacy_requires_host_state_labour_protection, instrumental).
narrative_ontology:cs_reference_frame('14f085ef-0347-4aff-b600-970f080b17ed', coordination_not_harmonization_framework).
narrative_ontology:cs_drift_state('14f085ef-0347-4aff-b600-970f080b17ed', post_posted_workers_revision, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('14f085ef-0347-4aff-b600-970f080b17ed', '').
narrative_ontology:cs_kernel_id(federation_membership_kernel__welfare_coordination_reading, federation_membership_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(federation_membership_kernel__welfare_coordination_reading, posting_firms).
narrative_ontology:constraint_beneficiary(federation_membership_kernel__welfare_coordination_reading, permanent_mobile_workers).
narrative_ontology:constraint_victim(federation_membership_kernel__welfare_coordination_reading, posted_workers).
narrative_ontology:constraint_victim(federation_membership_kernel__welfare_coordination_reading, host_state_workers).
narrative_ontology:constraint_victim(federation_membership_kernel__welfare_coordination_reading, sending_member_states).
narrative_ontology:constraint_victim(federation_membership_kernel__welfare_coordination_reading, host_state_welfare_institutions).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(federation_membership_kernel__welfare_coordination_reading, sending_member_states).
narrative_ontology:constraint_victim(federation_membership_kernel__welfare_coordination_reading, permanent_mobile_workers).
narrative_ontology:constraint_vindicates(federation_membership_kernel__welfare_coordination_reading, coordination_not_harmonization_doctrine).
narrative_ontology:constraint_vindicates(federation_membership_kernel__welfare_coordination_reading, member_state_welfare_design_autonomy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Drafts and administers the social security coordination regulations through the Administrative Commission, aggregates insurance periods, determines which state's legislation applies, and operates the electronic exchange of social security information. It frames the regime as removing barriers for workers rather than as allocating a surplus, and it holds no welfare budget of its own to compensate for the posting differentials the same legal order permits.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, eu_coordination_institutions, agenda_setter,
    institutional, generational, constrained, continental).

% Adjudicates the boundary between free movement and national welfare competence. Its case law produced both the portability and equal treatment rights and their limits (economically inactive movers may be denied benefits without a genuine link), constrained host-state collective bargaining remedies in the posting quartet, and later moved back toward host-state enforcement. It holds no stake in the levy differential itself, but its doctrine decides who bears it.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, european_court_of_justice, agenda_setter,
    institutional, generational, constrained, continental).

% Enforce posted-worker declarations, minimum remuneration, and cabotage limits inside the host labor market. They are authorized to check the regime but not to redesign it: they cannot close the 24-month home-state social security retention or restrict free movement. Capacity is thin relative to posting volumes and letterbox registrations, so they prioritize sectors and often depend on union complaints to open cases.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, receiving_state_labour_inspectorates, agenda_setter,
    organized, biographical, constrained, national).

% Pay family benefits, health care, and social assistance under coordination rules to movers and to posted workers' family members while contribution revenue for posted workers stays in the home state scheme for up to 24 months. They also administer the habitual residence and genuine link tests that the Court permits. Their exposure is real, but its magnitude is disputed: fiscal studies of mobile EU citizens show net contributions in many member states.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, host_state_welfare_institutions, payer,
    institutional, generational, constrained, national).

% Provide services across borders by employing workers in one member state and deploying them in another. They capture the difference between home-state and host-state contribution costs and between the posted wage and the host collectively bargained wage; the home-state retention rule and uneven cabotage checks are the mechanism. They can relocate, restructure into letterbox entities, or shift sectors faster than inspectorates can follow.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, posting_firms, beneficiary,
    organized, biographical, arbitrage, continental).

% Work in a host state while formally employed in the home state system. They often earn above home-market wages but below host-market wages, depend on the posting firm for housing and transport, and have limited individual standing against it; the levy differential that profits the firm is measured against their wage. Exit is real but costly: seek direct host employment against language and credential barriers, or return home.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, posted_workers, payer,
    moderate, biographical, constrained, continental).

% Work in construction, road transport, shipbuilding, meat processing, and care, where posted labor is concentrated. They face wage and standard pressure from posted workers and from permanent migrants at the lower end of the labor market, while their unions pursue complaints that inspectorates cannot. They are organized but constrained: their collective bargaining is bounded by the Court's reading of economic freedoms.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, host_state_workers, payer,
    organized, biographical, constrained, national).

% Export labor while remaining responsible for the social security of workers abroad. They receive substantial remittances and relieve unemployment liabilities, but lose working-age contributors, care workers, and tax base, and no receiving state compensates them; their insurance funds also carry posted workers whose host-state contributions are deferred for up to 24 months.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, sending_member_states, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(federation_membership_kernel__welfare_coordination_reading, sending_member_states, beneficiary).

% Have exercised movement rights and settled in a host state, claiming equal treatment for benefits while facing residence tests and political hostility. They are the empirical object of the welfare magnet controversy: their claims are portable and lawful, the fiscal evidence mostly shows net contribution, and yet the fear of them shapes the regime more than their actual claims do.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, permanent_mobile_workers, beneficiary,
    moderate, biographical, constrained, continental).
narrative_ontology:stakeholder_secondary_role(federation_membership_kernel__welfare_coordination_reading, permanent_mobile_workers, payer).

% Live and work in the same states but outside the EU coordination regime; their portability and labor mobility are governed by bilateral agreements, visa regimes, and employer sponsorship. They bear worse conditions than posted workers for the same work and would object that the mobility the regime protects is a citizenship privilege. They are not present in the coordination negotiations.
narrative_ontology:constraint_stakeholder(federation_membership_kernel__welfare_coordination_reading, third_country_nationals, excluded,
    powerless, biographical, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(federation_membership_kernel__welfare_coordination_reading, posting_firms).
narrative_ontology:fixing_cost_class(federation_membership_kernel__welfare_coordination_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Makes social security entitlements portable across member states so a worker who moves does not lose pension rights, health coverage, or unemployment insurance, and so an employer is not double-charged contributions for work spanning borders; a single applicable-legislation rule replaces twenty-seven bilateral negotiations.
% TRANSFER_FUNCTION: Moves social contributions, wages, and benefit entitlements across borders: contribution revenue from posted workers stays in home-state funds while their labor is consumed in host labor markets; wage margin moves from host-state wage floors to posting firms; remittances move from host labor markets back to sending-state households.
% ABSENT_VOICES: Third-country nationals outside the coordination regime would object that the mobility protected here is a citizenship privilege; posted workers without collective representation or effective access to inspectorates would object that their consent is structured by housing and transport dependence; sending-state care workers' dependents are absent from the fiscal-compensation debate. None of these seats sits in the Administrative Commission.
% DISAPPEARANCE_RATIONALE: If the coordination regime vanished overnight, millions of cross-border pension, health, and unemployment claims would lapse, posted workers would face double contribution liability, and member states would have to rebuild bilateral agreements; labor mobility in the single market would contract sharply and host-state welfare administrations would lose the administrative machinery they rely on for claims from movers.
% FOUNDING_PROBLEM: Fragmented national social security systems punished workers for moving across borders, with lost pension rights, double contributions, and uninsurable health coverage, and they blocked cross-border service provision.
% FOUNDING_PROBLEM_CORROBORATION: The Commission and the Administrative Commission attest the portability problem as still live. Host-state unions, national labor inspectorates' enforcement statistics, and independent posting microdata researchers attest that portability is largely solved while the posting regime has become a wage-competition channel. Sending-state governments attest the uncompensated loss of workers. The posting firms are the only seat asserting both that the arrangement is coordination and that no further correction is needed.
narrative_ontology:disappearance_verdict(federation_membership_kernel__welfare_coordination_reading, world_rearranges).
narrative_ontology:founding_problem_status(federation_membership_kernel__welfare_coordination_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(federation_membership_kernel__welfare_coordination_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(federation_membership_kernel__welfare_coordination_reading, 'none', 1).
narrative_ontology:epsilon_provenance(federation_membership_kernel__welfare_coordination_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(federation_membership_kernel__welfare_coordination_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(federation_membership_kernel__welfare_coordination_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(federation_membership_kernel__welfare_coordination_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.62: extraction is substantial but not dominant. The coordination function is genuine - pension aggregation, health coverage, and single-state competence solve a real collective-action problem and are used by millions - while the extraction concentrates in the posting component, where home-state retention plus weak cabotage enforcement converts a coordination device into a cost-competition channel measured against host wages. Suppression 0.58: the regime does not need coercion against workers, who accept posting voluntarily, but it rests on a legal architecture that neither individual workers nor host states can amend, since treaty revision requires unanimity. Accessibility collapse 0.50: alternatives persist at national level through welfare design autonomy, residence tests, and bilateral agreements, and through exit into host employment, so the constraint is not seamless. Resistance 0.60: host unions, several member states, and political movements contest it, and the 2018 revision plus the Labour Authority are partial institutional responses. Theater 0.45: enforcement exists but is disproportionate to the declared anti-dumping objective - the Authority coordinates rather than enforces, and the social security retention has not been revised. The temporal series runs on one shared grid (2004, 2008, 2012, 2016, 2020, 2024) so all three metrics are authored at every point: extraction rises with the post-enlargement posting boom and the posting quartet, theater rises as enforcement institutions multiply without closing the differential, and suppression requirement rises as the legal architecture hardens. The trajectory is monotonic rather than cyclical, so no full-cycle series is authored.
 *
 * PERSPECTIVAL GAP:
 *   From the EU institutions' seat this is coordination: double contributions are removed, national solidarity preserved, and anti-dumping rules are the corrective. From posting firms' seat it is a legally protected arbitrage. From posted workers' seat it is mixed: real portability gains and real dependence. From host workers' seat it is enforced wage competition. From sending states' seat it is uncompensated labor export. From host welfare institutions' seat it is cost without matching revenue. The engine computes each seat from the same structural data; the divergence is the measurement, not an inconsistency.
 *
 * DIRECTIONALITY LOGIC:
 *   posting_firms are declared beneficiaries with arbitrage-grade exit, so d sits near the beneficiary end. posted_workers, host_state_workers, sending_member_states, and host_state_welfare_institutions are declared victims: posted workers are constrained rather than trapped because host employment remains an exit, so their d is high but below full target; host workers are organized yet constrained by the Court's doctrine, keeping their d high; sending states cannot exit the union and remittances pull them toward the middle; host welfare institutions bear diffuse claims with contested magnitude. permanent_mobile_workers are beneficiaries with constrained exit, placing them nearer the middle. third_country_nationals are excluded from the regime rather than coordinated or extracted by it, so they sit outside the derivation instead of at either endpoint.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the posting component is coordination or extraction. A pure-extraction reading would have to deny the portability function, but pension and health coordination is used by millions and would be rebuilt if removed, so that half is not cover. A pure-coordination reading would have to deny that the levy differential is a designed feature benefiting identifiable firms, but the retention rule is a rule rather than an accident and its incidence is measurable. Tangled rope holds both: the same regulation that makes entitlements portable makes labor cheaper to post. Mandatrophy is present specifically in the enforcement half, where the anti-dumping mandate is declared, thinly funded, and partly performed while the differential persists. That is why the founding problem status is contested: portability is solved and dumping is not.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the welfare_coordination_reading diverge structurally from the integration_reading and the member_sovereignty_reading of federation_membership_kernel?',
    'Compile the sibling readings from the same kernel manifest and compare their structural data: the scope of equal treatment, the standing of national welfare competence, and the membership of the victim set (posted workers, economically inactive movers, third-country nationals).',
    'If the siblings locate the disagreement at equal-treatment scope rather than at welfare competence, this reading''s beneficiary and victim split converges toward the integration reading''s and its extractiveness falls.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement across the three declared readings.').

omega_variable(
    social_security_exemption_incidence,
    'Is the 24-month home-state social security retention for posted workers genuine coordination or a cost-competition channel, and who bears its incidence?',
    'Match posting declarations to contribution records: compare home and host levy totals, posted wages against host collective wages, and firm margins across member-state pairs; test whether wages adjust to capture the differential or the firm retains it.',
    'If the firm retains the differential, extractiveness rises and the posting component moves toward pure extraction; if wages absorb it, the worker is the coordination beneficiary and extractiveness falls.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(social_security_exemption_incidence, empirical, 'Incidence of the home-state social security retention for posted workers.').

omega_variable(
    welfare_magnet_empirics,
    'Do permanently mobile EU citizens draw disproportionately on host welfare benefits relative to the contributions they make?',
    'Fiscal-incidence studies of mobile EU citizens across member states, adjusted for age structure and employment, with benefit-category breakdowns for family benefits, social assistance, and health care.',
    'If movers are net contributors, host_state_welfare_institutions should leave the victim set and the member_sovereignty_reading''s exclusion premise loses empirical support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(welfare_magnet_empirics, empirical, 'Fiscal incidence of permanent intra-EU movers on host welfare systems.').

omega_variable(
    sending_state_fiscal_incidence,
    'Do sending member states net-lose through human capital, tax base, and care capacity, or net-gain through remittances and reduced unemployment liability?',
    'Set remittance and national-accounts data against public education and health expenditure on emigrants, plus insurance records of posted workers retained in home schemes.',
    'Determines whether sending_member_states sits on the beneficiary or the victim side of the directionality derivation; a net gain would flip their directionality.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sending_state_fiscal_incidence, empirical, 'Net fiscal position of labor-exporting member states under free movement.').

omega_variable(
    anti_dumping_enforcement_effectiveness,
    'Is the anti-social-dumping machinery materially compressing the posting wage differential, or is it performative maintenance?',
    'Sector-level posting data before and after the revision''s transposition, comparing posted wages to host collective wages in construction, transport, and meat processing, alongside inspection outcomes and complaint volumes.',
    'If enforcement is performative, theater ratio rises and the enforcement component approaches inert maintenance; if it compresses the differential, the constraint moves toward genuine coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(anti_dumping_enforcement_effectiveness, empirical, 'Effectiveness of EU anti-dumping enforcement on posted-worker wages.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(federation_membership_kernel__welfare_coordination_reading, 2004, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(fede_tr_t2004, federation_membership_kernel__welfare_coordination_reading, theater_ratio, 2004, 0.2).
narrative_ontology:measurement(fede_tr_t2008, federation_membership_kernel__welfare_coordination_reading, theater_ratio, 2008, 0.26).
narrative_ontology:measurement(fede_tr_t2012, federation_membership_kernel__welfare_coordination_reading, theater_ratio, 2012, 0.31).
narrative_ontology:measurement(fede_tr_t2016, federation_membership_kernel__welfare_coordination_reading, theater_ratio, 2016, 0.36).
narrative_ontology:measurement(fede_tr_t2020, federation_membership_kernel__welfare_coordination_reading, theater_ratio, 2020, 0.41).
narrative_ontology:measurement(fede_tr_t2024, federation_membership_kernel__welfare_coordination_reading, theater_ratio, 2024, 0.45).

% Extraction over time
narrative_ontology:measurement(fede_be_t2004, federation_membership_kernel__welfare_coordination_reading, base_extractiveness, 2004, 0.45).
narrative_ontology:measurement(fede_be_t2008, federation_membership_kernel__welfare_coordination_reading, base_extractiveness, 2008, 0.51).
narrative_ontology:measurement(fede_be_t2012, federation_membership_kernel__welfare_coordination_reading, base_extractiveness, 2012, 0.54).
narrative_ontology:measurement(fede_be_t2016, federation_membership_kernel__welfare_coordination_reading, base_extractiveness, 2016, 0.57).
narrative_ontology:measurement(fede_be_t2020, federation_membership_kernel__welfare_coordination_reading, base_extractiveness, 2020, 0.6).
narrative_ontology:measurement(fede_be_t2024, federation_membership_kernel__welfare_coordination_reading, base_extractiveness, 2024, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(fede_su_t2004, federation_membership_kernel__welfare_coordination_reading, suppression_requirement, 2004, 0.34).
narrative_ontology:measurement(fede_su_t2008, federation_membership_kernel__welfare_coordination_reading, suppression_requirement, 2008, 0.39).
narrative_ontology:measurement(fede_su_t2012, federation_membership_kernel__welfare_coordination_reading, suppression_requirement, 2012, 0.44).
narrative_ontology:measurement(fede_su_t2016, federation_membership_kernel__welfare_coordination_reading, suppression_requirement, 2016, 0.49).
narrative_ontology:measurement(fede_su_t2020, federation_membership_kernel__welfare_coordination_reading, suppression_requirement, 2020, 0.54).
narrative_ontology:measurement(fede_su_t2024, federation_membership_kernel__welfare_coordination_reading, suppression_requirement, 2024, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(federation_membership_kernel__welfare_coordination_reading, resource_allocation).
narrative_ontology:affects_constraint(federation_membership_kernel__welfare_coordination_reading, federation_membership_kernel__integration_reading).
narrative_ontology:affects_constraint(federation_membership_kernel__welfare_coordination_reading, federation_membership_kernel__member_sovereignty_reading).

% DUAL FORMULATION NOTE:
% One of three readings of federation_membership_kernel. The readings share actors and legal materials but not extractiveness: this reading locates the surplus in posting cost competition over a genuine portability function, the integration reading locates it in incomplete equal treatment, and the member sovereignty reading locates it in welfare-system capacity and exclusion of inactive movers. Each is compiled as its own constraint with its own beneficiary and victim set.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
