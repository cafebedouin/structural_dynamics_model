% ============================================================================
% CONSTRAINT STORY: jewish_territorial_claim__labor_zionism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_territorial_claim__labor_zionism_reading, []).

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
    narrative_ontology:measurement_basis/2,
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
 *   constraint_id: jewish_territorial_claim__labor_zionism_reading
 *   human_readable: Hebrew Labor and Settlement Economy of the Yishuv (Labor Zionist Reading)
 *   domain: political/historical/settler-colonial
 *
 * SUMMARY:
 *   This constraint models the Labor Zionist reading of the Jewish
 *   territorial claim. The claim is not pursued primarily by charter or by an
 *   immediate sovereignty declaration but by building a Jewish working
 *   economy in Mandate Palestine: Hebrew labor in Jewish enterprises, land
 *   purchased into national trust and leased only to Jewish workers, and
 *   labor-movement institutions (the Histadrut's labor exchange, sick fund
 *   and cooperatives; kibbutz and moshav federations; the Haganah) that
 *   became a state-in-waiting. The reading frames this as a socialist
 *   transformation of the Jewish people through productive labor and as
 *   national regeneration. Structurally, the same institutions coordinate a
 *   real national project and extract from Arab labor through exclusion and
 *   land transfer while disciplining their own members. The constraint is one
 *   of four linked readings of the kernel jewish_territorial_claim; epsilon
 *   differs across them because each locates realization in a different
 *   mechanism (diplomatic sovereignty, cultural center, military sovereignty,
 *   labor settlement), and this file authors only its own reading.
 *
 * KEY AGENTS:
 *   - - labor_zionist_leadership: Primary agenda-setter (institutional/constrained) â administers the labor exchange, land leases and party funds
 *   - - jewish_immigrant_workers: Primary beneficiary and disciplined member (moderate/constrained) â receives jobs, wages and welfare; bears collective discipline
 *   - - arab_agricultural_laborers: Primary target (powerless/trapped) â tenants removed from purchased land, excluded from Jewish employment
 *   - - arab_wage_workers: Secondary target (powerless/constrained) â lose seasonal employment in Jewish enterprises
 *   - - jewish_plantation_owners: Coerced employer (powerful/mobile) â compelled to hire higher-wage Jewish workers
 *   - - jewish_national_fund: Land agenda-setter (institutional/constrained) â purchases land as inalienable national property
 *   - - british_mandatory_administration: Sovereign administrator (institutional/constrained) â controls immigration quotas, land registration and policing
 *   - - arab_national_movement: Excluded organized opposition (organized/constrained) â objects but has no seat in the institutions
 *   - - mizrahi_jewish_workers: Internal payer (powerless/constrained) â employed at lower wages inside the Jewish economy
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_territorial_claim__labor_zionism_reading, 0.6).
domain_priors:suppression_score(jewish_territorial_claim__labor_zionism_reading, 0.65).
domain_priors:theater_ratio(jewish_territorial_claim__labor_zionism_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_territorial_claim__labor_zionism_reading, extractiveness, 0.6).
narrative_ontology:constraint_metric(jewish_territorial_claim__labor_zionism_reading, suppression_requirement, 0.65).
narrative_ontology:constraint_metric(jewish_territorial_claim__labor_zionism_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_territorial_claim__labor_zionism_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(jewish_territorial_claim__labor_zionism_reading, resistance, 0.65).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_territorial_claim__labor_zionism_reading, tangled_rope).
narrative_ontology:human_readable(jewish_territorial_claim__labor_zionism_reading, "Hebrew Labor and Settlement Economy of the Yishuv (Labor Zionist Reading)").
narrative_ontology:topic_domain(jewish_territorial_claim__labor_zionism_reading, "political/historical/settler-colonial").

domain_priors:requires_active_enforcement(jewish_territorial_claim__labor_zionism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_territorial_claim__labor_zionism_reading, '28412f6a-f118-441a-baff-d58ab5566272').
narrative_ontology:cs_kernel_codification('28412f6a-f118-441a-baff-d58ab5566272', formalized).
narrative_ontology:cs_authority_grounding('28412f6a-f118-441a-baff-d58ab5566272', practice).
narrative_ontology:cs_interpretation_layer_present('28412f6a-f118-441a-baff-d58ab5566272').
narrative_ontology:cs_reading_relation('28412f6a-f118-441a-baff-d58ab5566272', jewish_territorial_claim__political_zionism_reading, influences).
narrative_ontology:cs_reading_relation('28412f6a-f118-441a-baff-d58ab5566272', jewish_territorial_claim__cultural_zionism_reading, coexists_with).
narrative_ontology:cs_reading_relation('28412f6a-f118-441a-baff-d58ab5566272', jewish_territorial_claim__revisionist_zionism_reading, coexists_with).
narrative_ontology:cs_axiom('28412f6a-f118-441a-baff-d58ab5566272', foundational, labor_settlement_actualizes_territorial_claim).
narrative_ontology:cs_axiom_status(labor_settlement_actualizes_territorial_claim, holdable).
narrative_ontology:cs_axiom_grounding('28412f6a-f118-441a-baff-d58ab5566272', labor_settlement_actualizes_territorial_claim, instrumental).
narrative_ontology:cs_axiom('28412f6a-f118-441a-baff-d58ab5566272', foundational, hebrew_labor_requires_separate_jewish_economy).
narrative_ontology:cs_axiom_status(hebrew_labor_requires_separate_jewish_economy, holdable).
narrative_ontology:cs_axiom_grounding('28412f6a-f118-441a-baff-d58ab5566272', hebrew_labor_requires_separate_jewish_economy, empirically_contingent).
narrative_ontology:cs_axiom('28412f6a-f118-441a-baff-d58ab5566272', secondary, arab_jewish_proletarian_common_interest).
narrative_ontology:cs_axiom_status(arab_jewish_proletarian_common_interest, overridden).
narrative_ontology:cs_axiom_grounding('28412f6a-f118-441a-baff-d58ab5566272', arab_jewish_proletarian_common_interest, empirically_contingent).
narrative_ontology:cs_reference_frame('28412f6a-f118-441a-baff-d58ab5566272', halutz_workers_commonwealth).
narrative_ontology:cs_drift_state('28412f6a-f118-441a-baff-d58ab5566272', post_statehood_liberalization, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('28412f6a-f118-441a-baff-d58ab5566272', '').
narrative_ontology:cs_kernel_id(jewish_territorial_claim__labor_zionism_reading, jewish_territorial_claim).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__labor_zionism_reading, jewish_immigrant_workers).
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__labor_zionism_reading, labor_zionist_leadership).
narrative_ontology:constraint_victim(jewish_territorial_claim__labor_zionism_reading, arab_agricultural_laborers).
narrative_ontology:constraint_victim(jewish_territorial_claim__labor_zionism_reading, arab_wage_workers).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__labor_zionism_reading, jewish_plantation_owners).
narrative_ontology:constraint_victim(jewish_territorial_claim__labor_zionism_reading, jewish_immigrant_workers).
narrative_ontology:constraint_victim(jewish_territorial_claim__labor_zionism_reading, jewish_plantation_owners).
narrative_ontology:constraint_victim(jewish_territorial_claim__labor_zionism_reading, mizrahi_jewish_workers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Sets hiring norms through the Histadrut labor exchange, allocates immigration certificates with the Zionist Executive, administers the sick fund and cooperative enterprises, and negotiates with the Mandate. Collects member dues and political authority. Leaving the project would mean abandoning a movement that defines its members' careers and identities, and the institutions depend on continued immigration and Diaspora finance.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__labor_zionism_reading, labor_zionist_leadership, agenda_setter,
    institutional, generational, constrained, national).

% Arrive from Eastern Europe and receive jobs, wages set above the Arab wage level, health care and a collective identity as builders of the nation. Bear low pay, strike duty and party discipline. Many leave Palestine again; those who stay have few alternative labor markets that value Hebrew labor.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__labor_zionism_reading, jewish_immigrant_workers, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(jewish_territorial_claim__labor_zionism_reading, jewish_immigrant_workers, payer).

% Cultivate land that is sold to the Jewish National Fund; after purchase the tenancy ends and they lose both land and work, with compensation contested and resettlement limited. They have no access to the Jewish labor market and no voice in the institutions that decide the transfer. Their families' livelihood depends on the land.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__labor_zionism_reading, arab_agricultural_laborers, payer,
    powerless, generational, trapped, local).

% Work seasonally in Jewish citrus groves and construction. Hebrew labor campaigns remove them from these jobs; they return to the Arab sector at lower wages or migrate. They have no seat in the labor exchange that allocates the work, and organized Arab labor is suppressed after the 1936 strike.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__labor_zionism_reading, arab_wage_workers, payer,
    powerless, biographical, constrained, regional).

% Own and manage citrus groves and farms. The labor institutions pressure them to hire Jewish workers at higher wages and organize pickets and boycotts when they do not. Their capital is mobile, but the national project they belong to is the reason their property is secure; they resist the wage cost while remaining part of the Yishuv.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__labor_zionism_reading, jewish_plantation_owners, payer,
    powerful, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(jewish_territorial_claim__labor_zionism_reading, jewish_plantation_owners, beneficiary).

% Buys land with Diaspora donations and holds it as inalienable national property, leasing only to Jewish workers. Its rules are the legal backbone of the exclusion: no Arab labor on national land. Its budget depends on donations rather than on the land's return, and its staff are accountable to the Zionist Congress.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__labor_zionism_reading, jewish_national_fund, agenda_setter,
    institutional, generational, constrained, national).

% Administers Palestine under the Mandate, controls immigration quotas (repeatedly restricting them), registers land transfers and polices the country. It tolerates the separate Jewish economy while trying to limit it after Arab protests (1930, 1939). It is constrained by the Balfour commitment, by Arab demands and by its dependence on the Jewish economy's contributions.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__labor_zionism_reading, british_mandatory_administration, agenda_setter,
    institutional, biographical, constrained, national).

% Organizes Palestinian opposition to immigration, land purchase and labor exclusion through a general strike (1936), revolt (1936-39) and petition. It is excluded from the Jewish labor institutions and in practice from the Mandate's policy councils; its revolt is suppressed by the British army with heavy casualties.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__labor_zionism_reading, arab_national_movement, excluded,
    organized, generational, constrained, national).

% Yemeni and Sephardi laborers work in Jewish citrus groves and construction at lower wages than European workers and are pushed out of the best jobs by the Ashkenazi-dominated labor exchange. They are inside the Jewish economy but second-class within it; alternatives are limited by language and by the insecurity of the intercommunal period.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__labor_zionism_reading, mizrahi_jewish_workers, payer,
    powerless, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_territorial_claim__labor_zionism_reading, jewish_immigrant_workers).
narrative_ontology:fixing_cost_class(jewish_territorial_claim__labor_zionism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes immigration absorption and employment for Jewish workers in Palestine, provides mutual aid (health, welfare, strike funds) through the Histadrut, purchases and leases land on behalf of the nation, and coordinates a self-defending national economy with its own language and culture. It solves a real collective-action problem: an immigrant minority without a working class needed jobs, welfare, land and protection to survive and grow.
% TRANSFER_FUNCTION: Moves employment and wage levels from Arab workers to Jewish workers; moves land from private and absentee Arab ownership with tenant cultivators into inalienable Jewish national trust; moves member dues, Diaspora donations and Mandate-granted immigration quotas into labor institutions; and shifts the demographic balance toward a Jewish majority capable of statehood.
% ABSENT_VOICES: Arab workers and tenants had no seat in the institutions that decided hiring, land purchase and immigration; they objected through the Arab national movement (general strike, revolt), which the Mandate suppressed and the Yishuv's militia fought. Organized Palestinian labor is the excluded seat: its voice enters only as opposition, never as negotiation. Religious anti-Zionist Jews and Revisionist Jews also dissented, but they had recognized political channels.
% DISAPPEARANCE_RATIONALE: If the labor-settlement economy vanished in, say, 1930, the Yishuv would remain a plantation-and-donation society dependent on Arab labor, with no Histadrut, no kibbutz network, no labor-based defense force and no Jewish working class; the demographic and institutional preconditions for a Jewish state would be absent and Arab-Jewish relations would be those of employer and employee inside one economy.
% FOUNDING_PROBLEM: The Diaspora occupational structure left Jews without a working class or productive base. Labor Zionists diagnosed that a national home could not absorb mass immigration or defend itself without a Jewish laboring society in Palestine, and that Arab labor in Jewish enterprises would undercut Jewish wages and stall immigration.
% FOUNDING_PROBLEM_CORROBORATION: Labor institutions attest the problem is live, citing absorption and security. Outside the beneficiary set, economic historians note the Yishuv was never self-supporting and depended on capital inflows, and Palestinian and critical Israeli historiography attests that the labor-exclusion function is now historical, since the post-1967 economy re-imported Palestinian and foreign labor. No Arab seat took part in framing the original diagnosis.
narrative_ontology:disappearance_verdict(jewish_territorial_claim__labor_zionism_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_territorial_claim__labor_zionism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_territorial_claim__labor_zionism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_territorial_claim__labor_zionism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_territorial_claim__labor_zionism_reading, 0.6, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_territorial_claim__labor_zionism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_territorial_claim__labor_zionism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_territorial_claim__labor_zionism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.6: the arrangement transfers employment and land from the Arab population to the Jewish collective and disciplines its own workers, while delivering real services (health, employment, defense, Hebrew culture) to members. Suppression 0.65: persistence depends on excluding Arab labor from Jewish enterprises and on land rules that end tenancies, enforced through pickets, hiring policy, the labor exchange and lease conditions. Theater ratio 0.3: the mutual-aid and settlement functions are genuine, but the ideological figure of every Jewish worker as a halutz is partly ceremonial, since much Hebrew labor was performed by Mizrahi Jews at lower wages and Jewish workers also filled supervisory roles. Accessibility collapse 0.5: Arab workers retained the Arab economy as an alternative and Jewish workers had few alternatives, so neither side's options closed completely. Resistance 0.65: Arab national resistance (1929, 1936-39), employer resistance to higher wages, and intra-Jewish ideological opposition. The claimed type is tangled_rope because a genuine coordination function and asymmetric extraction run through the same institutions; the neighboring readings are rope (if exclusion were incidental to coordination) and snare (if the welfare institutions were merely cover). The receipt surface names the immigrant-worker seat because the wage and job transfer is the most concrete gain; fixing cost is prohibitive because the institutions that could remove it are the ones it constitutes, and Mandate attempts to restrict it (1930, 1939) were reversed or overwhelmed. The measurement series runs on one shared grid (1904, 1910, 1920, 1929, 1936, 1939, 1948).
 *
 * PERSPECTIVAL GAP:
 *   From the leadership's seat the arrangement is a redemptive community of labor: mutual aid, employment, defense and culture. From the Arab tenant's seat it is dispossession: land sold and tenancy ended, no entry to the Jewish economy, no voice in the institutions that decide. From the plantation owner's seat it is a coercive wage floor imposed by organized workers. From the Mandate's seat it is an escalating national conflict between two economies, each with its own labor market. From the Mizrahi worker's seat it is second-class inclusion: inside the Jewish economy but outside the European workers' status. The engine computes these divergences from power, exit options and role; they are not authored as classifications.
 *
 * DIRECTIONALITY LOGIC:
 *   jewish_immigrant_workers and labor_zionist_leadership are declared beneficiaries: the first collects jobs, wages and welfare; the second collects dues, authority and institutional growth. arab_agricultural_laborers and arab_wage_workers are declared victims: they lose access to Jewish-sector employment and, for tenants, to the land, with no exit into the institutions that decide. jewish_plantation_owners appear as payers though not as victims: they bear the wage cost but remain inside the benefiting national collective, and their exit (capital mobility) differs structurally from the Arab targets' exit, which is why no explicit directionality override is needed to separate them. british_mandatory_administration and jewish_national_fund are agenda-setters who neither collect the wage transfer nor bear it. mizrahi_jewish_workers are payers inside the beneficiary class, constrained within the same economy.
 *
 * MANDATROPHY ANALYSIS:
 *   The Labor Zionist mandate was to create a Jewish working society. After 1948 the state absorbed settlement and defense functions, the Histadrut became a major employer and health provider, and after 1967 the economy re-imported Palestinian and foreign labor, so Hebrew labor became largely ceremonial. That residue is a piton-shaped question (omega post_statehood_residue), not this constraint: the 1904-1948 arrangement had a live coordination function and live extraction, so classifying it as pure extraction would erase the mutual-aid reality, and classifying it as pure coordination would erase the exclusion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of kernel jewish_territorial_claim: which mechanism realizes the claim? This file instantiates labor_zionism_reading (labor and settlement); siblings instantiate diplomatic sovereignty, cultural center, and military sovereignty.',
    'Comparative analysis across the four linked readings: hold the kernel fixed and vary the realization mechanism; if epsilon does not vary systematically, the decomposition is an artifact of framing.',
    'If the readings are not separable constraints, their epsilon values should collapse into one and the family should be re-authored as a single constraint with an omega; if separable, each reading keeps its own epsilon and classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading identity: one reading of the territorial-claim kernel among four.').

omega_variable(
    coordination_extraction_separability,
    'Are the mutual-aid and employment functions of the labor economy separable from the exclusion of Arab labor?',
    'Compare cases where Jewish employment was organized without formal exclusion (the post-1967 economy re-employed Palestinian labor while keeping national institutions) against cases of exclusion without welfare institutions.',
    'If separable, the exclusion is extraction riding on real coordination and the constraint trends toward snare; if inseparable, part of the measured extraction is the price of the coordination itself and tangled_rope is the ceiling.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether coordination and exclusion are structurally separable in the labor economy.').

omega_variable(
    hebrew_labor_counterfactual,
    'Was economic separation necessary for mass Jewish immigration and settlement, or was it a policy choice among viable alternatives?',
    'Counterfactual economic history: immigration rates, wage differentials and capital inflows under regimes with and without exclusive labor rules.',
    'If separation was necessary for the national project, the extraction is the cost of a coordination that could not otherwise hold; if not, it is avoidable extraction and the Labor Zionist empirical premise fails.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(hebrew_labor_counterfactual, empirical, 'Whether Hebrew labor was a necessary condition for immigration and settlement.').

omega_variable(
    arab_tenant_displacement_accounting,
    'How many Arab tenants were displaced by Jewish national land purchase, and how were they compensated or resettled?',
    'Archival land registries (Ottoman, Mandate) cross-checked against JNF purchase records and tenant claims.',
    'Shifts the magnitude of extraction borne by arab_agricultural_laborers and the balance between land transfer as purchase and as dispossession.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(arab_tenant_displacement_accounting, empirical, 'Accounting for tenant displacement from purchased land.').

omega_variable(
    post_statehood_residue,
    'After statehood, is the labor-exclusion arrangement a theatrical residue (piton) or a live mechanism in a different form?',
    'Track the operative status of Hebrew labor after 1967: employment shares of Palestinian and foreign workers, ceremonial versus operative functions of the Histadrut and settlement institutions.',
    'If atrophied, the post-1948 residue should be authored as a separate piton-shaped constraint in the family rather than folded into this one; if live in another form, this constraint extends past its interval.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(post_statehood_residue, empirical, 'Whether the post-statehood residue is a piton or a transformed live constraint.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_territorial_claim__labor_zionism_reading, 1904, 1948).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(labor_zionism_tr_t1904, jewish_territorial_claim__labor_zionism_reading, theater_ratio, 1904, 0.08).
narrative_ontology:measurement_basis(labor_zionism_tr_t1904, observed).
narrative_ontology:measurement(labor_zionism_tr_t1910, jewish_territorial_claim__labor_zionism_reading, theater_ratio, 1910, 0.1).
narrative_ontology:measurement_basis(labor_zionism_tr_t1910, observed).
narrative_ontology:measurement(labor_zionism_tr_t1920, jewish_territorial_claim__labor_zionism_reading, theater_ratio, 1920, 0.16).
narrative_ontology:measurement_basis(labor_zionism_tr_t1920, observed).
narrative_ontology:measurement(labor_zionism_tr_t1929, jewish_territorial_claim__labor_zionism_reading, theater_ratio, 1929, 0.19).
narrative_ontology:measurement_basis(labor_zionism_tr_t1929, observed).
narrative_ontology:measurement(labor_zionism_tr_t1936, jewish_territorial_claim__labor_zionism_reading, theater_ratio, 1936, 0.24).
narrative_ontology:measurement_basis(labor_zionism_tr_t1936, observed).
narrative_ontology:measurement(labor_zionism_tr_t1939, jewish_territorial_claim__labor_zionism_reading, theater_ratio, 1939, 0.27).
narrative_ontology:measurement_basis(labor_zionism_tr_t1939, observed).
narrative_ontology:measurement(labor_zionism_tr_t1948, jewish_territorial_claim__labor_zionism_reading, theater_ratio, 1948, 0.3).
narrative_ontology:measurement_basis(labor_zionism_tr_t1948, observed).

% Extraction over time
narrative_ontology:measurement(labor_zionism_be_t1904, jewish_territorial_claim__labor_zionism_reading, base_extractiveness, 1904, 0.3).
narrative_ontology:measurement_basis(labor_zionism_be_t1904, observed).
narrative_ontology:measurement(labor_zionism_be_t1910, jewish_territorial_claim__labor_zionism_reading, base_extractiveness, 1910, 0.38).
narrative_ontology:measurement_basis(labor_zionism_be_t1910, observed).
narrative_ontology:measurement(labor_zionism_be_t1920, jewish_territorial_claim__labor_zionism_reading, base_extractiveness, 1920, 0.47).
narrative_ontology:measurement_basis(labor_zionism_be_t1920, observed).
narrative_ontology:measurement(labor_zionism_be_t1929, jewish_territorial_claim__labor_zionism_reading, base_extractiveness, 1929, 0.51).
narrative_ontology:measurement_basis(labor_zionism_be_t1929, observed).
narrative_ontology:measurement(labor_zionism_be_t1936, jewish_territorial_claim__labor_zionism_reading, base_extractiveness, 1936, 0.56).
narrative_ontology:measurement_basis(labor_zionism_be_t1936, observed).
narrative_ontology:measurement(labor_zionism_be_t1939, jewish_territorial_claim__labor_zionism_reading, base_extractiveness, 1939, 0.58).
narrative_ontology:measurement_basis(labor_zionism_be_t1939, observed).
narrative_ontology:measurement(labor_zionism_be_t1948, jewish_territorial_claim__labor_zionism_reading, base_extractiveness, 1948, 0.6).
narrative_ontology:measurement_basis(labor_zionism_be_t1948, observed).

% Suppression requirement over time
narrative_ontology:measurement(labor_zionism_su_t1904, jewish_territorial_claim__labor_zionism_reading, suppression_requirement, 1904, 0.2).
narrative_ontology:measurement_basis(labor_zionism_su_t1904, observed).
narrative_ontology:measurement(labor_zionism_su_t1910, jewish_territorial_claim__labor_zionism_reading, suppression_requirement, 1910, 0.28).
narrative_ontology:measurement_basis(labor_zionism_su_t1910, observed).
narrative_ontology:measurement(labor_zionism_su_t1920, jewish_territorial_claim__labor_zionism_reading, suppression_requirement, 1920, 0.42).
narrative_ontology:measurement_basis(labor_zionism_su_t1920, observed).
narrative_ontology:measurement(labor_zionism_su_t1929, jewish_territorial_claim__labor_zionism_reading, suppression_requirement, 1929, 0.5).
narrative_ontology:measurement_basis(labor_zionism_su_t1929, observed).
narrative_ontology:measurement(labor_zionism_su_t1936, jewish_territorial_claim__labor_zionism_reading, suppression_requirement, 1936, 0.56).
narrative_ontology:measurement_basis(labor_zionism_su_t1936, observed).
narrative_ontology:measurement(labor_zionism_su_t1939, jewish_territorial_claim__labor_zionism_reading, suppression_requirement, 1939, 0.6).
narrative_ontology:measurement_basis(labor_zionism_su_t1939, observed).
narrative_ontology:measurement(labor_zionism_su_t1948, jewish_territorial_claim__labor_zionism_reading, suppression_requirement, 1948, 0.65).
narrative_ontology:measurement_basis(labor_zionism_su_t1948, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_territorial_claim__labor_zionism_reading, resource_allocation).
narrative_ontology:affects_constraint(jewish_territorial_claim__labor_zionism_reading, jewish_territorial_claim__political_zionism_reading).
narrative_ontology:affects_constraint(jewish_territorial_claim__labor_zionism_reading, jewish_territorial_claim__cultural_zionism_reading).
narrative_ontology:affects_constraint(jewish_territorial_claim__labor_zionism_reading, jewish_territorial_claim__revisionist_zionism_reading).

% DUAL FORMULATION NOTE:
% The four readings are one kernel decomposed by realization mechanism (labor settlement, diplomatic sovereignty, cultural center, military sovereignty). Each is authored as a clean epsilon-invariant constraint; the family links let contamination analysis propagate between them. Sibling references appear as short reading ids in reading_relations and as full constraint ids in affects_constraints.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
