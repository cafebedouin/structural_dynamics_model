% ============================================================================
% CONSTRAINT STORY: jewish_sovereignty_palestine__cultural_zionist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_sovereignty_palestine__cultural_zionist_reading, []).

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
 *   constraint_id: jewish_sovereignty_palestine__cultural_zionist_reading
 *   human_readable: Hebrew Cultural Centre in Palestine (Cultural Zionist Reading)
 *   domain: political_philosophy/nationalism_studies/postcolonial_theory
 *
 * SUMMARY:
 *   This is the cultural Zionist reading of the Jewish sovereignty kernel:
 *   the claim, associated with Ahad Ha'am's 'spiritual center', with Buber's
 *   and Magnes's binationalism, and with the Hebrew cultural institutions
 *   (the language committee, the school system, the Hebrew University), that
 *   what a people needs in the Land of Israel is a center of cultural renewal
 *   rather than a sovereign majority state. The arrangement is real and
 *   productive: Hebrew became a spoken vernacular and a public culture was
 *   built. It is also financed by national capital, sited on purchased land,
 *   staffed through a Hebrew-only labor norm, and after 1948 absorbed into a
 *   state apparatus. The reading's own claim is low extractiveness ('cultural
 *   presence does not require displacement'); the metrics authored here
 *   record what I take to be descriptively true of the arrangement's
 *   operation, which is that its extractiveness rose with its institutional
 *   success and peaked when it became state culture. The claim and the
 *   metrics are independent authored facts. Time points index c. 1900, 1925,
 *   1950, 1975, 2000, and 2025.
 *
 * KEY AGENTS:
 *   - hebrew_cultural_producers: Primary beneficiary (moderate/constrained) â collect audience, employment, and canon
 *   - diaspora_philanthropic_networks: Beneficiary at a distance (powerful/mobile) â fund the institutions, collect continuity and standing
 *   - jewish_national_institutions: Agenda setter with beneficiary secondary role (institutional/constrained) â allocate funds, hold land, convert culture into political capacity
 *   - palestinian_tenant_farmers: Target (powerless/trapped) â lose cultivation rights on purchased land
 *   - arab_workers_excluded_from_jewish_labor: Target (powerless/trapped) â closed out of the Jewish wage sector
 *   - mizrahi_immigrant_communities: Target of cultural absorption (moderate/constrained) â receive Hebrew literacy, surrender liturgical and linguistic forms
 *   - brit_shalom_binationalists: Excluded (moderate/constrained) â hold the shared-space program the institutions declined
 *   - palestinian_arab_intellectuals: Excluded (moderate/constrained) â would contest the shared-space description, absent from the institutions
 *   - british_mandate_authorities: Analytical observer (institutional/analytical) â regulate the legal environment, record from outside all seats
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_sovereignty_palestine__cultural_zionist_reading, 0.4).
domain_priors:suppression_score(jewish_sovereignty_palestine__cultural_zionist_reading, 0.35).
domain_priors:theater_ratio(jewish_sovereignty_palestine__cultural_zionist_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__cultural_zionist_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__cultural_zionist_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__cultural_zionist_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__cultural_zionist_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__cultural_zionist_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_sovereignty_palestine__cultural_zionist_reading, tangled_rope).
narrative_ontology:human_readable(jewish_sovereignty_palestine__cultural_zionist_reading, "Hebrew Cultural Centre in Palestine (Cultural Zionist Reading)").
narrative_ontology:topic_domain(jewish_sovereignty_palestine__cultural_zionist_reading, "political_philosophy/nationalism_studies/postcolonial_theory").

domain_priors:requires_active_enforcement(jewish_sovereignty_palestine__cultural_zionist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_sovereignty_palestine__cultural_zionist_reading, 'a6db7eb5-d0f3-422b-beb0-608581cf1cc2').
narrative_ontology:cs_kernel_codification('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', distributed).
narrative_ontology:cs_authority_grounding('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', lineage).
narrative_ontology:cs_interpretation_layer_present('a6db7eb5-d0f3-422b-beb0-608581cf1cc2').
narrative_ontology:cs_reading_relation('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', jewish_sovereignty_palestine__liberal_nationalist_reading, influences).
narrative_ontology:cs_reading_relation('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', jewish_sovereignty_palestine__religious_zionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', jewish_sovereignty_palestine__settler_colonial_reading, influences).
narrative_ontology:cs_reading_relation('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', jewish_sovereignty_palestine__post_zionist_reading, coexists_with).
narrative_ontology:cs_axiom('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', foundational, cultural_renewal_is_the_national_core).
narrative_ontology:cs_axiom_status(cultural_renewal_is_the_national_core, holdable).
narrative_ontology:cs_axiom_grounding('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', cultural_renewal_is_the_national_core, instrumental).
narrative_ontology:cs_axiom('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', foundational, binational_partnership_constitutes_the_center).
narrative_ontology:cs_axiom_status(binational_partnership_constitutes_the_center, holdable).
narrative_ontology:cs_axiom_grounding('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', binational_partnership_constitutes_the_center, deontological).
narrative_ontology:cs_reference_frame('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', cultural_center_without_sovereignty).
narrative_ontology:cs_drift_state('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', post_statehood_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a6db7eb5-d0f3-422b-beb0-608581cf1cc2', '').
narrative_ontology:cs_kernel_id(jewish_sovereignty_palestine__cultural_zionist_reading, jewish_sovereignty_palestine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__cultural_zionist_reading, hebrew_cultural_producers).
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__cultural_zionist_reading, diaspora_philanthropic_networks).
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__cultural_zionist_reading, jewish_national_institutions).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__cultural_zionist_reading, palestinian_tenant_farmers).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__cultural_zionist_reading, arab_workers_excluded_from_jewish_labor).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__cultural_zionist_reading, mizrahi_immigrant_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writers, teachers, lexicographers, and scholars who staff the Hebrew schools, the language committee, the press, and the university. The institutional network gives them employment, an audience, and a canon to work in. Their exit is real but costly: a poet could write in Yiddish, German, or Arabic, but the national institutions are the main patron of Hebrew letters, so leaving means losing the readership the project built.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__cultural_zionist_reading, hebrew_cultural_producers, beneficiary,
    moderate, biographical, constrained, national).

% Donors and fundraising bodies in Europe and North America that underwrite the university, the schools, and land purchase. They gain cultural continuity, communal standing, and a share in a center they do not have to inhabit. They can redirect their money to other Jewish causes, to other charities, or to nothing at all, which is what separates their position from everyone who lives inside the arrangement.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__cultural_zionist_reading, diaspora_philanthropic_networks, beneficiary,
    powerful, generational, mobile, global).

% The Zionist Organization, the Jewish Agency, the Jewish National Fund, the Hebrew University administration, and the Va'ad Leumi. They allocate the funds, purchase and hold the land, appoint the teachers, and decide which cultural enterprises count as national. They collect legitimacy from the center's success and convert it into political standing. Exit would mean dissolving the project they were built to run.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__cultural_zionist_reading, jewish_national_institutions, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(jewish_sovereignty_palestine__cultural_zionist_reading, jewish_national_institutions, beneficiary).

% Cultivators on land sold to the national funds by absentee or urban owners. When the title changes, their right to work the soil is contested or ended, and part of the money that bought the land came from cultural philanthropy. Their alternatives are eviction, sharecropping elsewhere, or seasonal labor in other people's groves. They have no voice in the institutions that spend the funds.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__cultural_zionist_reading, palestinian_tenant_farmers, payer,
    powerless, biographical, trapped, local).

% Wage laborers in the towns, ports, and citrus groves who are pushed out of the Jewish sector by the campaign for Hebrew labor and by the Hebrew-only hiring norms enforced through the labor federation. The cultural center's self-understanding as a closed national community is enacted in hiring halls. Their exit is migration or dependence on an Arab economy pressed by the same land market.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__cultural_zionist_reading, arab_workers_excluded_from_jewish_labor, payer,
    powerless, biographical, trapped, regional).

% Immigrants from Yemen, Iraq, Morocco, and elsewhere who arrive into a cultural apparatus whose canon, curriculum, and pronunciation are Ashkenazi. Their children receive Hebrew literacy and citizenship, and are asked to surrender Arabic, Ladino, or Judeo-Aramaic liturgical forms in the process. Communal organization gives them some leverage, but the institutions that credential them are not theirs.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__cultural_zionist_reading, mizrahi_immigrant_communities, payer,
    moderate, biographical, constrained, national).

% Buber, Magnes, and the Brit Shalom circle, who argue that the center can be legitimate only as a shared binational society. They work inside the cultural institutions but lose every decisive argument over immigration, land, and labor. Their program would have changed who the center's beneficiaries were; the institutions declined the change.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__cultural_zionist_reading, brit_shalom_binationalists, excluded,
    moderate, biographical, constrained, national).

% Educated Palestinians, journalists, and officials who engage the Zionist project politically and, rarely, culturally. They would contest the description of the center as a shared cultural space; they are not admitted to the institutions' deliberations, and the Hebrew cultural project has almost no Arabic interlocutors inside it.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__cultural_zionist_reading, palestinian_arab_intellectuals, excluded,
    moderate, biographical, constrained, regional).

% The Mandate administration, which licenses the university, regulates land transfers and immigration, and issues the ordinances within which the cultural institutions operate. It neither funds the Hebrew center nor lives under it, but its quotas and commissions shape what the institutions can become, and its reports are among the few records written from outside all the contending seats.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__cultural_zionist_reading, british_mandate_authorities, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_sovereignty_palestine__cultural_zionist_reading, jewish_national_institutions).
narrative_ontology:fixing_cost_class(jewish_sovereignty_palestine__cultural_zionist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Creates and maintains a shared vernacular and a transmissible public culture for a dispersed people that had no common spoken language: standardizing Hebrew, building a school system and a university, and producing a canon that could be taught across generations and continents.
% TRANSFER_FUNCTION: Moves philanthropic capital from diaspora donors into national institutions in Palestine, which convert it into land, buildings, salaries, and cultural authority; and, through the land market and the Hebrew-labor norm, moves cultivation rights and wage positions from Palestinian tenants and workers to the Jewish national sector.
% ABSENT_VOICES: Palestinian tenants, Arab workers, and Arab intellectuals, who would contest the framing of the center as shared space and who hold no seat in the institutions that spend the funds; Yiddish, Ladino, and Judeo-Arabic speakers inside the Jewish community whose idioms were subordinated to Hebrew; and the binationalists who were present but defeated.
% DISAPPEARANCE_RATIONALE: Hebrew as a spoken language, the university, the school system, and the publishing industry all rest on these institutions; if they vanished overnight, Jewish cultural transmission in Israel and much of the diaspora would lose its infrastructure, and the land and labor arrangements financed alongside them would be thrown open. The sovereignty structure would not vanish with them, which is exactly the asymmetry the cultural reading names.
% FOUNDING_PROBLEM: A dispersed people without a shared vernacular was losing the means of cultural transmission to assimilation and to the fragmentation of its several languages; cultural Zionists proposed a spiritual center in Palestine that would renew Jewish civilization without needing a state or a demographic majority.
% FOUNDING_PROBLEM_CORROBORATION: Hebrew literary historians outside the beneficiary institutions attest that the transmission problem was substantially solved by the revival itself; Palestinian and postcolonial historians attest that the 'cultural center' framing understated the land and labor dispossession that financed it; Ahad Ha'am, writing from within the movement but not from the institutions' beneficiary seat, warned after his 1891 visit that the settlers would become masters and that the culture would be corrupted; Buber and Magnes pressed the binational reading that the institutions declined.
narrative_ontology:disappearance_verdict(jewish_sovereignty_palestine__cultural_zionist_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_sovereignty_palestine__cultural_zionist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_sovereignty_palestine__cultural_zionist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_sovereignty_palestine__cultural_zionist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_sovereignty_palestine__cultural_zionist_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_sovereignty_palestine__cultural_zionist_reading_tests).
:- end_tests(jewish_sovereignty_palestine__cultural_zionist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.40: the cultural institutions transfer real goods, since philanthropic capital becomes land and buildings, land purchase ends tenants' cultivation, and the Hebrew labor norm closes wage positions. None of it is pure culture and little of it is pure expropriation, so I place it above the coordination floor and below the sovereignty project's own figure, because the cultural goods are genuinely produced and consumed while the dispossession is mediated through markets, title, and hiring. Suppression 0.35: coercion runs through institutional gatekeeping (funding, hiring, language norm) rather than police power, hardening after 1948 when the state's cultural apparatus took over the institutions. The suppression series rises to 0.55 at statehood and decays as enforcement became bureaucratic rather than mobilizational. Theater 0.38: the cultural function is real, since the vernacular exists, but 'spiritual center' language does increasing legitimating work as the institutions become state institutions; the share is substantial, not dominant. Accessibility collapse 0.45: alternatives existed and were live (binationalism, diaspora autonomism, Yiddish and Arabic cultural paths, Orthodox non-Zionism); they were defeated rather than erased. Resistance 0.45: from Palestinian tenants and workers, Arab intellectuals, Yiddishists and Orthodox communities, and the binationalists inside the movement. The extractiveness series rises steeply through the Mandate decades and at statehood, then declines slightly as the cultural institutions professionalized and as the sovereignty structure rather than the cultural apparatus carried the dispossession.
 *
 * PERSPECTIVAL GAP:
 *   From the donors' and producers' seat the arrangement is a renaissance: a language recovered, a canon created, a university opened. From the tenants' seat it is a land market with a philanthropic engine, since the money that endows the university also buys the field they farm. From the national institutions' seat it is infrastructure whose success is measured in political capacity. From the Mizrahi immigrants' seat it is a school that gives literacy and takes a liturgy. From the binationalists' seat it is a promise repeatedly deferred. The engine computes these seats separately from the same structural data; the divergence is the finding.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the low-d end: cultural producers collect employment and audience, diaspora networks collect continuity and standing while remaining geographically outside the arrangement, and national institutions collect legitimacy while holding the assets. Victims sit near the high-d end: tenant farmers and excluded Arab workers bear the land and labor costs with trapped exit, and Mizrahi communities bear the cultural costs with constrained exit. Binationalists and Arab intellectuals are excluded rather than targeted, coordinated into neither the benefits nor the direct costs, which is why they are authored as excluded seats rather than as victims. The Mandate authorities are analytical: institutional power over the legal environment without a position inside the transfer.
 *
 * MANDATROPHY ANALYSIS:
 *   The cultural center's founding mandate was transmission, and that mandate was substantially achieved: Hebrew is spoken and the institutions are entrenched. What did not survive is the specific mandate distinguishing this reading from its siblings, that the center would not need sovereignty. After 1948 the institutions became state culture, and 'spiritual center' language does legitimating work in the diaspora while the operative center is a state. Reading the arrangement as tangled rope rather than pure rope keeps the real coordination achievement in view; reading it as tangled rope rather than snare keeps in view that the cultural goods are not merely cover. Whether the post-1948 phase is better read as a degraded institutional form is exactly what the theatricality omega is for: the theater ratio of 0.38 is too low to support that reading on its own, but the question is genuine.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    culture_sovereignty_separability,
    'Can the Hebrew cultural center persist, or have persisted, without the sovereignty structure that financed and protected it?',
    'Natural experiments in diaspora Hebrew culture, in pre-1948 binational institutions, and in comparison with other stateless cultural revivals (Yiddish secular culture, the Greek and Arabic revivals).',
    'If separable, the reading''s low-extractiveness claim is structurally sound and the arrangement is closer to coordination; if inseparable, the cultural project is soft infrastructure for the sovereignty project and the reading''s self-description is cover.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(culture_sovereignty_separability, empirical, 'Whether the cultural coordination function is separable from the sovereignty project.').

omega_variable(
    kernel_reading_location_of_disagreement,
    'This constraint is one reading of the kernel jewish_sovereignty_palestine: is the disagreement with its siblings located in whether sovereignty is necessary, in whether the project is a displacement regime, in whether it is theologically grounded, or in whether the national frame is superseded?',
    'Family-level comparison of the five readings'' structural data (victim sets, beneficiaries, extractiveness) rather than their rhetoric: readings sharing a victim set but differing in extractiveness disagree about assessment, while readings with different victim sets disagree about the object.',
    'If the readings disagree only about assessment, the kernel is one constraint with several readings and the differences are measurement spread; if they disagree about the object, the kernel decomposes into structurally distinct constraints and cross-reading comparison must be qualified.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_location_of_disagreement, conceptual, 'Committer structure: what this reading takes the kernel to be, and what the sibling readings would change.').

omega_variable(
    enforcement_origin,
    'Is the arrangement''s active enforcement (Hebrew-only hiring, language norms, land purchase) intrinsic to the cultural project, or imported from the sovereignty project growing alongside it?',
    'Comparative cases of cultural revivals without territorial concentration, and of cultural institutions operating without a parallel sovereignty project.',
    'If imported, the extractiveness is contingent and the arrangement could be reorganized as shared space; if intrinsic, cultural monopoly belongs to the cultural project itself and the reading''s low-extractiveness claim fails.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_origin, conceptual, 'Whether the coercion belongs to the culture or to the state project.').

omega_variable(
    theater_of_the_spiritual_center,
    'How much of the ''spiritual center'' language is performative legitimation for a state cultural apparatus rather than a functioning cultural program?',
    'Audit of where institutional budgets go (diaspora Hebrew culture versus state ceremony) and comparison of the rhetoric against the actual curriculum and publications.',
    'High theatricality would indicate a degraded institutional form; low theatricality would support the reading''s claim that the cultural function is real and ongoing.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(theater_of_the_spiritual_center, empirical, 'Performative versus functional content of the spiritual-center claim.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_sovereignty_palestine__cultural_zionist_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t0, jewish_sovereignty_palestine__cultural_zionist_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(jewi_tr_t20, jewish_sovereignty_palestine__cultural_zionist_reading, theater_ratio, 20, 0.2).
narrative_ontology:measurement(jewi_tr_t40, jewish_sovereignty_palestine__cultural_zionist_reading, theater_ratio, 40, 0.35).
narrative_ontology:measurement(jewi_tr_t60, jewish_sovereignty_palestine__cultural_zionist_reading, theater_ratio, 60, 0.45).
narrative_ontology:measurement(jewi_tr_t80, jewish_sovereignty_palestine__cultural_zionist_reading, theater_ratio, 80, 0.4).
narrative_ontology:measurement(jewi_tr_t100, jewish_sovereignty_palestine__cultural_zionist_reading, theater_ratio, 100, 0.38).

% Extraction over time
narrative_ontology:measurement(jewi_be_t0, jewish_sovereignty_palestine__cultural_zionist_reading, base_extractiveness, 0, 0.15).
narrative_ontology:measurement(jewi_be_t20, jewish_sovereignty_palestine__cultural_zionist_reading, base_extractiveness, 20, 0.28).
narrative_ontology:measurement(jewi_be_t40, jewish_sovereignty_palestine__cultural_zionist_reading, base_extractiveness, 40, 0.45).
narrative_ontology:measurement(jewi_be_t60, jewish_sovereignty_palestine__cultural_zionist_reading, base_extractiveness, 60, 0.48).
narrative_ontology:measurement(jewi_be_t80, jewish_sovereignty_palestine__cultural_zionist_reading, base_extractiveness, 80, 0.43).
narrative_ontology:measurement(jewi_be_t100, jewish_sovereignty_palestine__cultural_zionist_reading, base_extractiveness, 100, 0.4).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t0, jewish_sovereignty_palestine__cultural_zionist_reading, suppression_requirement, 0, 0.1).
narrative_ontology:measurement(jewi_su_t20, jewish_sovereignty_palestine__cultural_zionist_reading, suppression_requirement, 20, 0.28).
narrative_ontology:measurement(jewi_su_t40, jewish_sovereignty_palestine__cultural_zionist_reading, suppression_requirement, 40, 0.55).
narrative_ontology:measurement(jewi_su_t60, jewish_sovereignty_palestine__cultural_zionist_reading, suppression_requirement, 60, 0.52).
narrative_ontology:measurement(jewi_su_t80, jewish_sovereignty_palestine__cultural_zionist_reading, suppression_requirement, 80, 0.42).
narrative_ontology:measurement(jewi_su_t100, jewish_sovereignty_palestine__cultural_zionist_reading, suppression_requirement, 100, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_sovereignty_palestine__cultural_zionist_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__cultural_zionist_reading, jewish_sovereignty_palestine__liberal_nationalist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__cultural_zionist_reading, jewish_sovereignty_palestine__religious_zionist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__cultural_zionist_reading, jewish_sovereignty_palestine__settler_colonial_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__cultural_zionist_reading, jewish_sovereignty_palestine__post_zionist_reading).

% DUAL FORMULATION NOTE:
% The kernel jewish_sovereignty_palestine decomposes into five readings that share a contested commitment but instantiate different constraints: the cultural Zionist reading locates the project's core in cultural renewal and treats sovereignty as at most instrumental, while the liberal nationalist, religious Zionist, settler colonial, and post-Zionist readings disagree about whether sovereignty is the necessary form, the theological fulfillment, the displacement regime, or the superseded frame. Each has its own extractiveness, its own victim set, and its own stakeholders; they are linked as a family rather than merged into one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
