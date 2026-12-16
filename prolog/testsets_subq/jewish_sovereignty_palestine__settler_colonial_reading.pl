% ============================================================================
% CONSTRAINT STORY: jewish_sovereignty_palestine__settler_colonial_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_sovereignty_palestine__settler_colonial_reading, []).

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
 *   constraint_id: jewish_sovereignty_palestine__settler_colonial_reading
 *   human_readable: Jewish Sovereignty in Palestine as Settler-Colonial Structure
 *   domain: political/nationalism/postcolonial
 *
 * SUMMARY:
 *   The settler-colonial reading analyzes the Zionist project in Palestine
 *   through the comparative framework of settler colonialism (Wolfe's
 *   structural thesis, Veracini's settler collective, Shafir's land-and-labor
 *   history, Khalidi's and Pappe's Palestinian histories). On this reading
 *   the decisive fact is not any immigrant's intention but the relation
 *   between an immigrant-settler society that became a state-bearing majority
 *   and the Palestinian Arab population that was displaced, enclosed, and
 *   placed under a differentiated legal order: the Mandate's sponsorship of a
 *   'national home' (Balfour 1917; Mandate 1922), land acquisition and
 *   exclusionary labor policies, the 1948 displacement of roughly 700,000
 *   Palestinians and the absentee-property regime, military government over
 *   those who remained (1948-1966), and the occupation and settlement of the
 *   West Bank and Gaza after 1967. The reading treats persecution and refugee
 *   need as real but not category-changing: on a structural account,
 *   dispossession classifies the arrangement, not the settler's motive. This
 *   is one reading of the jewish_sovereignty_palestine kernel, authored as a
 *   clean epsilon-invariant constraint; disagreements with its sibling
 *   readings are routed to omegas.
 *
 * KEY AGENTS:
 *   - jewish_settler_society: primary beneficiary (organized/mobile) - collects land, sovereignty, and security
 *   - israeli_state_institutions: agenda setter (institutional/constrained) - administers land, immigration, and coercion
 *   - imperial_patron_states: beneficiary (institutional/mobile) - Britain as Mandate power, the United States after 1967
 *   - palestinian_refugees: primary target (powerless/trapped) - displaced and denied return
 *   - palestinians_under_occupation: target (powerless/trapped) - military rule and settlement
 *   - palestinian_citizens_of_israel: target (organized/constrained) - formal citizenship, structural inequality
 *   - neighboring_arab_states: excluded (organized/constrained) - refugee hosts and regional parties
 *   - binationalist_jewish_dissent: excluded (moderate/constrained) - critics marginal to policy
 *   - settler_colonial_scholars: analytical observer (analytical/analytical) - produce and contest the reading
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_sovereignty_palestine__settler_colonial_reading, 0.82).
domain_priors:suppression_score(jewish_sovereignty_palestine__settler_colonial_reading, 0.85).
domain_priors:theater_ratio(jewish_sovereignty_palestine__settler_colonial_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__settler_colonial_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__settler_colonial_reading, suppression_requirement, 0.85).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__settler_colonial_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__settler_colonial_reading, accessibility_collapse, 0.7).
narrative_ontology:constraint_metric(jewish_sovereignty_palestine__settler_colonial_reading, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_sovereignty_palestine__settler_colonial_reading, tangled_rope).
narrative_ontology:human_readable(jewish_sovereignty_palestine__settler_colonial_reading, "Jewish Sovereignty in Palestine as Settler-Colonial Structure").
narrative_ontology:topic_domain(jewish_sovereignty_palestine__settler_colonial_reading, "political/nationalism/postcolonial").

domain_priors:requires_active_enforcement(jewish_sovereignty_palestine__settler_colonial_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_sovereignty_palestine__settler_colonial_reading, 'e8375ca4-e370-49a9-8071-122a9bc66a65').
narrative_ontology:cs_kernel_codification('e8375ca4-e370-49a9-8071-122a9bc66a65', fixed_text).
narrative_ontology:cs_authority_grounding('e8375ca4-e370-49a9-8071-122a9bc66a65', extraction).
narrative_ontology:cs_interpretation_layer_present('e8375ca4-e370-49a9-8071-122a9bc66a65').
narrative_ontology:cs_reading_relation('e8375ca4-e370-49a9-8071-122a9bc66a65', jewish_sovereignty_palestine__liberal_nationalist_reading, influences).
narrative_ontology:cs_reading_relation('e8375ca4-e370-49a9-8071-122a9bc66a65', jewish_sovereignty_palestine__religious_zionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('e8375ca4-e370-49a9-8071-122a9bc66a65', jewish_sovereignty_palestine__cultural_zionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('e8375ca4-e370-49a9-8071-122a9bc66a65', jewish_sovereignty_palestine__post_zionist_reading, influences).
narrative_ontology:cs_axiom('e8375ca4-e370-49a9-8071-122a9bc66a65', foundational, zionism_is_settler_colonial_formation).
narrative_ontology:cs_axiom_status(zionism_is_settler_colonial_formation, holdable).
narrative_ontology:cs_axiom_grounding('e8375ca4-e370-49a9-8071-122a9bc66a65', zionism_is_settler_colonial_formation, empirically_contingent).
narrative_ontology:cs_axiom('e8375ca4-e370-49a9-8071-122a9bc66a65', foundational, palestinian_native_self_determination_grounds_legitimacy).
narrative_ontology:cs_axiom_status(palestinian_native_self_determination_grounds_legitimacy, holdable).
narrative_ontology:cs_axiom_grounding('e8375ca4-e370-49a9-8071-122a9bc66a65', palestinian_native_self_determination_grounds_legitimacy, deontological).
narrative_ontology:cs_axiom('e8375ca4-e370-49a9-8071-122a9bc66a65', secondary, refugee_status_does_not_alter_settler_classification).
narrative_ontology:cs_axiom_status(refugee_status_does_not_alter_settler_classification, holdable).
narrative_ontology:cs_axiom_grounding('e8375ca4-e370-49a9-8071-122a9bc66a65', refugee_status_does_not_alter_settler_classification, empirically_contingent).
narrative_ontology:cs_reference_frame('e8375ca4-e370-49a9-8071-122a9bc66a65', palestinian_self_determination_framework).
narrative_ontology:cs_drift_state('e8375ca4-e370-49a9-8071-122a9bc66a65', post_oslo_consolidation, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('e8375ca4-e370-49a9-8071-122a9bc66a65', '').
narrative_ontology:cs_kernel_id(jewish_sovereignty_palestine__settler_colonial_reading, jewish_sovereignty_palestine).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__settler_colonial_reading, jewish_settler_society).
narrative_ontology:constraint_beneficiary(jewish_sovereignty_palestine__settler_colonial_reading, imperial_patron_states).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__settler_colonial_reading, palestinian_refugees).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__settler_colonial_reading, palestinians_under_occupation).
narrative_ontology:constraint_victim(jewish_sovereignty_palestine__settler_colonial_reading, palestinian_citizens_of_israel).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The immigrant-settler collective that became the state-bearing majority. It acquired land and water, built institutions and armed forces, and secured sovereignty; its members hold citizenship, security, and a developed economy. Individual members retain emigration options and many hold second passports. For later generations the project is identity-constitutive, but the collective is the seat to which the structure's gains accrue.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__settler_colonial_reading, jewish_settler_society, beneficiary,
    organized, generational, mobile, national).

% Administers the structure: the land registry and Israel Lands Authority, immigration law (Law of Return 1950), the military government (1948-1966) and the occupation apparatus after 1967, courts, police, and planning. It decides who may enter, return, build, or stay, and polices resistance. Its declared legitimacy rests on Jewish self-determination and security; its leadership is bound by coalition politics and cannot easily abandon the structure.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__settler_colonial_reading, israeli_state_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Britain sponsored the 'national home' under the 1917 Balfour Declaration and the 1922 Mandate, trained and armed settlement institutions, and later restricted immigration; the United States has supplied diplomatic protection, military aid, and economic support since the 1960s. The patrons gain a strategic foothold, ideological alignment, and defense-industrial ties. Their commitment varies with their own interests, and they can disengage at costs that others bear.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__settler_colonial_reading, imperial_patron_states, beneficiary,
    institutional, generational, mobile, global).

% Displaced during the 1948 war (roughly 700,000 people, through expulsion, flight, and village depopulation documented by Israeli and Palestinian historians) and again in 1967; denied return under Israeli law while Jewish immigration is privileged; many live in camps and host states as stateless persons dependent on UNRWA. Their land and property are held as 'absentee property' by the state. There is no legal path to return, and residence rights depend on host-state policy.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__settler_colonial_reading, palestinian_refugees, payer,
    powerless, generational, trapped, regional).

% West Bank and Gaza residents under military government since 1967: permits, checkpoints, land seizure and settlements, military courts, separation barriers, and blockade. Armed, civil, and legal resistance is met with force, detention, and collective restrictions. Exit is scarce, return is impossible, and even internal movement is administered.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__settler_colonial_reading, palestinians_under_occupation, payer,
    powerless, generational, trapped, local).

% About a fifth of Israel's citizens, with voting rights and parliamentary parties, but subject to land and budget discrimination, family-unification restrictions, and a legal order that privileges Jewish nationality (Nation-State Basic Law 2018). Loyalty measures and Nakba commemoration restrictions contest their belonging. Emigration is possible; equal membership is structurally constrained.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__settler_colonial_reading, palestinian_citizens_of_israel, payer,
    organized, biographical, constrained, national).

% Host the largest refugee populations, provide diplomatic support, and have fought repeated wars with Israel. They have been excluded from key settlement decisions at various moments (Camp David 1978, Oslo 1993), and their own interests - regime stability, strategic rivalry - often diverge from Palestinian self-determination.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__settler_colonial_reading, neighboring_arab_states, excluded,
    organized, generational, constrained, regional).

% Jewish critics who argued for shared sovereignty, binationalism, or a democratic state, from Brit Shalom and Ichud in the Mandate era to contemporary human-rights organizations. They attest that the founding problem could have been pursued without displacing another people. They are marginal in the institutions that set policy, though they shape debate.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__settler_colonial_reading, binationalist_jewish_dissent, excluded,
    moderate, biographical, constrained, national).

% Academics applying comparative settler-colonial theory (Wolfe, Veracini, Shafir, Pappe, Khalidi, Sabbagh-Khoury) to the case. They disagree among themselves about whether the paradigm explains the case or flattens its distinctiveness. Their work constitutes this reading but does not govern policy.
narrative_ontology:constraint_stakeholder(jewish_sovereignty_palestine__settler_colonial_reading, settler_colonial_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_sovereignty_palestine__settler_colonial_reading, jewish_settler_society).
narrative_ontology:fixing_cost_class(jewish_sovereignty_palestine__settler_colonial_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Concentrates a dispersed and persecuted minority in one territory with self-governing institutions, providing refuge, collective defense, and national self-determination to Jews, and organizing land, labor, and infrastructure for that population.
% TRANSFER_FUNCTION: Moves land, water, and political control from the Palestinian Arab population to the Jewish settler society and its state; after 1948 it also moves people out of the territory (expulsion and flight) and channels imperial aid and diplomatic protection inward.
% ABSENT_VOICES: Palestinian Arabs were absent from the decisions that opened their territory to a 'national home' (Balfour 1917, Mandate 1922) and partitioned it (UN 1947) without their consent; they would object that their homeland was reassigned to another people without agreement. Also absent from policy-setting: binationalist and anti-Zionist Jewish voices, and the refugees themselves in most subsequent negotiations.
% DISAPPEARANCE_RATIONALE: If the structure vanished overnight (open return, equal citizenship, end of Jewish-national privileges), millions of refugees and their descendants would return, the Jewish majority would end or the state's Jewish character would dissolve, land and property law would be reordered, and the regional balance would shift. The beneficiaries are organized around preventing exactly this, which is why fixing cost is prohibitive.
% FOUNDING_PROBLEM: Jewish statelessness and vulnerability in Europe (pogroms, antisemitism, and the Holocaust), addressed by territorial concentration and sovereignty.
% FOUNDING_PROBLEM_CORROBORATION: Zionist historiography and the state attest the problem as still live, citing antisemitism and security threats. Palestinian historians and settler-colonial scholars attest that the problem was resolved for the settlers by dispossessing another people and that the refuge framing now functions as legitimacy cover. Holocaust historians corroborate the persecution without endorsing the territorial solution. Attestation from outside the benefiting parties is therefore divided, not unanimous.
narrative_ontology:disappearance_verdict(jewish_sovereignty_palestine__settler_colonial_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_sovereignty_palestine__settler_colonial_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_sovereignty_palestine__settler_colonial_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_sovereignty_palestine__settler_colonial_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_sovereignty_palestine__settler_colonial_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_sovereignty_palestine__settler_colonial_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_sovereignty_palestine__settler_colonial_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_sovereignty_palestine__settler_colonial_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.82 at 2025) is high because the structure transfers land, water, and political control to one population and denies return to another; the trajectory rises sharply at 1948 and again after 1967. Suppression (0.85) is higher still: military government, emergency law, detention, and lethal force have been continuous, not incidental. Theater (0.45) is moderate: the legitimation narrative (refuge, national home, security) is substantial and the reading treats it as partly performative, but the institutions it justifies are functional and expanding. Accessibility collapse (0.70) is high for the Palestinian seats because return is legally closed and statelessness is inherited, though legal and political avenues persist. Resistance (0.75) is high across armed, civil, and legal forms over a century. The claimed type (tangled_rope) and the metrics are authored independently: the claim records the structural judgment that a genuine coordination project exists alongside the extraction, while the metrics describe how extractive that project has been; the engine may compute a different type per seat, and that divergence is the measurement.
 *
 * PERSPECTIVAL GAP:
 *   From the settler-society seat the structure reads as refuge, self-determination, and defense; from the refugee seat it reads as permanent exclusion from land and return; from the occupied seat as administered coercion; from the citizen-minority seat as second-class membership; from the patron seat as a strategic asset; from the scholarly seat as a comparative colonial case. The seats differ because their exit options differ: the settler society and patrons are mobile beneficiaries (low d), while refugees and occupied Palestinians are trapped targets (high d) and citizens are constrained targets.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (jewish_settler_society, imperial_patron_states) sit near the beneficiary end: they collect land, sovereignty, and strategic gains and retain mobility. Victims sit near the target end: palestinian_refugees and palestinians_under_occupation are trapped (d near 1), palestinian_citizens_of_israel constrained (d approximately 0.8). israeli_state_institutions administers but is not itself a beneficiary seat; the excluded seats (neighboring_arab_states, binationalist_jewish_dissent) sit outside the decision structure.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading risks two opposite misclassifications. Treating the project as pure national liberation would classify the structure as rope and hide the dispossession; treating it as pure extraction would classify it as snare and hide the genuine coordination achieved for one population. The authored data keep both visible: a real coordination function (refuge, institutions, self-government) and asymmetric extraction (displacement, denial of return, occupation), which is what the tangled_rope claim records. The R5 interview is not consumed as a claim: only the mismatch between founding_problem_status (contested) and disappearance_verdict (world_rearranges) is read, and it does not trigger the capture flag for this story.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'This is one reading of the jewish_sovereignty_palestine kernel: the settler-colonial reading classifies the Jewish presence as a settler enterprise, while sibling readings classify it as national return, self-determination, or a civic framework. Where exactly is the disagreement located?',
    'Read the sibling constraints'' structural deltas side by side: the disputed elements are (a) settlement versus return as the category of Jewish immigration, (b) structural effect versus intent as the classification criterion, and (c) settler society versus imperial metropole as the beneficiary.',
    'If the settler/native classification holds, the arrangement is a colonial structure requiring decolonization; if the return/self-determination classification holds, the same facts describe a national conflict requiring partition or mutual recognition.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Location of the kernel contest across sibling readings.').

omega_variable(
    intent_and_refugee_status,
    'Does settler-colonial classification legitimately bracket the immigrants'' intentions and their refugee status, or do motive and asylum need change the structural category?',
    'Compare structural accounts (Wolfe''s thesis that settler colonialism is a structure, not an event) with intent-based and refugee-based accounts, and with comparative refugee-settlement cases.',
    'If intent or refugee status matters, the reading''s ''regardless of intent'' premise weakens and the classification moves toward national-conflict or refuge; if structure is decisive, motive is irrelevant to the dispossession analysis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intent_and_refugee_status, conceptual, 'Whether intent and refugee status alter the settler classification.').

omega_variable(
    metropole_vs_settler_beneficiary,
    'Is the primary beneficiary the settler society or the imperial metropole (Britain, then the United States)?',
    'Trace where land, labor, and strategic gains actually accrued across periods; compare patron-dependency analyses with settler-sovereignty analyses.',
    'If the metropole captures the gains, the constraint is closer to imperial extraction with settlers as instruments; if the settler society captures them, it is a settler-colonial structure with an external patron.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(metropole_vs_settler_beneficiary, empirical, 'Which seat receives the extraction.').

omega_variable(
    indigeneity_and_historical_connection,
    'Does the Jewish historical and religious connection to the land alter the settler/native classification, or is settler-colonial status determined by present structural relations alone?',
    'Compare the criteria settler-colonial theory uses for native status with cases of diaspora return and indigenous claims, and examine how sibling readings treat the connection.',
    'If historical connection is relevant, the settler/native binary is too coarse and the constraint may be a national-indigenous conflict; if not, the reading stands.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(indigeneity_and_historical_connection, conceptual, 'Whether historical connection affects the settler/native analysis.').

omega_variable(
    expulsion_evidence,
    'Was the 1948 displacement primarily expulsion policy or wartime flight?',
    'Archival research on Plan Dalet, the Lydda and Ramle expulsions, Deir Yassin, and village-level records, triangulated across Israeli ''new historians'' (Morris) and Palestinian historians (Pappe, Khalidi).',
    'If organized expulsion was central, the coercion component and extractiveness are higher; if flight predominated, structural displacement still occurred but the coercion component is lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(expulsion_evidence, empirical, 'Cause of the 1948 displacement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_sovereignty_palestine__settler_colonial_reading, 1917, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t1917, jewish_sovereignty_palestine__settler_colonial_reading, theater_ratio, 1917, 0.2).
narrative_ontology:measurement(jewi_tr_t1939, jewish_sovereignty_palestine__settler_colonial_reading, theater_ratio, 1939, 0.25).
narrative_ontology:measurement(jewi_tr_t1948, jewish_sovereignty_palestine__settler_colonial_reading, theater_ratio, 1948, 0.3).
narrative_ontology:measurement(jewi_tr_t1967, jewish_sovereignty_palestine__settler_colonial_reading, theater_ratio, 1967, 0.35).
narrative_ontology:measurement(jewi_tr_t1993, jewish_sovereignty_palestine__settler_colonial_reading, theater_ratio, 1993, 0.42).
narrative_ontology:measurement(jewi_tr_t2025, jewish_sovereignty_palestine__settler_colonial_reading, theater_ratio, 2025, 0.45).

% Extraction over time
narrative_ontology:measurement(jewi_be_t1917, jewish_sovereignty_palestine__settler_colonial_reading, base_extractiveness, 1917, 0.4).
narrative_ontology:measurement(jewi_be_t1939, jewish_sovereignty_palestine__settler_colonial_reading, base_extractiveness, 1939, 0.5).
narrative_ontology:measurement(jewi_be_t1948, jewish_sovereignty_palestine__settler_colonial_reading, base_extractiveness, 1948, 0.7).
narrative_ontology:measurement(jewi_be_t1967, jewish_sovereignty_palestine__settler_colonial_reading, base_extractiveness, 1967, 0.78).
narrative_ontology:measurement(jewi_be_t1993, jewish_sovereignty_palestine__settler_colonial_reading, base_extractiveness, 1993, 0.8).
narrative_ontology:measurement(jewi_be_t2025, jewish_sovereignty_palestine__settler_colonial_reading, base_extractiveness, 2025, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t1917, jewish_sovereignty_palestine__settler_colonial_reading, suppression_requirement, 1917, 0.35).
narrative_ontology:measurement(jewi_su_t1939, jewish_sovereignty_palestine__settler_colonial_reading, suppression_requirement, 1939, 0.45).
narrative_ontology:measurement(jewi_su_t1948, jewish_sovereignty_palestine__settler_colonial_reading, suppression_requirement, 1948, 0.7).
narrative_ontology:measurement(jewi_su_t1967, jewish_sovereignty_palestine__settler_colonial_reading, suppression_requirement, 1967, 0.8).
narrative_ontology:measurement(jewi_su_t1993, jewish_sovereignty_palestine__settler_colonial_reading, suppression_requirement, 1993, 0.82).
narrative_ontology:measurement(jewi_su_t2025, jewish_sovereignty_palestine__settler_colonial_reading, suppression_requirement, 2025, 0.85).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_sovereignty_palestine__settler_colonial_reading, resource_allocation).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__settler_colonial_reading, jewish_sovereignty_palestine__liberal_nationalist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__settler_colonial_reading, jewish_sovereignty_palestine__religious_zionist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__settler_colonial_reading, jewish_sovereignty_palestine__cultural_zionist_reading).
narrative_ontology:affects_constraint(jewish_sovereignty_palestine__settler_colonial_reading, jewish_sovereignty_palestine__post_zionist_reading).

% DUAL FORMULATION NOTE:
% The jewish_sovereignty_palestine kernel is decomposed into five readings. This settler-colonial reading assesses the same standing arrangement as its siblings but classifies the Jewish settlement enterprise as a settler-colonial structure; its epsilon refers to the existing arrangement, not to the decolonized alternative it endorses. The readings share the referent and differ in their reading of it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
