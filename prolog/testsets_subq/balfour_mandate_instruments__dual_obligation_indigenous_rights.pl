% ============================================================================
% CONSTRAINT STORY: balfour_mandate_instruments__dual_obligation_indigenous_rights
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_balfour_mandate_instruments__dual_obligation_indigenous_rights, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: balfour_mandate_instruments__dual_obligation_indigenous_rights
 *   human_readable: Dual Obligation of the Palestine Mandate: Existing Non-Jewish Civil and Political Rights and Land Tenure as Equal or Superior to the National Home
 *   domain: international_law/colonial_administration/state_formation
 *
 * SUMMARY:
 *   Between 1922 and 1948 the Palestine Mandate instruments bound the
 *   mandatory power to establish a Jewish national home while ensuring that
 *   nothing prejudice the civil and religious rights of the existing
 *   non-Jewish communities. This reading holds that the second obligation is
 *   equal or superior to the first: that the national home was a cultural and
 *   immigration project inside an Arab-majority society whose expectancy of
 *   self-government came from Article 22 of the League Covenant, and that
 *   land transfer restrictions, capped immigration and the legal claims of
 *   the majority are the operative content of the Mandate. Under this reading
 *   the arrangement is a real trusteeship, supplying courts, a three-language
 *   legal order, public order and a negotiating framework, and it also
 *   transfers land, permits and offices asymmetrically, holding the whole
 *   structure up with police and emergency regulations. The story spans the
 *   full Mandatory interval; the claimed type and the metrics are authored
 *   independently of each other.
 *
 * KEY AGENTS:
 *   - british_mandatory_administration: agenda setter and cost bearer (institutional/constrained) - administers, legislates, polices, sets quotas
 *   - world_zionist_organization: organized target (organized/constrained) - pays the quota and the land restrictions
 *   - yishuv_jewish_community: community target and partial beneficiary (organized/constrained) - protected minority, rationed immigrant
 *   - palestinian_arab_communities: beneficiary of the obligation (moderate/constrained) - protected majority with no share in government
 *   - arab_landholding_notables: beneficiary (organized/mobile) - holds the offices and the rent rolls
 *   - arab_tenant_cultivators: excluded seat (powerless/trapped) - no voice, bears tax and rent
 *   - league_of_nations_mandates_commission: analytical observer (analytical/analytical) - reviews, questions, presses by argument
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(balfour_mandate_instruments__dual_obligation_indigenous_rights, 0.72).
domain_priors:suppression_score(balfour_mandate_instruments__dual_obligation_indigenous_rights, 0.8).
domain_priors:theater_ratio(balfour_mandate_instruments__dual_obligation_indigenous_rights, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(balfour_mandate_instruments__dual_obligation_indigenous_rights, extractiveness, 0.72).
narrative_ontology:constraint_metric(balfour_mandate_instruments__dual_obligation_indigenous_rights, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(balfour_mandate_instruments__dual_obligation_indigenous_rights, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(balfour_mandate_instruments__dual_obligation_indigenous_rights, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(balfour_mandate_instruments__dual_obligation_indigenous_rights, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(balfour_mandate_instruments__dual_obligation_indigenous_rights, tangled_rope).
narrative_ontology:human_readable(balfour_mandate_instruments__dual_obligation_indigenous_rights, "Dual Obligation of the Palestine Mandate: Existing Non-Jewish Civil and Political Rights and Land Tenure as Equal or Superior to the National Home").
narrative_ontology:topic_domain(balfour_mandate_instruments__dual_obligation_indigenous_rights, "international_law/colonial_administration/state_formation").

domain_priors:requires_active_enforcement(balfour_mandate_instruments__dual_obligation_indigenous_rights).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(balfour_mandate_instruments__dual_obligation_indigenous_rights, '36b6f4f3-4658-4e3d-9b89-e0482296365b').
narrative_ontology:cs_kernel_codification('36b6f4f3-4658-4e3d-9b89-e0482296365b', fixed_text).
narrative_ontology:cs_authority_grounding('36b6f4f3-4658-4e3d-9b89-e0482296365b', lineage).
narrative_ontology:cs_interpretation_layer_present('36b6f4f3-4658-4e3d-9b89-e0482296365b').
narrative_ontology:cs_reading_relation('36b6f4f3-4658-4e3d-9b89-e0482296365b', balfour_mandate_instruments__jewish_national_home_primacy, forecloses).
narrative_ontology:cs_reading_relation('36b6f4f3-4658-4e3d-9b89-e0482296365b', balfour_mandate_instruments__mandatory_interpretive_discretion, influences).
narrative_ontology:cs_axiom('36b6f4f3-4658-4e3d-9b89-e0482296365b', foundational, non_prejudice_clause_ranks_equal_or_above_national_home).
narrative_ontology:cs_axiom_status(non_prejudice_clause_ranks_equal_or_above_national_home, holdable).
narrative_ontology:cs_axiom_grounding('36b6f4f3-4658-4e3d-9b89-e0482296365b', non_prejudice_clause_ranks_equal_or_above_national_home, conventional).
narrative_ontology:cs_axiom('36b6f4f3-4658-4e3d-9b89-e0482296365b', foundational, majority_self_determination_limits_national_home_scope).
narrative_ontology:cs_axiom_status(majority_self_determination_limits_national_home_scope, holdable).
narrative_ontology:cs_axiom_grounding('36b6f4f3-4658-4e3d-9b89-e0482296365b', majority_self_determination_limits_national_home_scope, deontological).
narrative_ontology:cs_axiom('36b6f4f3-4658-4e3d-9b89-e0482296365b', secondary, economic_absorptive_capacity_sufficient_immigration_test).
narrative_ontology:cs_axiom_status(economic_absorptive_capacity_sufficient_immigration_test, overridden).
narrative_ontology:cs_axiom_grounding('36b6f4f3-4658-4e3d-9b89-e0482296365b', economic_absorptive_capacity_sufficient_immigration_test, instrumental).
narrative_ontology:cs_reference_frame('36b6f4f3-4658-4e3d-9b89-e0482296365b', non_prejudice_clause_supremacy).
narrative_ontology:cs_drift_state('36b6f4f3-4658-4e3d-9b89-e0482296365b', post_partition_order, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('36b6f4f3-4658-4e3d-9b89-e0482296365b', '').
narrative_ontology:cs_kernel_id(balfour_mandate_instruments__dual_obligation_indigenous_rights, balfour_mandate_instruments).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(balfour_mandate_instruments__dual_obligation_indigenous_rights, palestinian_arab_communities).
narrative_ontology:constraint_beneficiary(balfour_mandate_instruments__dual_obligation_indigenous_rights, arab_landholding_notables).
narrative_ontology:constraint_victim(balfour_mandate_instruments__dual_obligation_indigenous_rights, world_zionist_organization).
narrative_ontology:constraint_victim(balfour_mandate_instruments__dual_obligation_indigenous_rights, yishuv_jewish_community).
narrative_ontology:constraint_victim(balfour_mandate_instruments__dual_obligation_indigenous_rights, british_mandatory_administration).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(balfour_mandate_instruments__dual_obligation_indigenous_rights, yishuv_jewish_community).
narrative_ontology:constraint_victim(balfour_mandate_instruments__dual_obligation_indigenous_rights, arab_tenant_cultivators).
narrative_ontology:constraint_vindicates(balfour_mandate_instruments__dual_obligation_indigenous_rights, article_22_self_government_expectancy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers Palestine under League supervision: appoints officials, issues ordinances, commands the police and the garrison, collects taxes, licenses land transfers and sets immigration quotas. It is the seat that must satisfy the Zionist organizations, hold the consent of the Arab majority, and answer to the Mandates Commission at the same time, and it pays for that position in troops, security expenditure and political blame in London. It cannot leave freely: parliament and the League must agree, and in the end it left by handing the problem to the United Nations.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__dual_obligation_indigenous_rights, british_mandatory_administration, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(balfour_mandate_instruments__dual_obligation_indigenous_rights, british_mandatory_administration, payer).

% Through the Jewish Agency it negotiates with the Administration and the League over immigration permits, land purchase and recognition as the representative of the national home, and it spends diaspora funds on land and settlement. Its program must clear the Administration at every step: certificates are rationed, purchase is restricted, and after 1939 it is barred from most of the country. Its way out is to pursue the same aims outside the Mandate's framework, through unauthorized immigration and independent institutions, which it increasingly did.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__dual_obligation_indigenous_rights, world_zionist_organization, payer,
    organized, generational, constrained, global).

% The Jewish population in Palestine: immigrants, settlers and workers organized in the Histadrut and the Va'ad Leumi. It receives from the Mandate a recognized language, a separate school system, British courts and protection from violence, and it pays through the immigration quota, contested land purchase and physical vulnerability in the 1929 and 1936-39 disturbances. After 1939, when European Jews are seeking escape, the quota is a matter of life and death, and its choices narrow to staying, entering illegally, or leaving.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__dual_obligation_indigenous_rights, yishuv_jewish_community, payer,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(balfour_mandate_instruments__dual_obligation_indigenous_rights, yishuv_jewish_community, beneficiary).

% The Arab majority, rural and urban, Muslim and Christian, with the Supreme Muslim Council, the Sharia courts and the Arabic press. Under the obligation structure it holds legal protection of its civil rights, official status for its language and a constitutional claim grounded in its numbers; it holds no share in the Administration proportionate to them and pays taxes to the same state that admits immigrants. Its practical exit is citizenship in a neighboring Arab state, which its leaders invoke but few choose.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__dual_obligation_indigenous_rights, palestinian_arab_communities, beneficiary,
    moderate, generational, constrained, local).

% The landowning and religious families who hold the offices of Mufti, mayor and Supreme Muslim Council member and who draw rent and tax from much of the countryside. Protection of existing rights protects their property and their offices, and they are the class that sits across the table from the Administration over the constitutional question. Some of them sell land to Jewish purchasers while denouncing the practice in public, and with capital in hand they can move to Damascus, Cairo or Beirut if the situation worsens.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__dual_obligation_indigenous_rights, arab_landholding_notables, beneficiary,
    organized, biographical, mobile, regional).

% The fellahin who farm rented land, pay tax and rent, and hold no franchise, no post in the Administration and no part in the bargaining among the notables, the Zionists and the British. Transfer restrictions and the cultivator ordinances keep some of them on the land; tithe commutation, the money economy and their landlords' sales work against them. Their exit is migration to the towns or abroad, and their resistance came out in 1936-39, which was put down.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__dual_obligation_indigenous_rights, arab_tenant_cultivators, excluded,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(balfour_mandate_instruments__dual_obligation_indigenous_rights, arab_tenant_cultivators, payer).

% It reviews annual reports and petitions, questions the accredited representatives of the Jewish Agency and Arab bodies, and issues opinions on whether the Mandate is being carried out. It commands no police and no budget: it can only press the Administration and the Council by argument. Its recorded opinions repeatedly held the Administration to the obligations owed to the non-Jewish population on land and political rights, and, after 1933, debated how far immigration should track economic absorptive capacity.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__dual_obligation_indigenous_rights, league_of_nations_mandates_commission, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(balfour_mandate_instruments__dual_obligation_indigenous_rights, diffuse).
narrative_ontology:fixing_cost_class(balfour_mandate_instruments__dual_obligation_indigenous_rights, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single legal order for a territory held in trust: courts and a judiciary working in English, Arabic and Hebrew, police and public order, a currency board tied to sterling, quarantine and public health, railways, ports and roads, and a recognized framework in which two national communities and the League can negotiate instead of annexing.
% TRANSFER_FUNCTION: Moves land and its rent, immigration permits, tax revenue, offices and legal status. Land and rent move from Arab cultivators and landlords to Jewish purchasers and settlers, and from cultivators to landlords; permits move from the Administration to the Jewish Agency; tax moves from the population to the mandatory treasury; under the dual obligation, legal protection and constitutional expectancy move toward the Arab majority and away from the Jewish minority.
% ABSENT_VOICES: Three seats are absent: the Arab tenant cultivators, who had no franchise, no Administration post and no part in the negotiations; the elected Arab leadership after 1937, when the Mufti was exiled, the Supreme Muslim Council dissolved and the Higher Committee banned; and Jewish refugees in Europe after 1939, barred by the quota. Each would object from a different side: the cultivators to the property order, the Arab leadership to the national-home policy, the refugees to the immigration cap.
% DISAPPEARANCE_RATIONALE: If the obligation structure vanished overnight the land transfer regulations would lapse, the quota would cease to bind, the constitutional claim of the Arab majority would lose its legal ground, and the Mandatory power would lose the justification under which it holds the territory. The Mandate could not have been administered to 1948 at all: the distribution of land and population would differ, and the starting positions of the 1948 war with them.
% FOUNDING_PROBLEM: After the Ottoman defeat the League distributed the former Turkish territories as mandates: Britain was to administer Palestine, deliver on the Balfour promise to the Jewish people, safeguard the civil and religious rights of the existing non-Jewish population, and prepare the country for self-government without annexing it.
% FOUNDING_PROBLEM_CORROBORATION: The British government attests that the dual obligation was its charge and later declared it insoluble, surrendering the Mandate to the United Nations in 1947; the Peel Commission in 1937 corroborated the unworkability from within but outside both national movements, finding the obligations incompatible. The Mandates Commission and Arab leaders attest that the national-home promise was itself the problem; Zionist leaders attest the reverse, that the subordination of the national home was the breach. No source outside the benefiting parties attests the founding problem as still live in the sense of a solvable administration.
narrative_ontology:disappearance_verdict(balfour_mandate_instruments__dual_obligation_indigenous_rights, world_rearranges).
narrative_ontology:founding_problem_status(balfour_mandate_instruments__dual_obligation_indigenous_rights, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(balfour_mandate_instruments__dual_obligation_indigenous_rights, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(balfour_mandate_instruments__dual_obligation_indigenous_rights, 'none', 1).
narrative_ontology:epsilon_provenance(balfour_mandate_instruments__dual_obligation_indigenous_rights, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(balfour_mandate_instruments__dual_obligation_indigenous_rights_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(balfour_mandate_instruments__dual_obligation_indigenous_rights, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(balfour_mandate_instruments__dual_obligation_indigenous_rights_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness is high (0.72) because the obligation structure is enforced through quotas, transfer restrictions and police power against organized parties who actively resist it. Suppression is higher (0.80) because the mandatory state's coercive apparatus, not the consent of the governed, kept the structure standing through the 1936-39 revolt and the 1945-48 insurgency. Theater is moderate-to-high (0.55) because no representative government was ever created and the cycle of commissions, White Papers and annual reports substituted for settlement. Accessibility collapse is moderate (0.45) because alternatives (partition, bi-national state, Arab-majority state, Jewish state) all stayed visible and contested rather than closing. Resistance is high (0.75) because both national movements fought the arrangement. The claim is tangled rope: a genuine coordination function and asymmetric transfer held together by active enforcement.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a trusteeship with two obligations and insufficient means. From the Zionist seats it is an administered quota and a land barrier, and after 1939 a sentence on European Jews. From the Arab beneficiary seat it is a protection that has never yielded representative government and has barely restrained immigration and purchase. From the tenant seat it is a landlord's charter enforced by a foreign police force. The engine computes each seat from power, exit and directionality; the gap between the Arab community seat and the Zionist seat, both standing on the same institutional structure, is the story's main perspectival divergence.
 *
 * DIRECTIONALITY LOGIC:
 *   The Arab communities and the landholding notables are declared beneficiaries: they receive legal protection, language status, offices and rent, with exit constrained for the communities and mobile for the notables who hold capital. The World Zionist Organization and the Yishuv are declared targets: their immigration, purchase and sovereignty claims are what the obligation structure restrains. The tenant cultivators, powerless and trapped, carry tax and rent without a voice. The Administration is declared among the cost bearers because it carries the enforcement burden, but its institutional directionality is overridden to 0.45: it sets the rules, holds the strategic gains of the Mandate and left on its own terms, so a near-full-target value would misdescribe its seat.
 *
 * MANDATROPHY ANALYSIS:
 *   The Administration's courts, schools, health service, ports and language regime are real coordination, so this is not a case where the coordination story is mere cover. But the same structure transfers land, permits and offices asymmetrically and needs coercion to hold: the 1936-39 revolt was put down by force, not dissolved by consent, and the 1939 White Paper was imposed on both communities. The tangled-rope classification keeps both facts. Reading it as a plain coordination mechanism would mistake the Mandate's charter for its operation; reading it as pure extraction would erase the legal order and public institutions that the whole population actually used.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the balfour_mandate_instruments kernel. What changes structurally under the sibling readings jewish_national_home_primacy and mandatory_interpretive_discretion?',
    'Compare the compiled constraint families for the three readings: their beneficiary and victim sets, the epsilon each assigns to the same standing arrangement, and the seat classifications the engine computes.',
    'Under jewish_national_home_primacy the beneficiary set inverts, with Zionist organizations collecting and Arab communities bearing the obligation, so effective extraction flips for the same agents; under mandatory_interpretive_discretion the Administration itself becomes the locus of the constraint and its directionality moves toward the beneficiary end. The classification of ''the Mandate'' is reading-indexed, not a property of the text alone.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer structure: one reading of a contested kernel; sibling readings reassign beneficiaries and invert directionality.').

omega_variable(
    article22_sovereignty_referent,
    'Did the League Covenant''s recognition of the communities as ''independent nations'' under provisional advice and assistance entail that political sovereignty expectancy rested with the majority population, or was it compatible with building a Jewish national home toward sovereignty?',
    'Textual and doctrinal analysis of Article 22 alongside the Mandate preamble and Article 2, the recorded interpretations of the Mandates Commission 1922-1939, the 1937 Peel Commission conclusion, and the 1947 UNSCOP partition recommendation.',
    'If sovereignty expectancy rested with the majority, the dual obligation is a strong obligation and the national home is a minority-rights project; if not, the dual obligation is only a non-prejudice clause and the reading''s claimed structure collapses toward a coordination mechanism for the Zionist seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article22_sovereignty_referent, conceptual, 'Whether Covenant self-government language fixes the sovereignty referent to the majority.').

omega_variable(
    immigration_cap_and_refugee_crisis,
    'Was the 1939 five-year immigration cap consistent with the obligations owed to the Jewish national home once European Jewry''s exit options closed, or did it make holding both obligations impossible?',
    'Compare refugee-availability data for 1939-1948 with the quota''s operation and the numbers admitted legally and illegally.',
    'If the cap imposed catastrophic costs on the Jewish seat, the reading''s epsilon on that seat is at the high end and its normative defensibility drops sharply: the Arab-rights side would then have to rest on the suspension of rights rather than on population balance.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(immigration_cap_and_refugee_crisis, empirical, 'Whether the quota is compatible with the national-home obligation after 1939.').

omega_variable(
    tenure_protection_persons_or_property,
    'Did the land transfer restrictions and cultivator ordinances protect the tenants'' tenure or the landlords'' rent rolls and title?',
    'Examine land sale records in the permitted zones, tenancy after sale, and the operation of the Protection of Cultivators Ordinance of 1933.',
    'If the protection ran to property rather than persons, the declared beneficiary set is wrong: arab_landholding_notables would be the true beneficiary and arab_tenant_cultivators the true payer, and the reading''s indigenous-rights claim would be weaker than it presents itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(tenure_protection_persons_or_property, empirical, 'Whether tenure protection ran to cultivators or to landlords.').

omega_variable(
    imperial_extraction_share,
    'How much of the arrangement''s surplus accrued to the British administration and empire (Haifa as oil terminal and naval base, the Transjordan and air-route positions, concessions, the sterling currency board) rather than to any declared party?',
    'Mandatory budget accounts, concession records (Rutenberg, Dead Sea potash) and imperial base-facility documentation.',
    'If the imperial share is large, the beneficiary set is incomplete and the Administration''s directionality should sit nearer the beneficiary end than the cost-bearer declaration implies.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(imperial_extraction_share, empirical, 'Whether the imperial seat captures more than it pays.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(balfour_mandate_instruments__dual_obligation_indigenous_rights, 1922, 1948).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(balf_tr_t1922, balfour_mandate_instruments__dual_obligation_indigenous_rights, theater_ratio, 1922, 0.25).
narrative_ontology:measurement(balf_tr_t1925, balfour_mandate_instruments__dual_obligation_indigenous_rights, theater_ratio, 1925, 0.3).
narrative_ontology:measurement(balf_tr_t1929, balfour_mandate_instruments__dual_obligation_indigenous_rights, theater_ratio, 1929, 0.35).
narrative_ontology:measurement(balf_tr_t1933, balfour_mandate_instruments__dual_obligation_indigenous_rights, theater_ratio, 1933, 0.4).
narrative_ontology:measurement(balf_tr_t1936, balfour_mandate_instruments__dual_obligation_indigenous_rights, theater_ratio, 1936, 0.45).
narrative_ontology:measurement(balf_tr_t1939, balfour_mandate_instruments__dual_obligation_indigenous_rights, theater_ratio, 1939, 0.5).
narrative_ontology:measurement(balf_tr_t1945, balfour_mandate_instruments__dual_obligation_indigenous_rights, theater_ratio, 1945, 0.52).
narrative_ontology:measurement(balf_tr_t1948, balfour_mandate_instruments__dual_obligation_indigenous_rights, theater_ratio, 1948, 0.55).

% Extraction over time
narrative_ontology:measurement(balf_be_t1922, balfour_mandate_instruments__dual_obligation_indigenous_rights, base_extractiveness, 1922, 0.55).
narrative_ontology:measurement(balf_be_t1925, balfour_mandate_instruments__dual_obligation_indigenous_rights, base_extractiveness, 1925, 0.58).
narrative_ontology:measurement(balf_be_t1929, balfour_mandate_instruments__dual_obligation_indigenous_rights, base_extractiveness, 1929, 0.63).
narrative_ontology:measurement(balf_be_t1933, balfour_mandate_instruments__dual_obligation_indigenous_rights, base_extractiveness, 1933, 0.66).
narrative_ontology:measurement(balf_be_t1936, balfour_mandate_instruments__dual_obligation_indigenous_rights, base_extractiveness, 1936, 0.74).
narrative_ontology:measurement(balf_be_t1939, balfour_mandate_instruments__dual_obligation_indigenous_rights, base_extractiveness, 1939, 0.82).
narrative_ontology:measurement(balf_be_t1945, balfour_mandate_instruments__dual_obligation_indigenous_rights, base_extractiveness, 1945, 0.78).
narrative_ontology:measurement(balf_be_t1948, balfour_mandate_instruments__dual_obligation_indigenous_rights, base_extractiveness, 1948, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(balf_su_t1922, balfour_mandate_instruments__dual_obligation_indigenous_rights, suppression_requirement, 1922, 0.45).
narrative_ontology:measurement(balf_su_t1925, balfour_mandate_instruments__dual_obligation_indigenous_rights, suppression_requirement, 1925, 0.5).
narrative_ontology:measurement(balf_su_t1929, balfour_mandate_instruments__dual_obligation_indigenous_rights, suppression_requirement, 1929, 0.62).
narrative_ontology:measurement(balf_su_t1933, balfour_mandate_instruments__dual_obligation_indigenous_rights, suppression_requirement, 1933, 0.66).
narrative_ontology:measurement(balf_su_t1936, balfour_mandate_instruments__dual_obligation_indigenous_rights, suppression_requirement, 1936, 0.78).
narrative_ontology:measurement(balf_su_t1939, balfour_mandate_instruments__dual_obligation_indigenous_rights, suppression_requirement, 1939, 0.86).
narrative_ontology:measurement(balf_su_t1945, balfour_mandate_instruments__dual_obligation_indigenous_rights, suppression_requirement, 1945, 0.84).
narrative_ontology:measurement(balf_su_t1948, balfour_mandate_instruments__dual_obligation_indigenous_rights, suppression_requirement, 1948, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(balfour_mandate_instruments__dual_obligation_indigenous_rights, enforcement_mechanism).
narrative_ontology:affects_constraint(balfour_mandate_instruments__dual_obligation_indigenous_rights, balfour_mandate_instruments__jewish_national_home_primacy).
narrative_ontology:affects_constraint(balfour_mandate_instruments__dual_obligation_indigenous_rights, balfour_mandate_instruments__mandatory_interpretive_discretion).

% DUAL FORMULATION NOTE:
% The balfour_mandate_instruments kernel decomposes into separate constraints with separate epsilons. The dual-obligation reading assesses the standing arrangement as protective of the Arab majority and extractive from the Zionist project; the primacy reading inverts that assessment; the discretion reading locates the constraint in the administrator's interpretive authority. They share a text and a kernel, not an epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(balfour_mandate_instruments__dual_obligation_indigenous_rights, institutional, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
