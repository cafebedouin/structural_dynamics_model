% ============================================================================
% CONSTRAINT STORY: balfour_mandate_instruments__jewish_national_home_primacy
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_balfour_mandate_instruments__jewish_national_home_primacy, []).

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
 *   constraint_id: balfour_mandate_instruments__jewish_national_home_primacy
 *   human_readable: Palestine Mandate Instruments Directing the Jewish National Home
 *   domain: international_law/colonial_administration/state_formation
 *
 * SUMMARY:
 *   The Palestine Mandate (confirmed 1922) carried the Balfour Declaration
 *   into international law: Britain was to facilitate a Jewish national home
 *   while safeguarding the civil and religious rights of the existing
 *   population and promoting self-governing institutions. This story
 *   instantiates the reading that the operative instruments directed a
 *   transformation rather than a cultural refuge: the Jewish Agency received
 *   quasi-governmental standing under Article 4, immigration was facilitated
 *   under Article 6, land was made transferable and purchased by national
 *   funds, and Arab political representation was never given equivalent
 *   institutional status. The Mandate's own text supports several readings at
 *   once, which is why the kernel is contested; this story authors only the
 *   primacy reading, with its own epsilon, agents, and classification. The
 *   British administration is the agenda setter and enforcer, the Zionist
 *   institutions and migrants are beneficiaries, and the Arab landholders,
 *   political leadership, and tenant farmers bear the costs.
 *
 * KEY AGENTS:
 *   - british_mandatory_administration: agenda setter and enforcer (institutional/constrained)
 *   - zionist_institutions: institutional beneficiary with quasi-governmental functions (organized/constrained)
 *   - jewish_migrants: mass beneficiary of immigration and settlement (moderate/constrained)
 *   - palestinian_arab_landholders: payer through land transfer (powerful/constrained)
 *   - palestinian_arab_political_leadership: payer, denied parity (powerful/constrained)
 *   - arab_tenant_farmers: payer, displaced tenants (powerless/trapped)
 *   - jewish_binationalist_opposition: excluded voice inside the Jewish community (moderate/constrained)
 *   - league_of_nations_permanent_mandates_commission: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(balfour_mandate_instruments__jewish_national_home_primacy, 0.72).
domain_priors:suppression_score(balfour_mandate_instruments__jewish_national_home_primacy, 0.78).
domain_priors:theater_ratio(balfour_mandate_instruments__jewish_national_home_primacy, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(balfour_mandate_instruments__jewish_national_home_primacy, extractiveness, 0.72).
narrative_ontology:constraint_metric(balfour_mandate_instruments__jewish_national_home_primacy, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(balfour_mandate_instruments__jewish_national_home_primacy, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(balfour_mandate_instruments__jewish_national_home_primacy, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(balfour_mandate_instruments__jewish_national_home_primacy, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(balfour_mandate_instruments__jewish_national_home_primacy, tangled_rope).
narrative_ontology:human_readable(balfour_mandate_instruments__jewish_national_home_primacy, "Palestine Mandate Instruments Directing the Jewish National Home").
narrative_ontology:topic_domain(balfour_mandate_instruments__jewish_national_home_primacy, "international_law/colonial_administration/state_formation").

domain_priors:requires_active_enforcement(balfour_mandate_instruments__jewish_national_home_primacy).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(balfour_mandate_instruments__jewish_national_home_primacy, 'd90b37c1-3b12-4e12-8494-115e928f1614').
narrative_ontology:cs_kernel_codification('d90b37c1-3b12-4e12-8494-115e928f1614', fixed_text).
narrative_ontology:cs_authority_grounding('d90b37c1-3b12-4e12-8494-115e928f1614', lineage).
narrative_ontology:cs_interpretation_layer_present('d90b37c1-3b12-4e12-8494-115e928f1614').
narrative_ontology:cs_reading_relation('d90b37c1-3b12-4e12-8494-115e928f1614', balfour_mandate_instruments__dual_obligation_indigenous_rights, forecloses).
narrative_ontology:cs_reading_relation('d90b37c1-3b12-4e12-8494-115e928f1614', balfour_mandate_instruments__mandatory_interpretive_discretion, coexists_with).
narrative_ontology:cs_axiom('d90b37c1-3b12-4e12-8494-115e928f1614', foundational, national_home_entails_sovereign_state_conditions).
narrative_ontology:cs_axiom_status(national_home_entails_sovereign_state_conditions, holdable).
narrative_ontology:cs_axiom_grounding('d90b37c1-3b12-4e12-8494-115e928f1614', national_home_entails_sovereign_state_conditions, instrumental).
narrative_ontology:cs_axiom('d90b37c1-3b12-4e12-8494-115e928f1614', foundational, non_prejudice_clause_protects_individual_not_collective_rights).
narrative_ontology:cs_axiom_status(non_prejudice_clause_protects_individual_not_collective_rights, holdable).
narrative_ontology:cs_axiom_grounding('d90b37c1-3b12-4e12-8494-115e928f1614', non_prejudice_clause_protects_individual_not_collective_rights, conventional).
narrative_ontology:cs_axiom('d90b37c1-3b12-4e12-8494-115e928f1614', secondary, immigration_bounded_by_absorptive_capacity).
narrative_ontology:cs_axiom_status(immigration_bounded_by_absorptive_capacity, overridden).
narrative_ontology:cs_axiom_grounding('d90b37c1-3b12-4e12-8494-115e928f1614', immigration_bounded_by_absorptive_capacity, empirically_contingent).
narrative_ontology:cs_reference_frame('d90b37c1-3b12-4e12-8494-115e928f1614', national_home_primary_obligation_framework).
narrative_ontology:cs_drift_state('d90b37c1-3b12-4e12-8494-115e928f1614', post_white_paper_and_partition_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('d90b37c1-3b12-4e12-8494-115e928f1614', '').
narrative_ontology:cs_kernel_id(balfour_mandate_instruments__jewish_national_home_primacy, balfour_mandate_instruments).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(balfour_mandate_instruments__jewish_national_home_primacy, zionist_institutions).
narrative_ontology:constraint_beneficiary(balfour_mandate_instruments__jewish_national_home_primacy, jewish_migrants).
narrative_ontology:constraint_victim(balfour_mandate_instruments__jewish_national_home_primacy, palestinian_arab_landholders).
narrative_ontology:constraint_victim(balfour_mandate_instruments__jewish_national_home_primacy, palestinian_arab_political_leadership).
narrative_ontology:constraint_victim(balfour_mandate_instruments__jewish_national_home_primacy, arab_tenant_farmers).
narrative_ontology:constraint_vindicates(balfour_mandate_instruments__jewish_national_home_primacy, national_home_positive_facilitation_obligation).
narrative_ontology:constraint_vindicates(balfour_mandate_instruments__jewish_national_home_primacy, jewish_agency_representative_status_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the Palestine Mandate under League of Nations supervision: appoints the administration, commands the police and garrison, issues immigration permits, registers land, and interprets the Mandate through white papers and orders-in-council. It collects customs revenue and bears the military bill for holding the territory. Its exit is constrained by the charter, by the Balfour commitment, and by the Arab majority's claim to self-government; in 1948 it handed the problem to the United Nations and left.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__jewish_national_home_primacy, british_mandatory_administration, agenda_setter,
    institutional, generational, constrained, national).

% The Jewish Agency, the National Council, the National Fund, and the labor federation exercise quasi-governmental functions under Article 4: they advise the administration, run schools, health services, and labor exchanges, purchase and hold land, and organize immigration. Land bought from Arab owners is held nationally and leased to settlers, and immigration certificates are allocated through their offices. Their standing depends on the Mandate continuing, so exit means abandoning the enterprise that constitutes them.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__jewish_national_home_primacy, zionist_institutions, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(balfour_mandate_instruments__jewish_national_home_primacy, zionist_institutions, agenda_setter).

% Arrive under immigration certificates, mostly from Eastern and Central Europe, and receive housing, employment, land leases, and membership in the emerging Jewish sector. Admission is rationed by quota and by the economic absorptive capacity test, so the benefit is real but gated. Their scope spans the diaspora they leave and the territory they enter; exit means returning to a diaspora that is often more dangerous than the destination.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__jewish_national_home_primacy, jewish_migrants, beneficiary,
    moderate, biographical, constrained, global).

% Notable families, urban merchants, and absentee owners hold much of the land and many leadership roles in Arab society. Registration and transfer law makes their holdings sellable, and sales to Jewish funds convert tenants into displaced laborers, so they carry the loss of the demographic base along with the political consequence. Their status depends on land and on the Mandate's legal order, which they cannot leave and in which they are institutionally outnumbered.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__jewish_national_home_primacy, palestinian_arab_landholders, payer,
    powerful, generational, constrained, national).

% The Arab Executive, the Supreme Muslim Council, and later the Higher Committee speak for the Arab majority, which began the Mandate as roughly nine in ten residents. They are consulted unevenly and never receive Agency-equivalent status; their representative institutions are repeatedly banned or bypassed and their leaders are exiled. Their exit is constrained: they can participate on unequal terms, refuse, or resist, and each option costs them something.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__jewish_national_home_primacy, palestinian_arab_political_leadership, payer,
    powerful, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(balfour_mandate_instruments__jewish_national_home_primacy, palestinian_arab_political_leadership, excluded).

% Fellahin cultivate land they do not own, often under absentee landlords. When land is sold to Jewish funds they are usually evicted or relocated, and the protection available through courts or ordinances is slow and partial. They have no voice in the transfer, no capital to buy, and nowhere else to go; their world is the village and its fields.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__jewish_national_home_primacy, arab_tenant_farmers, payer,
    powerless, biographical, trapped, local).

% Argue in the press and in petitions that the national home can only be secured with Arab consent and legal parity, and that a binational state is the honest outcome of the Mandate's dual obligations. They hold no seat in the Agency's executive, which is dominated by labor and liberal parties, and they are tolerated as a minority voice rather than consulted.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__jewish_national_home_primacy, jewish_binationalist_opposition, excluded,
    moderate, biographical, constrained, local).

% Reviews annual reports and petitions, questions the mandatory's interpretation, and has no enforcement power. It can name contradictions between the national home policy and the rights safeguards, and it did so repeatedly, but it cannot compel a change of course.
narrative_ontology:constraint_stakeholder(balfour_mandate_instruments__jewish_national_home_primacy, league_of_nations_permanent_mandates_commission, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(balfour_mandate_instruments__jewish_national_home_primacy, zionist_institutions).
narrative_ontology:fixing_cost_class(balfour_mandate_instruments__jewish_national_home_primacy, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Administered one territory under a single legal order (courts, currency, customs, postal service, public health, land registration), allocated immigration permits, and provided the institutional framework through which the Jewish sector ran schools, health services, labor exchanges, and settlement.
% TRANSFER_FUNCTION: Moved land title from Arab owners to Jewish national funds and settlers; moved immigration opportunity from the diaspora into the territory; moved representative authority from the Arab majority toward the Jewish Agency; and moved customs revenue to the mandatory administration that held the police power.
% ABSENT_VOICES: The Arab majority's claim to self-government was voiced but never seated at the Agency's level; the mufti and the Higher Committee were exiled or banned after 1937; tenant farmers were never consulted when land transferred. Inside the Jewish community, binationalists argued for parity and were outvoted by the Agency's institutions.
% DISAPPEARANCE_RATIONALE: If the instruments vanished overnight, the immigration regime, the land transfer machinery, the Agency's quasi-governmental functions, the British administration, and the Arab representative structures would all reorganize; the Jewish sector's schools, courts, and labor system were built on the Agency's standing, and the Arab landed economy was already being reshaped by the transfer regime.
% FOUNDING_PROBLEM: After the First World War the Allied settlement promised a Jewish national home in Palestine while the League of Nations trusteeship system sought to administer the former Ottoman territory and prepare it for self-government. The Balfour Declaration and the Mandate were meant to reconcile a Jewish refuge and political home with protection of the existing Arab population.
% FOUNDING_PROBLEM_CORROBORATION: The British Peel Commission (1937) corroborated that the Mandate's commitments were contradictory and recommended partition; the Shaw Commission and Hope-Simpson report (1930) corroborated the landless-tenant problem; the Permanent Mandates Commission repeatedly questioned the mandatory's interpretation; the 1947 UN Special Committee on Palestine corroborated the irreconcilability and recommended partition. The Zionist institutions attest the problem is still live, the Arab leadership attests it was always illegitimate and is superseded by self-determination, and neither attests for the other side.
narrative_ontology:disappearance_verdict(balfour_mandate_instruments__jewish_national_home_primacy, world_rearranges).
narrative_ontology:founding_problem_status(balfour_mandate_instruments__jewish_national_home_primacy, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(balfour_mandate_instruments__jewish_national_home_primacy, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(balfour_mandate_instruments__jewish_national_home_primacy, 'none', 1).
narrative_ontology:epsilon_provenance(balfour_mandate_instruments__jewish_national_home_primacy, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(balfour_mandate_instruments__jewish_national_home_primacy_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(balfour_mandate_instruments__jewish_national_home_primacy, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(balfour_mandate_instruments__jewish_national_home_primacy_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The story claims tangled_rope from the authoring seat: the Mandate genuinely administered a territory (courts, currency, customs, health, land registration) while the same structure moved land and immigration opportunity toward the Jewish sector and political authority away from the Arab majority. Extractiveness is authored at 0.72 and suppression at 0.78 because the arrangement's persistence depended on police and military force as well as law: the 1929 riots and the 1936-1939 revolt were suppressed with collective punishment, demolition, and mass arrest, and the land regime was enforced through courts. Theater is 0.42: the self-governing institutions promised by Article 2 were repeatedly proposed and never delivered, and the Arab Agency offer was a formality that was refused. Accessibility collapse is 0.6 and resistance 0.72: alternatives narrowed but did not vanish, and both Arab and, after 1939, Jewish resistance were real. The measurement series share one grid (1917, 1922, 1929, 1936, 1939, 1945, 1948). Base extractiveness dips at 1939 because the White Paper restricted immigration and land transfer; the dip is authored honestly rather than smoothed, and the institutional structure survived it. Theater rises as the gap between the promised institutions and the delivered ones widened. Suppression requirement peaks during the revolt's repression and stays high as enforcement turned against Jewish immigration and then insurgency after 1945.
 *
 * PERSPECTIVAL GAP:
 *   From the British administration's seat the Mandate is a trusteeship with contradictory obligations and a military bill. From the Zionist institutions' seat the same instruments are a lawful mandate to build a home, and the administration is either an enabler or an obstacle depending on the year. From the Arab landholders' and leadership's seats the instruments transfer the country's demographic base and political future under foreign protection, and the Agency's quasi-governmental status is the proof that the Mandate is not neutral. From the tenant farmers' seat the constraint is simply the eviction notice. The engine computes these divergences from power, exit options, and roles; this story does not author per-seat types.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries are the Zionist institutions (organized, quasi-governmental) and Jewish migrants (moderate, admitted under quota); they receive land, status, and opportunity, so their directionality sits toward the beneficiary end despite constrained exits. The payers are the Arab landholders, the Arab political leadership, and the tenant farmers; each bears a transfer of land, status, or livelihood, and the tenant farmers, trapped and powerless, sit closest to the full-target end. The British administration is the agenda setter: it collects customs revenue and strategic position while bearing military costs, so its position is roughly symmetric. The Mandates Commission is analytical: it observes without collecting or paying. The receipt of the gains is the Zionist institutions rather than diffuse: the National Fund holds the land and the Agency holds the status.
 *
 * MANDATROPHY ANALYSIS:
 *   The Mandate's original trusteeship function, preparing the territory for self-government, atrophied as the Agency's institutions grew and the British administration oscillated between interpretation and repression; by 1947 Britain handed the problem to the United Nations. The classification avoids two errors. It is not called pure rope because the coordination benefited a minority at the majority's expense and required force. It is not called pure snare because the administration performed real government functions that many residents relied on and because the Jewish sector's institutions were genuinely built, not a cover. It is not a piton because concentrated beneficiaries actively maintained the structure and concentrated payers actively resisted it. Whether the mandate outlived its function is contested; the R5 status is authored as contested rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement between the kernel readings actually sit: in the priority of the national-home obligation, in the scope of the non-prejudice clause, or in who holds interpretive authority?',
    'Comparative reading of the Mandate text against the mandatory''s white papers (Churchill 1922, Passfield 1930, MacDonald 1939), the Mandates Commission''s questions, and the Agency''s petitions.',
    'If the disagreement sits in priority, this reading''s beneficiary and victim structure holds. If it sits in interpretive authority, the mandatory_interpretive_discretion reading describes the operational arrangement and this reading describes a claim about it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement across readings').

omega_variable(
    national_home_scope,
    'Did national home mean a cultural and religious refuge with civil rights, or a state in formation requiring a demographic majority and territorial control?',
    'The record of mandatory practice: the Agency''s Article 4 status, immigration certificates, land purchase facilitation, Hebrew labor, and the 1942 Biltmore demand for a commonwealth.',
    'If the narrower meaning is correct, the extraction is much lower and the classification moves toward rope; if the wider meaning is correct, the high-extraction reading is supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(national_home_scope, conceptual, 'Scope of the national home concept').

omega_variable(
    absorptive_capacity_sincerity,
    'Was the economic absorptive capacity test for immigration a genuine welfare test or a demographic control mechanism applied selectively?',
    'Comparative wage, unemployment, and citrus-employment data for Arab and Jewish workers in the 1930s, together with the Peel Commission''s assessment.',
    'If the test was a fig leaf, suppression is higher than measured; if it was a real constraint, the mandatory discretion reading gains support and extraction is lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(absorptive_capacity_sincerity, empirical, 'Sincerity of the absorptive capacity criterion').

omega_variable(
    suppression_mechanism,
    'Is the Mandate''s suppression primarily structural (land law, immigration control, unequal representation) or coercive (police, military, collective punishment)?',
    'Compare the legal transfer machinery with the military record of 1929, 1936-1939, and 1945-1948; then observe whether suppression persists in the successor legal orders after British troops leave.',
    'If structural, the arrangement survives the removal of troops, as the successor states'' military government over Arabs suggests; if coercive, 1948 should have dissolved it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus coercive suppression').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(balfour_mandate_instruments__jewish_national_home_primacy, 1917, 1948).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(balf_tr_t1917, balfour_mandate_instruments__jewish_national_home_primacy, theater_ratio, 1917, 0.1).
narrative_ontology:measurement(balf_tr_t1922, balfour_mandate_instruments__jewish_national_home_primacy, theater_ratio, 1922, 0.2).
narrative_ontology:measurement(balf_tr_t1929, balfour_mandate_instruments__jewish_national_home_primacy, theater_ratio, 1929, 0.26).
narrative_ontology:measurement(balf_tr_t1936, balfour_mandate_instruments__jewish_national_home_primacy, theater_ratio, 1936, 0.33).
narrative_ontology:measurement(balf_tr_t1939, balfour_mandate_instruments__jewish_national_home_primacy, theater_ratio, 1939, 0.37).
narrative_ontology:measurement(balf_tr_t1945, balfour_mandate_instruments__jewish_national_home_primacy, theater_ratio, 1945, 0.4).
narrative_ontology:measurement(balf_tr_t1948, balfour_mandate_instruments__jewish_national_home_primacy, theater_ratio, 1948, 0.42).

% Extraction over time
narrative_ontology:measurement(balf_be_t1917, balfour_mandate_instruments__jewish_national_home_primacy, base_extractiveness, 1917, 0.5).
narrative_ontology:measurement(balf_be_t1922, balfour_mandate_instruments__jewish_national_home_primacy, base_extractiveness, 1922, 0.56).
narrative_ontology:measurement(balf_be_t1929, balfour_mandate_instruments__jewish_national_home_primacy, base_extractiveness, 1929, 0.62).
narrative_ontology:measurement(balf_be_t1936, balfour_mandate_instruments__jewish_national_home_primacy, base_extractiveness, 1936, 0.69).
narrative_ontology:measurement(balf_be_t1939, balfour_mandate_instruments__jewish_national_home_primacy, base_extractiveness, 1939, 0.66).
narrative_ontology:measurement(balf_be_t1945, balfour_mandate_instruments__jewish_national_home_primacy, base_extractiveness, 1945, 0.7).
narrative_ontology:measurement(balf_be_t1948, balfour_mandate_instruments__jewish_national_home_primacy, base_extractiveness, 1948, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(balf_su_t1917, balfour_mandate_instruments__jewish_national_home_primacy, suppression_requirement, 1917, 0.3).
narrative_ontology:measurement(balf_su_t1922, balfour_mandate_instruments__jewish_national_home_primacy, suppression_requirement, 1922, 0.38).
narrative_ontology:measurement(balf_su_t1929, balfour_mandate_instruments__jewish_national_home_primacy, suppression_requirement, 1929, 0.52).
narrative_ontology:measurement(balf_su_t1936, balfour_mandate_instruments__jewish_national_home_primacy, suppression_requirement, 1936, 0.76).
narrative_ontology:measurement(balf_su_t1939, balfour_mandate_instruments__jewish_national_home_primacy, suppression_requirement, 1939, 0.82).
narrative_ontology:measurement(balf_su_t1945, balfour_mandate_instruments__jewish_national_home_primacy, suppression_requirement, 1945, 0.8).
narrative_ontology:measurement(balf_su_t1948, balfour_mandate_instruments__jewish_national_home_primacy, suppression_requirement, 1948, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(balfour_mandate_instruments__jewish_national_home_primacy, enforcement_mechanism).
narrative_ontology:affects_constraint(balfour_mandate_instruments__jewish_national_home_primacy, balfour_mandate_instruments__dual_obligation_indigenous_rights).
narrative_ontology:affects_constraint(balfour_mandate_instruments__jewish_national_home_primacy, balfour_mandate_instruments__mandatory_interpretive_discretion).

% DUAL FORMULATION NOTE:
% The balfour_mandate_instruments kernel decomposes into three readings of the same text: primacy of the national home (this story), dual obligation to indigenous rights, and mandatory interpretive discretion. The readings share the kernel but not the epsilon: the primacy reading describes a transforming arrangement, the dual-obligation reading describes an arrangement whose protective obligations were violated, and the discretion reading describes the administrative system that adjudicated between them. Each is authored as a separate constraint with its own agents and metrics.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
