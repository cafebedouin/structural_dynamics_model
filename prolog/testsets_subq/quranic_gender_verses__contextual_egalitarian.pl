% ============================================================================
% CONSTRAINT STORY: quranic_gender_verses__contextual_egalitarian
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_quranic_gender_verses__contextual_egalitarian, []).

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
 *   constraint_id: quranic_gender_verses__contextual_egalitarian
 *   human_readable: Gendered Qur'anic Family-Law Regime Read as Contextual Progressive Steps Under Maqasid Equity
 *   domain: religious/legal/gender
 *
 * SUMMARY:
 *   The gendered verses of the Qur'an that allocate inheritance (4:11),
 *   weight testimony (2:282), and assign marital authority (4:34) have been
 *   read for centuries as direct legal rules. This constraint is the standing
 *   family-law interpretive regime built on that reading, assessed through
 *   the contextual-egalitarian reading: the verses are historically situated
 *   progressive steps within seventh-century Arabia, and the binding intent
 *   is the Qur'an's overarching equity (maqasid), so specific rules must be
 *   reinterpreted as the conditions that produced them change. From this seat
 *   the regime delivers genuine coordination - an enforceable law of
 *   marriage, maintenance, filiation, and succession where pre-Islamic custom
 *   gave women and minors no fixed claims - while distributing its costs
 *   asymmetrically: women bear inheritance and testimony differentials,
 *   divorce asymmetry, and obedience obligations, while male guardians and
 *   the credentialed interpretive establishment collect the material and
 *   jurisdictional gains. The measured interval runs from the first
 *   codifications of family law in the early twentieth century (t=0) to the
 *   contemporary reform era (t=30).
 *
 * KEY AGENTS:
 *   - classical_fuqaha_establishment: agenda setter and institutional gainer (institutional power / constrained exit) - derives, credentials, and adjudicates the rules
 *   - state_family_law_legislatures: second institutional agenda setter (institutional / arbitrage) - codifies and selects among madhhab opinions
 *   - male_guardians: concentrated gainer (powerful / mobile) - holds guardianship, divorce initiative, and the larger shares
 *   - women_under_guardianship: primary cost bearer (powerless / constrained) - carries obedience obligations and divorce asymmetry
 *   - female_heirs_and_witnesses: primary cost bearer (powerless / constrained) - carries the inheritance and testimony differentials
 *   - reformist_maqasid_scholars: excluded interpretive challenger (moderate / constrained) - holds credentials but not operative authority
 *   - muslim_women_rights_organizations: excluded organized voice (organized / constrained) - litigates and documents without interpretive authority
 *   - international_human_rights_bodies: analytical observer (institutional / analytical) - reviews state compliance without enforcement power
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(quranic_gender_verses__contextual_egalitarian, 0.58).
domain_priors:suppression_score(quranic_gender_verses__contextual_egalitarian, 0.72).
domain_priors:theater_ratio(quranic_gender_verses__contextual_egalitarian, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(quranic_gender_verses__contextual_egalitarian, extractiveness, 0.58).
narrative_ontology:constraint_metric(quranic_gender_verses__contextual_egalitarian, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(quranic_gender_verses__contextual_egalitarian, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(quranic_gender_verses__contextual_egalitarian, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(quranic_gender_verses__contextual_egalitarian, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(quranic_gender_verses__contextual_egalitarian, tangled_rope).
narrative_ontology:human_readable(quranic_gender_verses__contextual_egalitarian, "Gendered Qur'anic Family-Law Regime Read as Contextual Progressive Steps Under Maqasid Equity").
narrative_ontology:topic_domain(quranic_gender_verses__contextual_egalitarian, "religious/legal/gender").

domain_priors:requires_active_enforcement(quranic_gender_verses__contextual_egalitarian).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(quranic_gender_verses__contextual_egalitarian, '14003cef-727d-4189-a0dd-6a6eb7a6200a').
narrative_ontology:cs_kernel_codification('14003cef-727d-4189-a0dd-6a6eb7a6200a', fixed_text).
narrative_ontology:cs_authority_grounding('14003cef-727d-4189-a0dd-6a6eb7a6200a', lineage).
narrative_ontology:cs_interpretation_layer_present('14003cef-727d-4189-a0dd-6a6eb7a6200a').
narrative_ontology:cs_reading_relation('14003cef-727d-4189-a0dd-6a6eb7a6200a', quranic_gender_verses__literal_hierarchical, forecloses).
narrative_ontology:cs_reading_relation('14003cef-727d-4189-a0dd-6a6eb7a6200a', quranic_gender_verses__progressive_abrogation, coexists_with).
narrative_ontology:cs_axiom('14003cef-727d-4189-a0dd-6a6eb7a6200a', foundational, maqasid_equity_governs_explicit_rules).
narrative_ontology:cs_axiom_status(maqasid_equity_governs_explicit_rules, holdable).
narrative_ontology:cs_axiom_grounding('14003cef-727d-4189-a0dd-6a6eb7a6200a', maqasid_equity_governs_explicit_rules, theological).
narrative_ontology:cs_axiom('14003cef-727d-4189-a0dd-6a6eb7a6200a', foundational, verse_scope_is_context_bound).
narrative_ontology:cs_axiom_status(verse_scope_is_context_bound, holdable).
narrative_ontology:cs_axiom_grounding('14003cef-727d-4189-a0dd-6a6eb7a6200a', verse_scope_is_context_bound, empirically_contingent).
narrative_ontology:cs_reference_frame('14003cef-727d-4189-a0dd-6a6eb7a6200a', historically_situated_progressive_revelation).
narrative_ontology:cs_drift_state('14003cef-727d-4189-a0dd-6a6eb7a6200a', contemporary_codified_family_law, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('14003cef-727d-4189-a0dd-6a6eb7a6200a', '').
narrative_ontology:cs_kernel_id(quranic_gender_verses__contextual_egalitarian, quranic_gender_verses).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(quranic_gender_verses__contextual_egalitarian, male_guardians).
narrative_ontology:constraint_beneficiary(quranic_gender_verses__contextual_egalitarian, classical_fuqaha_establishment).
narrative_ontology:constraint_victim(quranic_gender_verses__contextual_egalitarian, women_under_guardianship).
narrative_ontology:constraint_victim(quranic_gender_verses__contextual_egalitarian, female_heirs_and_witnesses).
narrative_ontology:constraint_vindicates(quranic_gender_verses__contextual_egalitarian, qiwama_guardianship_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Derives the operative rules from 4:11, 2:282, and 4:34, credentials who may speak, staffs the family courts, and issues the fatwas that state codes adopt. It collects offices, fees, and deference, and its standing is bound to the continuity of the tradition it administers: departing from that tradition would cost it the authority that defines its profession.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__contextual_egalitarian, classical_fuqaha_establishment, agenda_setter,
    institutional, generational, constrained, continental).

% Codifies and amends family law by selecting among madhhab opinions. It can enact maqasid-based reform in part (as Morocco did in 2004) or entrench the classical rules, depending on the governing coalition. It has more interpretive room than any single cleric because it can combine opinions, but it depends on clerical legitimation and pays a mobilizational price if it moves quickly.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__contextual_egalitarian, state_family_law_legislatures, agenda_setter,
    institutional, generational, arbitrage, national).

% Fathers and husbands who hold guardianship in marriage contracting, carry the divorce initiative, take the larger shares and the residue of the estate, and exercise the household authority the verses assign them, in exchange for maintenance and protection. Their position is the easiest to leave: if a jurisdiction restrains them they can shop among courts, marry elsewhere, or fall back on custom.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__contextual_egalitarian, male_guardians, beneficiary,
    powerful, biographical, mobile, national).

% Women whose marriage, divorce, mobility, and custody are mediated by a guardian or a court. They carry the asymmetry in divorce initiative (a wife seeking khul' returns her dower; judicial divorce requires proving harm in most classical doctrines), obedience obligations, and unilateral polygyny. They can litigate, educate themselves, migrate, or negotiate, but each route costs materially and socially, and for women without family support or income the same routes are effectively closed.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__contextual_egalitarian, women_under_guardianship, payer,
    powerless, biographical, constrained, national).

% Daughters, sisters, and wives entitled to fixed shares - half a son's portion where the Qur'anic rule of 4:11 applies - and women whose testimony in financial matters counts as half a man's under the classical reading of 2:282. The costs are economic and decisional at once: shares shape how capital passes between generations, and the witness rule shapes who can pursue a debt claim in court.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__contextual_egalitarian, female_heirs_and_witnesses, payer,
    powerless, biographical, constrained, national).

% Hold credentials within the tradition but read the gendered verses as contextually situated means toward the Qur'an's equity principles, arguing that the overarching intent governs the specific rule. They are present in universities, some state councils, and civil society, but they do not control the family courts. Their costs are professional and communal: accusations of deviation, loss of appointment, and in some jurisdictions legal risk.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__contextual_egalitarian, reformist_maqasid_scholars, excluded,
    moderate, generational, constrained, global).

% Coalitions that litigate, document, train, and advocate for reform, and that speak for the seats kept out of interpretive authority. They have organized power and public reach but no seat on the bench or in the councils that codify. They bear the direct costs of contestation: restricted funding, smear campaigns, registration and travel limits, and sometimes threats to staff.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__contextual_egalitarian, muslim_women_rights_organizations, excluded,
    organized, biographical, constrained, national).

% Treaty bodies and UN mechanisms (for example the CEDAW Committee) that review state compliance, receive submissions from organizations, and issue concluding observations on guardianship, inheritance, and testimony rules. They hold normative authority but no power over family law, and their interventions are refracted through the reservations many states entered to CEDAW Article 16.
narrative_ontology:constraint_stakeholder(quranic_gender_verses__contextual_egalitarian, international_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(quranic_gender_verses__contextual_egalitarian, male_guardians).
narrative_ontology:fixing_cost_class(quranic_gender_verses__contextual_egalitarian, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides an enforceable law of marriage, maintenance, filiation, and succession in a community that otherwise has no fixed shares for women and minors, and coordinates communal identity and ritual continuity around a shared authoritative text.
% TRANSFER_FUNCTION: Moves three things: (1) economic value - inheritance shares and the agnatic residue, dower, maintenance - toward male guardians and agnatic heirs and away from women and junior kin; (2) decision rights - divorce initiative, custody, marriage consent - toward husbands, guardians, and courts and away from women; (3) interpretive authority - who may say what the text means - toward credentialed clerics and state muftis and away from lay believers, women exegetes, and dissenting scholars.
% ABSENT_VOICES: Women exegetes and lay women's testimony in the formation of the rules; enslaved women, whose shares and witness status were historically different again; dissenting muftis who read 4:34 as non-coercive; apostates, converts, and non-Muslim observers. They are absent from the ijaza networks, the bench, and the codification councils; where they speak, it is through litigation and NGOs rather than through interpretive authority.
% DISAPPEARANCE_RATIONALE: Marriage contracts, dowers, custody, inheritance transmission, and waqf arrangements are all legally organized through this regime, and courts, notaries, and clerical offices exist to administer it. Overnight disappearance would force rapid rebuilding of succession and marital property law, would shift women's material position in both directions (gaining shares and divorce access, possibly losing maintenance claims), and would remove a major source of state and clerical legitimacy - the world rearranges rather than stays the same.
% FOUNDING_PROBLEM: Pre-Islamic Arabian custom concentrated succession in the agnatic male line, excluded women and minors from inheritance, permitted unlimited polygyny and arbitrary divorce, imposed no maintenance obligations, and gave the wife no fixed claim in the husband's estate. The verses fixed shares, limited polygyny, imposed maintenance, and recognized women's property and witness standing - progressive steps that also presupposed the male-headed household they regulated.
% FOUNDING_PROBLEM_CORROBORATION: Outside the beneficiary set: (a) the classical exegetical record itself (al-Tabari, al-Qurtubi) preserves the jahiliyya baseline and so documents the founding problem independently of modern readings; (b) academic historians of early Islam (Leila Ahmed, Kecia Ali, Asma Barlas, and non-Muslim scholars of Qur'anic law) corroborate that the verses were reformist relative to their context while also noting the household structure they presuppose; (c) women's organizations attest that the original problem is substantially addressed while a new one - persisted hierarchy - remains. Inside the beneficiary set, the classical establishment attests that the problem is still live and the rules still necessary. No single seat attests the whole genealogy.
narrative_ontology:disappearance_verdict(quranic_gender_verses__contextual_egalitarian, world_rearranges).
narrative_ontology:founding_problem_status(quranic_gender_verses__contextual_egalitarian, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(quranic_gender_verses__contextual_egalitarian, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(quranic_gender_verses__contextual_egalitarian, 'none', 1).
narrative_ontology:epsilon_provenance(quranic_gender_verses__contextual_egalitarian, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(quranic_gender_verses__contextual_egalitarian_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(quranic_gender_verses__contextual_egalitarian, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(quranic_gender_verses__contextual_egalitarian_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction (0.58) is moderate because the regime does not expropriate everything: it imposes maintenance, dower, and fixed shares, coordinates succession, and resolves disputes. But it reserves the divorce initiative, the agnatic residue, and the larger shares for men and gates women's marriage and mobility through guardianship. Suppression (0.72) is high because noncompliance meets courts, guardians, and communal sanction, and interpretive authority is gated by ijaza credentials - in some jurisdictions by apostasy or blasphemy risk - so alternatives are not merely disfavored but costly to hold. Theater (0.38) is moderate: the formal apparatus (syllogistic derivation, procedural court ritual, the rhetoric of protection) has partly decoupled from function as states, insurance, and welfare take over protective tasks while discretionary authority persists, yet the formality is not empty. Accessibility collapse (0.45): alternatives exist (other madhhabs, maqasid readings, civil regimes, migration) but each is costly, so alternatives are partly rather than fully collapsed. Resistance (0.55): contestation runs in both directions, with women's organizations and reformist scholars pressing for reform while traditionalists press against it. The vindicated proposition qiwama_guardianship_doctrine is the establishment's claim that the arrangement upholds male guardianship as the condition of family order; it is a proposition, not an agent, and collects no rents.
 *
 * PERSPECTIVAL GAP:
 *   The same regime computes differently by seat. From the establishment's seat it is a given, divinely grounded order - a transmitted discipline that protects dependents - and it reads as coordination with high legitimacy. From the state's seat it is a governance instrument: legitimacy-conferring but also a limit on legislative autonomy, since states can select among opinions yet cannot openly abandon the framework. From male guardians' seat it is largely subsidy: rights with obligations they can discharge by payment or by custom. From women's seat it is enforced extraction: legal rather than merely customary costs, with exits that are formally available but materially expensive. The engine computes each seat's type from power, exit options, and the beneficiary/victim declarations rather than from any seat's self-description.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary side: male_guardians (powerful, mobile) collect the larger shares, the divorce initiative, and guardianship, and their exit is easy, so their directionality sits near the beneficiary end. classical_fuqaha_establishment (institutional, constrained) also collects offices, fees, and deference, but its authority is bound to the tradition it administers, so its d is not at the extreme beneficiary end. Target side: women_under_guardianship and female_heirs_and_witnesses (powerless, constrained) bear the costs with costly exit, so their d sits near the target end; for women without family or income the same exit path is effectively closed and d approaches full target. Reformist scholars and women's organizations sit mid-range: they do not collect from the arrangement, but they are not its primary targets either - they are excluded from interpretive authority and bear the costs of contestation. International human rights bodies are analytical: they neither collect nor pay.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem of the arrangement - unregulated pre-Islamic marriage, unlimited polygyny, and the exclusion of women and minors from succession - is substantially addressed by most accounts, while the discretionary authority built over it persists. That is a mandatrophy signature. The classification is tangled rope rather than piton because the gains are not diffuse: they concentrate in identifiable seats (male guardians, the interpretive establishment), and the theater ratio (0.38) is well below what purely theatrical maintenance would show. It is tangled rope rather than snare because the coordination function is real and continuous - succession and marriage need an enforceable law - and not merely cover. gain_flow names male_guardians rather than diffuse, and fixing_cost is prohibitive: no state can abolish the framework without enormous legitimation cost, which is why reforms arrive as partial selection among opinions rather than as removal. If gain_flow were diffuse and fixing_cost prohibitive, the same metrics would describe a piton; the receipt surface distinguishes them. The reading's own program is to reinterpret the rules under maqasid, which would lower extraction for the women's seats without abolishing the coordination function.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'How much of the measured extraction belongs to the kernel text itself and how much to the interpretive stratum layered over it, and how would the sibling readings reallocate the beneficiary and victim sets?',
    'Compare jurisdictions whose family-law codes adopt maqasid-based reform against those codifying classical rules, holding the text constant; and compare the epsilon each sibling reading authors for the same standing arrangement.',
    'If extraction is located in the interpretive stratum, this reading''s epsilon for the text is near zero and reform is an interpretive rather than a textual project; if it is located in the explicit rules, the egalitarian reading''s epsilon for the standing arrangement is higher and the reform project is more radical.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Where the extraction is located: kernel text versus interpretive stratum.').

omega_variable(
    maqasid_determinacy,
    'Are the maqasid equity principles determinate enough to generate specific family-law rules, or do they underdetermine outcomes and leave the interpreter''s priors in control?',
    'Compare reforms justified by maqasid across jurisdictions (Tunisia 1956, Morocco 2004, Indonesian counter-legal drafting) to see whether the same principles converge on the same rules.',
    'If indeterminate, the contextual reading transfers discretionary power from the classical establishment to a new interpretive class rather than dissolving the extraction, and the claimed reduction in epsilon is overstated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(maqasid_determinacy, conceptual, 'Whether maqasid principles are rule-determinate or leave discretion in place.').

omega_variable(
    women_exit_real_or_nominal,
    'Do women''s formal exit options (khul'', judicial divorce, courts, migration, civil marriage in some states) materially reduce their target directionality, or is exit so costly that ''constrained'' understates the trap?',
    'Measure post-exit outcomes (economic, custody, social standing) for women who litigate or migrate, compared with in-marriage outcomes.',
    'If exit is effectively nominal, the women''s seats move from constrained toward trapped or identity-locked and effective extraction rises; if exit is real, their d falls and the arrangement looks more like negotiated coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(women_exit_real_or_nominal, empirical, 'Whether women''s exit options are real or nominal.').

omega_variable(
    founding_problem_liveness,
    'Is the founding problem (unregulated pre-Islamic marriage and inheritance arbitrariness) solved, so that the arrangement now persists mainly as discretionary authority?',
    'Compare the seventh-century baseline with the functions the arrangement still performs (marriage registration, maintenance, filiation, custody) and with the functions now performed by states and welfare institutions.',
    'If solved, the arrangement is capture persisting past its function, which pushes the classification toward snare or piton; if live, it remains genuine coordination.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founding_problem_liveness, empirical, 'Whether the arrangement''s founding problem is still live or has been overtaken.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(quranic_gender_verses__contextual_egalitarian, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(qura_tr_t0, quranic_gender_verses__contextual_egalitarian, theater_ratio, 0, 0.22).
narrative_ontology:measurement(qura_tr_t6, quranic_gender_verses__contextual_egalitarian, theater_ratio, 6, 0.26).
narrative_ontology:measurement(qura_tr_t12, quranic_gender_verses__contextual_egalitarian, theater_ratio, 12, 0.3).
narrative_ontology:measurement(qura_tr_t18, quranic_gender_verses__contextual_egalitarian, theater_ratio, 18, 0.33).
narrative_ontology:measurement(qura_tr_t24, quranic_gender_verses__contextual_egalitarian, theater_ratio, 24, 0.36).
narrative_ontology:measurement(qura_tr_t30, quranic_gender_verses__contextual_egalitarian, theater_ratio, 30, 0.38).

% Extraction over time
narrative_ontology:measurement(qura_be_t0, quranic_gender_verses__contextual_egalitarian, base_extractiveness, 0, 0.68).
narrative_ontology:measurement(qura_be_t6, quranic_gender_verses__contextual_egalitarian, base_extractiveness, 6, 0.7).
narrative_ontology:measurement(qura_be_t12, quranic_gender_verses__contextual_egalitarian, base_extractiveness, 12, 0.72).
narrative_ontology:measurement(qura_be_t18, quranic_gender_verses__contextual_egalitarian, base_extractiveness, 18, 0.66).
narrative_ontology:measurement(qura_be_t24, quranic_gender_verses__contextual_egalitarian, base_extractiveness, 24, 0.61).
narrative_ontology:measurement(qura_be_t30, quranic_gender_verses__contextual_egalitarian, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(qura_su_t0, quranic_gender_verses__contextual_egalitarian, suppression_requirement, 0, 0.62).
narrative_ontology:measurement(qura_su_t6, quranic_gender_verses__contextual_egalitarian, suppression_requirement, 6, 0.66).
narrative_ontology:measurement(qura_su_t12, quranic_gender_verses__contextual_egalitarian, suppression_requirement, 12, 0.7).
narrative_ontology:measurement(qura_su_t18, quranic_gender_verses__contextual_egalitarian, suppression_requirement, 18, 0.72).
narrative_ontology:measurement(qura_su_t24, quranic_gender_verses__contextual_egalitarian, suppression_requirement, 24, 0.73).
narrative_ontology:measurement(qura_su_t30, quranic_gender_verses__contextual_egalitarian, suppression_requirement, 30, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(quranic_gender_verses__contextual_egalitarian, enforcement_mechanism).
narrative_ontology:affects_constraint(quranic_gender_verses__contextual_egalitarian, quranic_gender_verses__literal_hierarchical).
narrative_ontology:affects_constraint(quranic_gender_verses__contextual_egalitarian, quranic_gender_verses__progressive_abrogation).

% DUAL FORMULATION NOTE:
% The kernel quranic_gender_verses is decomposed into three readings because the same verses yield structurally different constraints under different hermeneutics: literal_hierarchical (verses as timeless differentiated rules), progressive_abrogation (later egalitarian principles supersede earlier rules via naskh), and contextual_egalitarian (verses as historically situated steps governed by maqasid). Each reading carries its own epsilon, beneficiary/victim structure, and interpretive authority set; they are linked as a family rather than averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
