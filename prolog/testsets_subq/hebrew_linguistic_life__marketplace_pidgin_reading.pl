% ============================================================================
% CONSTRAINT STORY: hebrew_linguistic_life__marketplace_pidgin_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_hebrew_linguistic_life__marketplace_pidgin_reading, []).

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
 *   constraint_id: hebrew_linguistic_life__marketplace_pidgin_reading
 *   human_readable: Hebrew Linguistic Life as Marketplace Contact Medium
 *   domain: linguistic/religious/national
 *
 * SUMMARY:
 *   Jerusalem before 1880 is a city of mutually unintelligible Jewish
 *   vernaculars, Judeo-Spanish, Yiddish, Judeo-Arabic, Greek, and Italian,
 *   sharing one scriptural corpus, one legal system, and one market. This
 *   file reads Hebrew's life in that setting as the function it performs
 *   there: a stripped contact medium, continuously adapted from Medieval
 *   Hebrew and thickened with Aramaic and local loanwords, used in the
 *   bazaars, among brokers, and in the rabbinical courts where men from
 *   different speech communities must transact and litigate. On this reading
 *   liveness is measured by whether the language carries practical
 *   coordination across community lines: the register is nobody's mother
 *   tongue, its speakers are mostly adults with practical rather than scribal
 *   competence, and it contracts and expands with the domains it serves. The
 *   institutions that adjudicate its legitimacy, the rabbinic-scribal
 *   establishment that owns the sacred register and, from the 1880s, the
 *   nationalizing language planners who build schools, dictionaries, and a
 *   standard, both apply criteria the market register does not meet, and both
 *   are staffed by people whose standing depends on those criteria. Metrics
 *   are authored for the whole arrangement, not for the market register
 *   alone; the claimed type and the metric values are authored independently
 *   of each other.
 *
 * KEY AGENTS:
 *   - jerusalem_market_traders: primary target (powerless/constrained) - carries the working register and the stigma attached to it
 *   - rabbinic_scribal_establishment: gatekeeper and collector (institutional/constrained) - owns the sacred register and its prestige
 *   - zionist_language_planners: standard-setter and collector (organized/arbitrage) - builds the national vernacular and administers the criterion
 *   - first_native_hebrew_generation: certified beneficiary (moderate/constrained) - supplies the evidence of liveness
 *   - yiddish_and_ladino_vernacular_speakers: target (organized/constrained) - bears the Hebrew-only campaigns
 *   - women_traders_without_hebrew_lettering: absent seat (powerless/constrained) - outside the literacy that defines legitimacy
 *   - historical_sociolinguists: analytical observer (analytical/analytical) - reconstructs the spoken record
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(hebrew_linguistic_life__marketplace_pidgin_reading, 0.58).
domain_priors:suppression_score(hebrew_linguistic_life__marketplace_pidgin_reading, 0.42).
domain_priors:theater_ratio(hebrew_linguistic_life__marketplace_pidgin_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(hebrew_linguistic_life__marketplace_pidgin_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(hebrew_linguistic_life__marketplace_pidgin_reading, suppression_requirement, 0.42).
narrative_ontology:constraint_metric(hebrew_linguistic_life__marketplace_pidgin_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(hebrew_linguistic_life__marketplace_pidgin_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(hebrew_linguistic_life__marketplace_pidgin_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(hebrew_linguistic_life__marketplace_pidgin_reading, tangled_rope).
narrative_ontology:human_readable(hebrew_linguistic_life__marketplace_pidgin_reading, "Hebrew Linguistic Life as Marketplace Contact Medium").
narrative_ontology:topic_domain(hebrew_linguistic_life__marketplace_pidgin_reading, "linguistic/religious/national").

domain_priors:requires_active_enforcement(hebrew_linguistic_life__marketplace_pidgin_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(hebrew_linguistic_life__marketplace_pidgin_reading, 'e93c9608-e542-45b4-a5af-1d949cc99230').
narrative_ontology:cs_kernel_codification('e93c9608-e542-45b4-a5af-1d949cc99230', implicit).
narrative_ontology:cs_authority_grounding('e93c9608-e542-45b4-a5af-1d949cc99230', practice).
narrative_ontology:cs_reading_relation('e93c9608-e542-45b4-a5af-1d949cc99230', hebrew_linguistic_life__native_generational_reading, forecloses).
narrative_ontology:cs_reading_relation('e93c9608-e542-45b4-a5af-1d949cc99230', hebrew_linguistic_life__liturgical_preservation_reading, influences).
narrative_ontology:cs_axiom('e93c9608-e542-45b4-a5af-1d949cc99230', foundational, intercommunal_use_constitutes_liveness).
narrative_ontology:cs_axiom_status(intercommunal_use_constitutes_liveness, holdable).
narrative_ontology:cs_axiom_grounding('e93c9608-e542-45b4-a5af-1d949cc99230', intercommunal_use_constitutes_liveness, instrumental).
narrative_ontology:cs_axiom('e93c9608-e542-45b4-a5af-1d949cc99230', foundational, continuous_register_adaptation_not_revival_discontinuity).
narrative_ontology:cs_axiom_status(continuous_register_adaptation_not_revival_discontinuity, holdable).
narrative_ontology:cs_axiom_grounding('e93c9608-e542-45b4-a5af-1d949cc99230', continuous_register_adaptation_not_revival_discontinuity, empirically_contingent).
narrative_ontology:cs_reference_frame('e93c9608-e542-45b4-a5af-1d949cc99230', intercommunal_contact_vernacular).
narrative_ontology:cs_drift_state('e93c9608-e542-45b4-a5af-1d949cc99230', post_standardization_national_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e93c9608-e542-45b4-a5af-1d949cc99230', '').
narrative_ontology:cs_kernel_id(hebrew_linguistic_life__marketplace_pidgin_reading, hebrew_linguistic_life).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__marketplace_pidgin_reading, rabbinic_scribal_establishment).
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__marketplace_pidgin_reading, zionist_language_planners).
narrative_ontology:constraint_beneficiary(hebrew_linguistic_life__marketplace_pidgin_reading, first_native_hebrew_generation).
narrative_ontology:constraint_victim(hebrew_linguistic_life__marketplace_pidgin_reading, jerusalem_market_traders).
narrative_ontology:constraint_victim(hebrew_linguistic_life__marketplace_pidgin_reading, yiddish_and_ladino_vernacular_speakers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Peddlers, brokers, and shopkeepers from the Sephardi, Ashkenazi, Maghrebi, and Greek-speaking communities who meet in the bazaars and in the rabbinical courts over debts, sales, and witnesses. Their home languages are mutually unintelligible, so they share a stripped spoken Hebrew of a few hundred words, drawn from the study register and mixed with Aramaic and local Arabic, Turkish, and Romance borrowings. Their competence is practical rather than scribal, it earns them no standing, and it is commonly described by the learned as corrupt or debased. Leaving the register means paying an interpreter, depending on a relative, or losing the ability to trade and litigate across community lines.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__marketplace_pidgin_reading, jerusalem_market_traders, payer,
    powerless, biographical, constrained, local).

% The rabbinic courts, yeshivot, and scribal specialists who control literacy, legal validity, and the sacred register, deciding which Hebrew formulas are valid in marriage contracts, divorces, and commercial deeds. Their standing rests on the register's prestige, so market speech is either beneath notice or a threat to it. They can rule on the language but cannot step outside the order of prestige their position depends on, and after the 1880s they are progressively displaced by secular institutions that take over the standard.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__marketplace_pidgin_reading, rabbinic_scribal_establishment, agenda_setter,
    institutional, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(hebrew_linguistic_life__marketplace_pidgin_reading, rabbinic_scribal_establishment, beneficiary).

% Teachers, journalists, textbook writers, and movement officials who from the 1880s build Hebrew schools, dictionaries, newspapers, and eventually a language authority. They need a spoken vernacular, so they mine the traditional registers and the market fragments for words while presenting the language as newly revived. They can move between ideological registers, institutions, and funding sources, and the project's success brings them posts, budgets, and authority over the standard.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__marketplace_pidgin_reading, zionist_language_planners, agenda_setter,
    organized, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(hebrew_linguistic_life__marketplace_pidgin_reading, zionist_language_planners, beneficiary).

% Children born into Hebrew-speaking households from the 1890s onward, whose mother tongue is Hebrew and whose existence is treated as the proof that the language lives. They inherit the standing of authentic speakers along with the standard's discipline over their own speech; the traditional registers are less available to them than to the market generation, and their social identity is bound up with the language's success.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__marketplace_pidgin_reading, first_native_hebrew_generation, beneficiary,
    moderate, biographical, constrained, national).

% Immigrants and settled communities whose daily language is Yiddish, Ladino, Judeo-Arabic, or Greek, and who carry the costs of the Hebrew-only campaigns: schools and newspapers lose funding, their speech is treated as exile jargon, and their children are pushed into the new medium. They have their own parties, press, unions, and schools, and many of them resist explicitly, but the labor market and the new school system make the switch increasingly unavoidable.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__marketplace_pidgin_reading, yiddish_and_ladino_vernacular_speakers, payer,
    organized, biographical, constrained, continental).

% Women who sell produce, textiles, and household goods and manage household economies, but who stand largely outside the male study system that grants Hebrew literacy. Their market competence runs through Ladino, Arabic, Yiddish, or Greek with only fragments of the prayer register. They have something at stake in what counts as the community's language and no seat in the bodies that decide it.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__marketplace_pidgin_reading, women_traders_without_hebrew_lettering, excluded,
    powerless, biographical, constrained, local).

% Scholars of language contact, Jewish languages, and Hebrew history who reconstruct the spoken record from responsa, court registers, traveler and missionary accounts, and manuscript fragments. They hold no share of the language's institutional resources, though individual careers and schools of interpretation depend on which account of continuity prevails.
narrative_ontology:constraint_stakeholder(hebrew_linguistic_life__marketplace_pidgin_reading, historical_sociolinguists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(hebrew_linguistic_life__marketplace_pidgin_reading, zionist_language_planners).
narrative_ontology:fixing_cost_class(hebrew_linguistic_life__marketplace_pidgin_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared spoken medium for exchange, contracting, witnessing, and ritual participation among Jews whose home languages are mutually unintelligible, so that a transaction between a Ladino-speaking merchant and a Yiddish-speaking peddler can be completed without an interpreter and a legal quorum can conduct business across community lines.
% TRANSFER_FUNCTION: Moves intelligibility outward from the market to the wider community, and moves prestige and communal resources upward from the working speakers to whoever controls the legitimate register; after the 1880s it moves the same resources toward the standardizing institutions and the certified native-speaking cohort, while Yiddish, Ladino, and Judeo-Arabic speakers transfer their communicative labor into a Hebrew medium whose authority they do not hold.
% ABSENT_VOICES: Women traders and the unlettered, who use the working register but sit outside the study system that defines legitimate Hebrew, and the market speakers themselves, who left no written account of their own speech; no contemporary institution holds a defense of the market register as legitimate Hebrew.
% DISAPPEARANCE_RATIONALE: If the arrangement vanished in 1880, cross-community trade, witnessing, and litigation would revert to Arabic, Yiddish, Ladino, or paid dragomans, and the standardization project would lose the spoken and lexical reservoir it drew on. The language institutions, the school system, and the native-speaking cohort that derive their standing from the arrangement would have to reorganize around a different medium.
% FOUNDING_PROBLEM: Ottoman Jerusalem's Jewish communities spoke mutually unintelligible languages while sharing one scriptural corpus, one legal system, and one market; they needed a common spoken medium for commerce, court transactions, and ritual participation.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting parties by Ottoman-era travel and consular accounts, missionary reports, and rabbinic responsa about market and court transactions, and reconstructed by later sociolinguists. Revivalist historiography attests a different founding problem, a people without a spoken language, and the market speakers themselves attest nothing in writing. The accounts differ on whether the problem was inter-communal communication or national discontinuity.
narrative_ontology:disappearance_verdict(hebrew_linguistic_life__marketplace_pidgin_reading, world_rearranges).
narrative_ontology:founding_problem_status(hebrew_linguistic_life__marketplace_pidgin_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(hebrew_linguistic_life__marketplace_pidgin_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(hebrew_linguistic_life__marketplace_pidgin_reading, 'none', 1).
narrative_ontology:epsilon_provenance(hebrew_linguistic_life__marketplace_pidgin_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(hebrew_linguistic_life__marketplace_pidgin_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(hebrew_linguistic_life__marketplace_pidgin_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(hebrew_linguistic_life__marketplace_pidgin_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness ends at 0.58: the market medium itself is cheap and useful, but the arrangement governing it channels prestige, schooling, and communal funds to the sacred register and later to the standardizing institutions, and the working speakers are the unpaid substrate. Suppression ends at 0.42: the register's low status is maintained by the scribal monopoly on legitimacy and, after 1880, by the Hebrew-only campaigns against rival vernaculars through schooling, funding, and employment, not by physical coercion; Ottoman legal pluralism left real space for other vernaculars, which is why the value is moderate rather than high, and the suppression series is authored because enforcement capacity itself changes across the interval, from communal-legal discipline to a national school system and the language war. Theater ends at 0.35: formulaic legal recitation, recitation treated as proof of life, and later the revival's public spectacle, including the cult of the first native speaker, are performative work that maintains the criterion rather than the communication. Accessibility collapse 0.52 and resistance 0.38 are authored for the composite: alternatives persisted locally while becoming non-viable institutionally, and resistance came from Yiddishist and Orthodox parties and from plain inertia rather than from any organized defense of the market register, which had no advocates. The claimed type is tangled rope because the coordination is real, intelligibility is actually delivered, the asymmetric extraction is real, and both run through the same structure. All three temporal series share one seven-point grid, 1800, 1820, 1840, 1860, 1880, 1900, and 1920, so no metric is sampled on a different clock; each final value equals the corresponding base property.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the planners' seat the arrangement is a rescue: a language without a nation is given schools and children. From the market traders' seat the same structure is an unpaid service with stigma attached, competence that is used and called corrupt. From the Yiddish and Ladino speakers' seat it is dispossession: communicative labor transferred into a medium whose authority they do not hold. From the rabbinic seat it is profanation followed by displacement, since the market register cheapens the sacred one and the nationalizers then take the register away from the rabbis. The native-born cohort inherits the status and the standard's discipline at once. The engine computes per-seat classifications from power and exit; this reading does not adjudicate between seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the seats whose standing rises with whichever criterion of legitimacy holds: the rabbinic-scribal establishment, which owns the sacred register; the nationalizing planners, who own the new standard; and the native-born cohort, certified as the evidence of life. All of them sit near the subsidy end, since the arrangement legitimizes their authority. Victims are the seats that bear the costs: market traders, powerless and constrained and local, sit nearest the full-target end because the arrangement takes their competence and returns stigma, with almost no exit; Yiddish and Ladino speakers are targets too but organized, with parties, press, and schools, so their directionality sits slightly less than fully target-side. Women traders are excluded from the conversation about liveness rather than party to it, and the sociolinguists are analytical, neither collecting nor paying. No overrides are declared: the derivation from beneficiary and victim declarations plus exit options already separates the seats, with the powerless and constrained nearest the target end and the institutional beneficiaries nearest the subsidy end.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the certification apparatus still serves the problem it was built for. In its market function the arrangement is not mandatrophic: coordination across speech communities remains an ongoing problem in a city of immigrants, and the register answers it. In its certification function it is substantially mandatrophic: once the language is fully functional in schools, courts, and households, the question of whether Hebrew is alive is settled in practice while the apparatus that answers it, academies, liveness rhetoric, and native-speaker prestige, continues as ritual maintenance. This is why the reading does not claim pure coordination, which would mislabel the certification layer as part of the solution, nor pure extraction, which would deny that anything is actually coordinated. The R5 interview records the founding problem as contested rather than live or dead because the inter-communal problem persists while the specific register that solved it is extinct.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where in the structure of hebrew_linguistic_life does this reading locate liveness, and what would the sibling readings change?',
    'Cross-reading comparison holding the historical record fixed and varying only the criterion of liveness: sacred transmission for the liturgical reading, mother-tongue acquisition across all domains for the native generational reading, inter-communal practical coordination here.',
    'Under a mother-tongue criterion the market register is not liveness at all and the arrangement classifies as an ordinary coordination medium adjacent to a separate revival; under a sacred-transmission criterion the market register is a by-product of the liturgical corpus. Under this reading the market register is liveness itself and the certification institutions are the extractive layer riding on it.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'The kernel commitment hebrew_linguistic_life read with liveness located in inter-communal practical coordination.').

omega_variable(
    pidgin_hypothesis_empirical_status,
    'Was pre-1880 Jerusalem market Hebrew a continuously adapted Medieval Hebrew contact register with productive syntax, or a formulaic register of quotations and fixed phrases?',
    'Systematic analysis of Ottoman-era responsa, court records, traveler and missionary accounts, and comparative lexicon counts; the decisive test is whether speakers combined items productively outside memorized formulas.',
    'If formulaic, this reading weakens toward the liturgical preservation reading, since market use would be an extension of the sacred corpus rather than an independent vernacular life; if productive, the continuity claim holds.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pidgin_hypothesis_empirical_status, empirical, 'Whether market Hebrew was a productive contact medium or a set of formulas.').

omega_variable(
    register_language_threshold,
    'What threshold makes a contact register count as a language for the purpose of liveness?',
    'Comparison with recognized contact languages and trade jargons on conventionalization, syntactic productivity, and transmission to new learners.',
    'A strict threshold requiring full conventionalization and child learners moves the arrangement toward the native generational reading; a functional threshold keeps it in this reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(register_language_threshold, conceptual, 'Where the boundary between a register and a language falls.').

omega_variable(
    gain_capture_location,
    'Do the gains of the arrangement accrue to the standardizing institutions or to the certified native-speaking cohort?',
    'Trace budgets, appointments, and status in the Yishuv''s language institutions against the class position of native speakers.',
    'If the native cohort captures status while the institutions capture resources, gain_flow should name one seat rather than the other, and the capture question sharpens accordingly.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_capture_location, empirical, 'Which seat receives the arrangement''s gains.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(hebrew_linguistic_life__marketplace_pidgin_reading, 0, 120).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hebr_tr_t0, hebrew_linguistic_life__marketplace_pidgin_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(hebr_tr_t20, hebrew_linguistic_life__marketplace_pidgin_reading, theater_ratio, 20, 0.11).
narrative_ontology:measurement(hebr_tr_t40, hebrew_linguistic_life__marketplace_pidgin_reading, theater_ratio, 40, 0.14).
narrative_ontology:measurement(hebr_tr_t60, hebrew_linguistic_life__marketplace_pidgin_reading, theater_ratio, 60, 0.18).
narrative_ontology:measurement(hebr_tr_t80, hebrew_linguistic_life__marketplace_pidgin_reading, theater_ratio, 80, 0.23).
narrative_ontology:measurement(hebr_tr_t100, hebrew_linguistic_life__marketplace_pidgin_reading, theater_ratio, 100, 0.29).
narrative_ontology:measurement(hebr_tr_t120, hebrew_linguistic_life__marketplace_pidgin_reading, theater_ratio, 120, 0.35).

% Extraction over time
narrative_ontology:measurement(hebr_be_t0, hebrew_linguistic_life__marketplace_pidgin_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(hebr_be_t20, hebrew_linguistic_life__marketplace_pidgin_reading, base_extractiveness, 20, 0.33).
narrative_ontology:measurement(hebr_be_t40, hebrew_linguistic_life__marketplace_pidgin_reading, base_extractiveness, 40, 0.37).
narrative_ontology:measurement(hebr_be_t60, hebrew_linguistic_life__marketplace_pidgin_reading, base_extractiveness, 60, 0.42).
narrative_ontology:measurement(hebr_be_t80, hebrew_linguistic_life__marketplace_pidgin_reading, base_extractiveness, 80, 0.47).
narrative_ontology:measurement(hebr_be_t100, hebrew_linguistic_life__marketplace_pidgin_reading, base_extractiveness, 100, 0.53).
narrative_ontology:measurement(hebr_be_t120, hebrew_linguistic_life__marketplace_pidgin_reading, base_extractiveness, 120, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(hebr_su_t0, hebrew_linguistic_life__marketplace_pidgin_reading, suppression_requirement, 0, 0.12).
narrative_ontology:measurement(hebr_su_t20, hebrew_linguistic_life__marketplace_pidgin_reading, suppression_requirement, 20, 0.15).
narrative_ontology:measurement(hebr_su_t40, hebrew_linguistic_life__marketplace_pidgin_reading, suppression_requirement, 40, 0.19).
narrative_ontology:measurement(hebr_su_t60, hebrew_linguistic_life__marketplace_pidgin_reading, suppression_requirement, 60, 0.24).
narrative_ontology:measurement(hebr_su_t80, hebrew_linguistic_life__marketplace_pidgin_reading, suppression_requirement, 80, 0.3).
narrative_ontology:measurement(hebr_su_t100, hebrew_linguistic_life__marketplace_pidgin_reading, suppression_requirement, 100, 0.37).
narrative_ontology:measurement(hebr_su_t120, hebrew_linguistic_life__marketplace_pidgin_reading, suppression_requirement, 120, 0.42).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(hebrew_linguistic_life__marketplace_pidgin_reading, information_standard).
narrative_ontology:affects_constraint(hebrew_linguistic_life__marketplace_pidgin_reading, hebrew_linguistic_life__liturgical_preservation_reading).
narrative_ontology:affects_constraint(hebrew_linguistic_life__marketplace_pidgin_reading, hebrew_linguistic_life__native_generational_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings: the same commitment that Hebrew is a living language, with different criteria of liveness. This reading assigns extraction to the standing arrangement as seen from functional coordination; the liturgical reading sees it from continuous sacred transmission; the native generational reading from mother-tongue acquisition. Their extraction values differ because their victim and beneficiary sets differ, not because the historical record differs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
