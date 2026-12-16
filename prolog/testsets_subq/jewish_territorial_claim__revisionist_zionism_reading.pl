% ============================================================================
% CONSTRAINT STORY: jewish_territorial_claim__revisionist_zionism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_territorial_claim__revisionist_zionism_reading, []).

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
 *   constraint_id: jewish_territorial_claim__revisionist_zionism_reading
 *   human_readable: Revisionist Zionist Maximalist Claim: Both Banks of the Jordan under Immediate Jewish Sovereignty
 *   domain: political/historical/nationalism
 *
 * SUMMARY:
 *   This is one reading of the Jewish territorial claim kernel: the
 *   Revisionist reading associated with Vladimir Jabotinsky's 1923 essay The
 *   Iron Wall, the Revisionist party he founded in 1925, the Betar youth
 *   movement, and the Irgun militia. The reading treats the Mandate's
 *   territorial promise as covering both banks of the Jordan, regards the
 *   1922 separation of Transjordan as a breach, demands immediate Jewish
 *   sovereignty rather than a gradual national home, and holds that Arab
 *   acceptance will follow only from an unassailable military and economic
 *   position rather than from negotiation. It is one of four readings of the
 *   kernel; the political, labor, and cultural readings share the underlying
 *   national commitment but differ on the role of consent, the priority of
 *   social transformation, and whether sovereignty is necessary at all. This
 *   story models the constraint this reading would operate, assessed over the
 *   standing arrangement under contest, not the kernel as a whole and not any
 *   sibling reading.
 *
 * KEY AGENTS:
 *   - revisionist_zionist_movement: agenda-setter and beneficiary (organized/identity_locked) - carries the claim and its militia institutions
 *   - jewish_immigrant_society: primary beneficiary (moderate/constrained) - receives land, protection, and immigration access
 *   - palestinian_arab_population: primary target (organized/trapped) - bears land loss and coercive rule
 *   - jewish_militia_rank_and_file: secondary target (moderate/constrained) - bears military risk under leadership direction
 *   - british_mandatory_administration: governing authority (institutional/constrained) - administers the Mandate and bears imperial costs
 *   - arab_national_leadership: excluded counterpart (organized/constrained) - represents the majority but is not seated
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_territorial_claim__revisionist_zionism_reading, 0.78).
domain_priors:suppression_score(jewish_territorial_claim__revisionist_zionism_reading, 0.8).
domain_priors:theater_ratio(jewish_territorial_claim__revisionist_zionism_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_territorial_claim__revisionist_zionism_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(jewish_territorial_claim__revisionist_zionism_reading, suppression_requirement, 0.8).
narrative_ontology:constraint_metric(jewish_territorial_claim__revisionist_zionism_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_territorial_claim__revisionist_zionism_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(jewish_territorial_claim__revisionist_zionism_reading, resistance, 0.75).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_territorial_claim__revisionist_zionism_reading, tangled_rope).
narrative_ontology:human_readable(jewish_territorial_claim__revisionist_zionism_reading, "Revisionist Zionist Maximalist Claim: Both Banks of the Jordan under Immediate Jewish Sovereignty").
narrative_ontology:topic_domain(jewish_territorial_claim__revisionist_zionism_reading, "political/historical/nationalism").

domain_priors:requires_active_enforcement(jewish_territorial_claim__revisionist_zionism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_territorial_claim__revisionist_zionism_reading, 'f2eeb427-d008-413b-83b3-f56698f21d82').
narrative_ontology:cs_kernel_codification('f2eeb427-d008-413b-83b3-f56698f21d82', fixed_text).
narrative_ontology:cs_authority_grounding('f2eeb427-d008-413b-83b3-f56698f21d82', lineage).
narrative_ontology:cs_interpretation_layer_present('f2eeb427-d008-413b-83b3-f56698f21d82').
narrative_ontology:cs_reading_relation('f2eeb427-d008-413b-83b3-f56698f21d82', jewish_territorial_claim__political_zionism_reading, coexists_with).
narrative_ontology:cs_reading_relation('f2eeb427-d008-413b-83b3-f56698f21d82', jewish_territorial_claim__labor_zionism_reading, influences).
narrative_ontology:cs_reading_relation('f2eeb427-d008-413b-83b3-f56698f21d82', jewish_territorial_claim__cultural_zionism_reading, coexists_with).
narrative_ontology:cs_axiom('f2eeb427-d008-413b-83b3-f56698f21d82', foundational, jewish_territorial_right_not_contingent_on_arab_consent).
narrative_ontology:cs_axiom_status(jewish_territorial_right_not_contingent_on_arab_consent, holdable).
narrative_ontology:cs_axiom_grounding('f2eeb427-d008-413b-83b3-f56698f21d82', jewish_territorial_right_not_contingent_on_arab_consent, deontological).
narrative_ontology:cs_axiom('f2eeb427-d008-413b-83b3-f56698f21d82', foundational, military_supremacy_compels_acceptance).
narrative_ontology:cs_axiom_status(military_supremacy_compels_acceptance, holdable).
narrative_ontology:cs_axiom_grounding('f2eeb427-d008-413b-83b3-f56698f21d82', military_supremacy_compels_acceptance, empirically_contingent).
narrative_ontology:cs_axiom('f2eeb427-d008-413b-83b3-f56698f21d82', secondary, both_banks_non_negotiable).
narrative_ontology:cs_axiom_status(both_banks_non_negotiable, overridden).
narrative_ontology:cs_axiom_grounding('f2eeb427-d008-413b-83b3-f56698f21d82', both_banks_non_negotiable, conventional).
narrative_ontology:cs_reference_frame('f2eeb427-d008-413b-83b3-f56698f21d82', mandate_whole_territory_national_home).
narrative_ontology:cs_drift_state('f2eeb427-d008-413b-83b3-f56698f21d82', post_1948_armistice_order, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('f2eeb427-d008-413b-83b3-f56698f21d82', '').
narrative_ontology:cs_kernel_id(jewish_territorial_claim__revisionist_zionism_reading, jewish_territorial_claim).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__revisionist_zionism_reading, revisionist_zionist_movement).
narrative_ontology:constraint_beneficiary(jewish_territorial_claim__revisionist_zionism_reading, jewish_immigrant_society).
narrative_ontology:constraint_victim(jewish_territorial_claim__revisionist_zionism_reading, palestinian_arab_population).
narrative_ontology:constraint_victim(jewish_territorial_claim__revisionist_zionism_reading, jewish_militia_rank_and_file).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Carries the claim through party, youth-movement, and militia institutions; sets the doctrine that sovereignty is immediate and that Arab agreement is not a precondition; mobilizes members, funds, and arms; its leaders gain command and political standing from that mobilization. Its identity is fused with the claim, so abandoning it would dissolve the movement.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__revisionist_zionism_reading, revisionist_zionist_movement, agenda_setter,
    organized, generational, identity_locked, regional).
narrative_ontology:stakeholder_secondary_role(jewish_territorial_claim__revisionist_zionism_reading, revisionist_zionist_movement, beneficiary).

% Arrives for refuge, work, and national belonging; receives land access, immigration permission, schooling, and militia protection from the institutions the claim sustains. Also bears war risk, service obligations, and the diplomatic costs of maximalism. It can emigrate, but at the price of losing the community and project it joined.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__revisionist_zionism_reading, jewish_immigrant_society, beneficiary,
    moderate, biographical, constrained, local).

% Lives in the territory claimed on both banks; bears land transfers, labor exclusion, military policing, and the denial of political rights under a claim that does not treat its consent as a condition. Its national institutions organize protest, strikes, and armed resistance, and are suppressed in turn. Exit is not meaningful because the claim concerns where it already lives.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__revisionist_zionism_reading, palestinian_arab_population, payer,
    organized, generational, trapped, regional).

% Trains, patrols, and fights in the militia and labor units; many join willingly and receive identity, status, and comradeship, while bearing injury, imprisonment, and death. Strategic direction is set by the movement's leadership rather than by them.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__revisionist_zionism_reading, jewish_militia_rank_and_file, payer,
    moderate, immediate, constrained, local).

% Administers the Mandate, sets immigration quotas and arms licenses, and alternates between honoring the Jewish national home promise and appeasing the Arab majority. Bears policing costs and imperial strategic exposure; it can withdraw, as it did in 1948, but not without loss of credibility and position.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__revisionist_zionism_reading, british_mandatory_administration, agenda_setter,
    institutional, generational, constrained, national).

% Represents the Arab majority through national committees, the press, and religious institutions; it is not seated in the reading's decision structure because the reading treats its consent as unavailable rather than necessary. It negotiates intermittently with the British administration, bears arrest, exile, and suppression, and is divided by factional rivalries.
narrative_ontology:constraint_stakeholder(jewish_territorial_claim__revisionist_zionism_reading, arab_national_leadership, excluded,
    organized, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_territorial_claim__revisionist_zionism_reading, jewish_immigrant_society).
narrative_ontology:fixing_cost_class(jewish_territorial_claim__revisionist_zionism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Organizes a stateless refugee population into a national collective with shared institutions, pooled finance, land-purchase machinery, a militia, and a unified negotiating posture; it solves the problem of coordinating immigration, settlement, and defense where no state exists to provide them.
% TRANSFER_FUNCTION: Moves land, political control, and security over the territory from the Arab population and the British mandatory administration toward Jewish national institutions and settlers; within the Jewish community, it moves manpower, taxes, and military obedience from rank-and-file members toward the movement's institutions and command.
% ABSENT_VOICES: The Palestinian Arab population and its representative bodies, the Transjordanian population, and anti-maximalist Jewish currents are not seated in the reading's decision structure; the reading treats Arab consent as unavailable rather than necessary. They would object to the territorial claim and to the military premise, and their objections are documented in Arab nationalist and British records rather than inside the movement.
% DISAPPEARANCE_RATIONALE: If the claim and its militia enforcement vanished overnight, the Mandate's power balance, Jewish immigration policy, and Arab-Jewish land and labor relations would reorganize immediately: the maximalist veto on partition would disappear, the movement's mobilization base would collapse, and sovereignty negotiations would proceed on a different territorial baseline.
% FOUNDING_PROBLEM: The Jewish Question in Europe: antisemitic persecution, mass statelessness, and blocked immigration; together with the 1922 separation of Transjordan from the Jewish national home, which the reading treats as a breach of the Mandate's original territorial promise.
% FOUNDING_PROBLEM_CORROBORATION: Revisionist and Betar publications attest the refugee and security problem from inside the beneficiary set. Outside it, the British Peel Commission (1937) and the 1939 White Paper attest that Arab consent was not forthcoming and that the maximalist claim was unworkable by consent; the Arab Higher Committee attests the opposing national claim; labor Zionist leaders such as Ben-Gurion attested the security dilemma while disputing maximalism. No source outside the movement attests that both banks were politically achievable.
narrative_ontology:disappearance_verdict(jewish_territorial_claim__revisionist_zionism_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_territorial_claim__revisionist_zionism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_territorial_claim__revisionist_zionism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_territorial_claim__revisionist_zionism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_territorial_claim__revisionist_zionism_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_territorial_claim__revisionist_zionism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_territorial_claim__revisionist_zionism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_territorial_claim__revisionist_zionism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claimed type. Extractiveness is high (0.78 at the end of the interval) because the claim transfers land, political control, and security from the Arab population to the Jewish national project and requires governing a population that is denied sovereignty. Suppression is high (0.80) because the reading explicitly makes military superiority the mechanism and rejects consent as a precondition; the Iron Wall is coercive by design, not incidentally. Theater is moderate (0.40): the self-defense framing is partly genuine and partly covers offensive operations and territorial expansion, while ceremonial mobilization (parades, uniforms, rhetoric) does real membership work. Accessibility collapse is 0.62: the reading delegitimizes binationalism, partition, and consent-based statehood within its own framework, but those alternatives remain live for other parties, so collapse is not total. Resistance is 0.75: the Arab population resisted continuously (1920, 1921, 1929, 1936-39, 1947-48) and rival Zionist readings resisted the maximalist line from within. The interval is an abstract time axis (0-30) spanning the Mandate period to the post-1948 order, not calendar years; all three metrics are authored on one shared grid (0, 6, 12, 18, 24, 30) so no metric is sampled on a different time basis. Extractiveness and suppression rise as the movement's military capacity and the state's institutional reach grow; theater rises more slowly as the ideological apparatus thickens.
 *
 * PERSPECTIVAL GAP:
 *   From the movement's seat the claim is national liberation and self-defense against a population that rejects any Jewish presence; from the Arab population's seat it is a claim to rule over them by force with no meaningful exit; from the British administration's seat it is a costly imperial commitment that can be shed; from the conscript's seat it is a mix of purpose, comradeship, and disposable risk. These are not merely disagreements about facts; they are different positions in one structure, and the engine computes different seat types from the same structural data.
 *
 * DIRECTIONALITY LOGIC:
 *   The Revisionist movement is the agenda-setter and an institutional beneficiary: it sets the claim, mobilizes resources, and gains standing, so its directionality sits toward the beneficiary end because it collects from the constraint's operation and controls its rules. The immigrant society receives land, protection, and immigration access, so it is a beneficiary with low directionality toward the target end. The Palestinian Arab population is the primary target: it bears land transfer and coercive enforcement and has no accepted exit, so its directionality is near the full-target end. The militia rank and file are declared payers because they bear military risk and discipline, but their willing participation and identity rewards pull them back toward the middle; the derivation from victim declaration plus constrained exit should land them nearer the target end than the movement's leaders, which is structurally right for the rank and file rather than for the command. The British administration is neither beneficiary nor victim: it administers the constraint and bears costs. The Arab national leadership is excluded from decision-making while bearing its own suppression; exclusion lowers its power without lowering its stake. No directionality overrides are declared because the beneficiary and victim declarations already carry the structural information.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's founding problem was a refugee emergency and statelessness; its maximalist territorial component was tied to a Mandate framework that no longer exists. After 1948 the state was established on part of the territory, Jordan held the West Bank, and the both-banks claim became a doctrine without an administering structure, which is why the drift state records a severe practice drift. Whether the mandate is atrophied depends on which function is named: the security function remains live and contested, while the both-banks claim has been overridden in practice by the reading's own political heirs, including the 1994 peace treaty with Jordan and repeated acceptance of partition in practice. That is why founding_problem_status is contested rather than dead, and why fixing_cost is prohibitive: abandoning the claim costs the movement its identity, while maintaining it costs the state international legitimacy and a permanent military burden.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'Is the maximalist claim an essential part of the kernel or a reading-specific overlay? Which structural elements would remain if the kernel were read from the political, labor, or cultural seat?',
    'Cross-reading comparison of the four stories'' structural data (beneficiaries, victims, enforcement, metrics); identify which elements are invariant across readings and which vary.',
    'If maximalism and consent-rejection are reading-specific, the high extractiveness and suppression belong to this reading''s constraint, not to the kernel as such, and the family''s aggregate classification must not be read as the kernel''s classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Whether the reading''s maximalism is essential to the kernel or an overlay.').

omega_variable(
    iron_wall_empirical_status,
    'Did military supremacy actually produce Arab acceptance or negotiation, or did it entrench opposition and produce displacement?',
    'Historical record 1929-1948: Arab-initiated negotiations, the Peel Commission, the 1939 White Paper, the 1947 partition vote, and the war; counterfactual comparison with readings that pursued consent-based or gradualist paths.',
    'If entrenchment rather than acceptance, the reading''s central empirical premise fails and the structure shifts toward pure extraction; if acceptance followed, part of the suppression is a transition cost rather than enduring extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(iron_wall_empirical_status, empirical, 'Empirical status of the Iron Wall''s premise that force compels acceptance.').

omega_variable(
    coordination_extraction_separability,
    'Is the refugee-resettlement and defense coordination function separable from the maximalist exclusion of the Arab population?',
    'Compare with sibling readings and with other national-movement cases in which statehood was pursued without maximalist territorial claims; assess whether coordination outcomes (immigration, security, institutions) depended on the exclusion.',
    'If separable, the extraction is not intrinsic to the coordination function and the constraint is more extractive than its coordination story requires; if inseparable, part of the measured extraction is the cost of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the national coordination and the exclusion of the Arab population are structurally separable.').

omega_variable(
    beneficiary_incidence,
    'Did the constraint''s gains accrue to the Revisionist movement, to the broader immigrant society, or to the state-building institutions dominated by its rivals?',
    'Archival allocation data: land purchases by the Jewish National Fund, immigration certificates by the Jewish Agency, arms procurement and funds by the Irgun versus the Haganah; political office after 1948.',
    'If the movement captured little materially, gain_flow should name the broader settler society and the movement is better characterized as an ideological supplier than a rent collector; if the movement captured the gains, gain_flow names it and the directionality of the leadership seat shifts.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(beneficiary_incidence, empirical, 'Incidence of the constraint''s material gains across the Jewish seats.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_territorial_claim__revisionist_zionism_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t0, jewish_territorial_claim__revisionist_zionism_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(jewi_tr_t6, jewish_territorial_claim__revisionist_zionism_reading, theater_ratio, 6, 0.24).
narrative_ontology:measurement(jewi_tr_t12, jewish_territorial_claim__revisionist_zionism_reading, theater_ratio, 12, 0.29).
narrative_ontology:measurement(jewi_tr_t18, jewish_territorial_claim__revisionist_zionism_reading, theater_ratio, 18, 0.33).
narrative_ontology:measurement(jewi_tr_t24, jewish_territorial_claim__revisionist_zionism_reading, theater_ratio, 24, 0.37).
narrative_ontology:measurement(jewi_tr_t30, jewish_territorial_claim__revisionist_zionism_reading, theater_ratio, 30, 0.4).

% Extraction over time
narrative_ontology:measurement(jewi_be_t0, jewish_territorial_claim__revisionist_zionism_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(jewi_be_t6, jewish_territorial_claim__revisionist_zionism_reading, base_extractiveness, 6, 0.61).
narrative_ontology:measurement(jewi_be_t12, jewish_territorial_claim__revisionist_zionism_reading, base_extractiveness, 12, 0.67).
narrative_ontology:measurement(jewi_be_t18, jewish_territorial_claim__revisionist_zionism_reading, base_extractiveness, 18, 0.72).
narrative_ontology:measurement(jewi_be_t24, jewish_territorial_claim__revisionist_zionism_reading, base_extractiveness, 24, 0.75).
narrative_ontology:measurement(jewi_be_t30, jewish_territorial_claim__revisionist_zionism_reading, base_extractiveness, 30, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t0, jewish_territorial_claim__revisionist_zionism_reading, suppression_requirement, 0, 0.52).
narrative_ontology:measurement(jewi_su_t6, jewish_territorial_claim__revisionist_zionism_reading, suppression_requirement, 6, 0.6).
narrative_ontology:measurement(jewi_su_t12, jewish_territorial_claim__revisionist_zionism_reading, suppression_requirement, 12, 0.67).
narrative_ontology:measurement(jewi_su_t18, jewish_territorial_claim__revisionist_zionism_reading, suppression_requirement, 18, 0.73).
narrative_ontology:measurement(jewi_su_t24, jewish_territorial_claim__revisionist_zionism_reading, suppression_requirement, 24, 0.77).
narrative_ontology:measurement(jewi_su_t30, jewish_territorial_claim__revisionist_zionism_reading, suppression_requirement, 30, 0.8).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_territorial_claim__revisionist_zionism_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_territorial_claim__revisionist_zionism_reading, jewish_territorial_claim__political_zionism_reading).
narrative_ontology:affects_constraint(jewish_territorial_claim__revisionist_zionism_reading, jewish_territorial_claim__labor_zionism_reading).
narrative_ontology:affects_constraint(jewish_territorial_claim__revisionist_zionism_reading, jewish_territorial_claim__cultural_zionism_reading).

% DUAL FORMULATION NOTE:
% This story is one member of a four-reading constraint family for the kernel jewish_territorial_claim. The readings share a national commitment but instantiate different constraints with different epsilon: they differ on whether sovereignty is required at all (cultural), on how consent figures (political), on the role of labor institutions (labor), and on territorial extent and military compulsion (revisionist). Each sibling is authored as its own clean epsilon-invariant constraint; no epsilon is averaged across the family. Family links are declared in affects_constraints so contamination can propagate between stories without merging them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
