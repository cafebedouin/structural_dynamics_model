% ============================================================================
% CONSTRAINT STORY: border_normative_status__freedom_primary
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_border_normative_status__freedom_primary, []).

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
 *   constraint_id: border_normative_status__freedom_primary
 *   human_readable: State Border Exclusion Regime read from the Freedom-Primary Rights Reading
 *   domain: political/international_law/migration
 *
 * SUMMARY:
 *   This story models the standing state border-exclusion regime as seen from
 *   the freedom_primary reading of the border_normative_status kernel:
 *   movement is a fundamental right, borders impermissibly restrict it, and
 *   exclusion needs extraordinary justification. The reading does not deny
 *   that admission systems coordinate anything; it denies that the
 *   coordination they achieve justifies the distribution they enforce. The
 *   constraint under contest is the exclusion regime, not the open-movement
 *   alternative the reading would put in its place, so epsilon measures
 *   extraction from the standing arrangement by this reading's own lights.
 *   The sibling readings, sovereignty_primary and qualified_sovereignty, are
 *   separate constraints linked through the network; the committer structure
 *   of the kernel contest is carried in the omegas, not in the metrics. Delta
 *   interpretation: under this reading the excluded migrant is not a lawful
 *   status, so the victim set is named by concrete coercion (refusal,
 *   detention, deportation) rather than by exclusion, and the reading's own
 *   cost-bearer analysis adds low-wage domestic workers, who bear the
 *   labour-market costs of the regime as it stands and of any liberalization
 *   not paired with redistribution.
 *
 * KEY AGENTS:
 *   - receiving_state_governments: agenda setter and beneficiary (institutional/constrained) - administer and defend the exclusion regime
 *   - movers_from_low_income_countries: primary target (powerless/constrained) - bear the restriction without standing
 *   - asylum_seekers: primary target (powerless/constrained) - the recognized exception meets the enforcement apparatus
 *   - undocumented_workers: primary target (powerless/trapped) - deportable labour
 *   - high_income_country_residents: beneficiary (organized/mobile) - collect the protected rents
 *   - employers_of_migrant_labor: beneficiary (organized/mobile) - capture cheap, deportable labour
 *   - border_security_industry: beneficiary (organized/mobile) - revenue scales with enforcement
 *   - displaced_low_wage_domestic_workers: cost bearer (moderate/constrained) - undercut in the labour market either way
 *   - international_human_rights_bodies: analytical observer (institutional/analytical) - interpret the rights text without enforcement power
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(border_normative_status__freedom_primary, 0.78).
domain_priors:suppression_score(border_normative_status__freedom_primary, 0.86).
domain_priors:theater_ratio(border_normative_status__freedom_primary, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(border_normative_status__freedom_primary, extractiveness, 0.78).
narrative_ontology:constraint_metric(border_normative_status__freedom_primary, suppression_requirement, 0.86).
narrative_ontology:constraint_metric(border_normative_status__freedom_primary, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(border_normative_status__freedom_primary, accessibility_collapse, 0.65).
narrative_ontology:constraint_metric(border_normative_status__freedom_primary, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(border_normative_status__freedom_primary, tangled_rope).
narrative_ontology:human_readable(border_normative_status__freedom_primary, "State Border Exclusion Regime read from the Freedom-Primary Rights Reading").
narrative_ontology:topic_domain(border_normative_status__freedom_primary, "political/international_law/migration").

domain_priors:requires_active_enforcement(border_normative_status__freedom_primary).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(border_normative_status__freedom_primary, '4bf43a80-1788-48e2-b849-f971f26b1aa1').
narrative_ontology:cs_kernel_codification('4bf43a80-1788-48e2-b849-f971f26b1aa1', fixed_text).
narrative_ontology:cs_authority_grounding('4bf43a80-1788-48e2-b849-f971f26b1aa1', extraction).
narrative_ontology:cs_interpretation_layer_present('4bf43a80-1788-48e2-b849-f971f26b1aa1').
narrative_ontology:cs_reading_relation('4bf43a80-1788-48e2-b849-f971f26b1aa1', border_normative_status__sovereignty_primary, forecloses).
narrative_ontology:cs_reading_relation('4bf43a80-1788-48e2-b849-f971f26b1aa1', border_normative_status__qualified_sovereignty, influences).
narrative_ontology:cs_axiom('4bf43a80-1788-48e2-b849-f971f26b1aa1', foundational, movement_is_a_fundamental_right).
narrative_ontology:cs_axiom_status(movement_is_a_fundamental_right, holdable).
narrative_ontology:cs_axiom_grounding('4bf43a80-1788-48e2-b849-f971f26b1aa1', movement_is_a_fundamental_right, deontological).
narrative_ontology:cs_axiom('4bf43a80-1788-48e2-b849-f971f26b1aa1', foundational, restriction_bears_extraordinary_justification_burden).
narrative_ontology:cs_axiom_status(restriction_bears_extraordinary_justification_burden, holdable).
narrative_ontology:cs_axiom_grounding('4bf43a80-1788-48e2-b849-f971f26b1aa1', restriction_bears_extraordinary_justification_burden, deontological).
narrative_ontology:cs_axiom('4bf43a80-1788-48e2-b849-f971f26b1aa1', secondary, refugee_status_is_not_the_ceiling_of_admission_claims).
narrative_ontology:cs_axiom_status(refugee_status_is_not_the_ceiling_of_admission_claims, holdable).
narrative_ontology:cs_axiom_grounding('4bf43a80-1788-48e2-b849-f971f26b1aa1', refugee_status_is_not_the_ceiling_of_admission_claims, instrumental).
narrative_ontology:cs_reference_frame('4bf43a80-1788-48e2-b849-f971f26b1aa1', movement_right_primacy).
narrative_ontology:cs_drift_state('4bf43a80-1788-48e2-b849-f971f26b1aa1', contemporary_externalization_era, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('4bf43a80-1788-48e2-b849-f971f26b1aa1', '').
narrative_ontology:cs_kernel_id(border_normative_status__freedom_primary, border_normative_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(border_normative_status__freedom_primary, receiving_state_governments).
narrative_ontology:constraint_beneficiary(border_normative_status__freedom_primary, high_income_country_residents).
narrative_ontology:constraint_beneficiary(border_normative_status__freedom_primary, employers_of_migrant_labor).
narrative_ontology:constraint_beneficiary(border_normative_status__freedom_primary, border_security_industry).
narrative_ontology:constraint_victim(border_normative_status__freedom_primary, movers_from_low_income_countries).
narrative_ontology:constraint_victim(border_normative_status__freedom_primary, asylum_seekers).
narrative_ontology:constraint_victim(border_normative_status__freedom_primary, undocumented_workers).
narrative_ontology:constraint_victim(border_normative_status__freedom_primary, displaced_low_wage_domestic_workers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set visa categories, admission criteria, detention rules, and deportation machinery, and defend them as the exercise of territorial authority. Collect the wage and fiscal premium that restricted entry protects, and administer the humanitarian exceptions (asylum processing, resettlement quotas) that keep the regime legible. Exit is constrained: a state that opened unilaterally would face competitive adjustment from neighbours that did not, and its electorate is the constituency that captures the rents.
narrative_ontology:constraint_stakeholder(border_normative_status__freedom_primary, receiving_state_governments, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(border_normative_status__freedom_primary, receiving_state_governments, beneficiary).

% Hold a passport that admits them almost everywhere and collect the protected wage floor, property values, and welfare-state membership that restricted entry sustains. They are not asked to defend the regime; they live inside the rents it produces, and they can move abroad more freely than almost anyone the regime excludes.
narrative_ontology:constraint_stakeholder(border_normative_status__freedom_primary, high_income_country_residents, beneficiary,
    organized, biographical, mobile, national).

% Gain from a labour force that can be admitted, rotated, or deported at the employer's convenience: seasonal visas, sponsorship dependence, and the deportability of the undocumented keep wages down and quiescence high. They lobby simultaneously for restricted entry and for cheap labour, and bear few of the costs of either.
narrative_ontology:constraint_stakeholder(border_normative_status__freedom_primary, employers_of_migrant_labor, beneficiary,
    organized, biographical, mobile, global).

% Builds and operates the walls, sensors, detention facilities, charter flights, and externalized processing centres that enforcement requires. Revenue scales with the intensity of exclusion, which gives it a stake in the regime's continuity regardless of whether the security claims are borne out.
narrative_ontology:constraint_stakeholder(border_normative_status__freedom_primary, border_security_industry, beneficiary,
    organized, biographical, mobile, global).

% Want to move to work, study, or join family, and are refused by consular officers applying opaque criteria they cannot appeal. Bear the regime's costs in forgone wages and remittances, and in the danger of irregular routes. They have no vote in the states that decide their admissibility and no standing to contest a refusal.
narrative_ontology:constraint_stakeholder(border_normative_status__freedom_primary, movers_from_low_income_countries, payer,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(border_normative_status__freedom_primary, movers_from_low_income_countries, excluded).

% Flee persecution or war and ask for protection at a border or in detention. Theirs is the one form of entry the regime officially recognizes, but they meet detention, offshore processing, pushbacks, and years of adjudication with work bans. Their legal right to non-refoulement coexists with the practical impossibility of arriving lawfully.
narrative_ontology:constraint_stakeholder(border_normative_status__freedom_primary, asylum_seekers, payer,
    powerless, biographical, constrained, global).

% Live and work inside the receiving state without legal status. Deportability is the discipline that keeps them in exploitative jobs, but they also receive wages, services, and remittances unavailable at home, so exit is not simply relief. Raids, employer sanctions, and detention structure every choice they make.
narrative_ontology:constraint_stakeholder(border_normative_status__freedom_primary, undocumented_workers, payer,
    powerless, biographical, trapped, national).

% Work in sectors where the regime supplies employers with a deportable workforce: construction, meatpacking, care, agriculture. They bear wage suppression and diminished bargaining power in the present arrangement, and they would bear the adjustment costs of any liberalization not paired with redistribution. They are the constituency whose protection the regime's defenders invoke and whose interests its actual operation does not serve.
narrative_ontology:constraint_stakeholder(border_normative_status__freedom_primary, displaced_low_wage_domestic_workers, payer,
    moderate, biographical, constrained, national).

% Interpret the universal movement guarantees in treaty texts, issue general comments, and hear individual communications. They have held that the right to leave is binding while a state has no categorical obligation to admit non-nationals, and they insist on non-refoulement and due process. They have no enforcement capacity: their authority is the force of the text and the record, and states that ignore them bear little consequence.
narrative_ontology:constraint_stakeholder(border_normative_status__freedom_primary, international_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(border_normative_status__freedom_primary, high_income_country_residents).
narrative_ontology:fixing_cost_class(border_normative_status__freedom_primary, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a working global travel and residence system: mutually recognized documents, predictable admission categories, security screening, bounded membership for political representation and welfare provision, and a protection channel for the persecuted. Without any agreed admission rules states would default to unilateral control, and movement would be far less predictable than it is.
% TRANSFER_FUNCTION: Moves protection of wage levels, property values, and fiscal membership from would-be movers to residents of receiving states; moves labour from sending to receiving economies; and moves legal status and deportability from the state onto the migrant. Restriction is the mechanism by which the receiving polity captures the gains of the sending society's labour without extending membership.
% ABSENT_VOICES: Would-be movers from poor countries, detained asylum seekers, and residents of sending states have no vote and no legal standing in the receiving state's admission decisions. They would object that exclusion violates a right they hold simply as persons. They are outside the polity by design, held in detention or offshore processing, or heard only through advocates and NGOs.
% DISAPPEARANCE_RATIONALE: If enforcement vanished overnight, hundreds of millions would move within a generation: labour markets, welfare systems, housing, and the political composition of receiving states would reorganize fundamentally, and some coordination of documents, security, and membership would have to be reinvented. The stakeholders exist precisely because much depends on the arrangement.
% FOUNDING_PROBLEM: Reconcile the postwar universalist rights commitment with bounded political communities: after 1945 states needed orderly movement, recognized travel documents, refugee protection, and control over membership and welfare, while the new human rights order promised that persons, not nationals, hold rights.
% FOUNDING_PROBLEM_CORROBORATION: Governments attest that the security and membership problem is live. Independent historians of migration control (documenting the WWI-era passport revival and interwar restriction) and UNHCR and treaty bodies attest the refugee-protection function, while open-borders economists and legal scholars outside the benefiting set attest that the labour-market protection rationale is weak and the rent-protection function substantial. The excluded themselves cannot corroborate anything: they have no standing to offer testimony in the forum that decides.
narrative_ontology:disappearance_verdict(border_normative_status__freedom_primary, world_rearranges).
narrative_ontology:founding_problem_status(border_normative_status__freedom_primary, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(border_normative_status__freedom_primary, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(border_normative_status__freedom_primary, 'none', 1).
narrative_ontology:epsilon_provenance(border_normative_status__freedom_primary, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(border_normative_status__freedom_primary_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(border_normative_status__freedom_primary, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(border_normative_status__freedom_primary_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Interval is years from 1948 (0 = UDHR) to 2024 (76), one unit per year, with measurement points at illustrative anchors: 0 (1948), 13 (post-Convention consolidation), 26 (oil-crisis restriction), 38 (Schengen-era opening for insiders and closing for outsiders), 53 (post-9/11 securitization), 67 (2015 Mediterranean crisis), 76 (externalization era). Epsilon = 0.78: entry is rationed by consular discretion, and the largest transfer it protects is the wage and fiscal premium of being born in a rich state; the extraction is not the visa fee but the foreclosure of the option to move. Suppression = 0.86: the regime is enforced by detention, deportation, carrier sanctions, offshore processing, pushbacks, and walls, not by the consent of the excluded. Theater = 0.42: security and humanitarian legitimation are partly real (screening, asylum) and partly proxy (deterrence messaging, the humanitarian framing of detention). Accessibility collapse = 0.65: irregular entry remains possible but legal paths are effectively closed to the poor while the wealthy retain arbitrage, so alternatives have not fully collapsed. Resistance = 0.5: litigation, sanctuary movements, migrant organizing, rights scholarship, and some employer lobbying push back, but the resisters hold no decision power. All three tracked metrics share one time grid, so every value is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the receiving-state seat the border is a rope: documents, screening, welfare boundaries, and a protection channel that mostly works. From the mover's seat the same structure is a snare: invisible criteria, unappealable refusals, detention, and death on irregular routes. The seats diverge because the enforcement that secures the citizens' welfare state is the same mechanism that excludes the non-citizen, and their exit options are opposite: the resident is mobile, the mover is constrained by the consular apparatus itself. The engine computes this from the declared power and exit data; the story-level tangled_rope claim is the authoring seat's synthesis, not an adjudication of the other seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: receiving states (administer and collect), high-income residents (wage floor, property values, membership), employers (deportable labour), and the security industry (revenue). Targets: would-be movers, asylum seekers, undocumented workers, and low-wage domestic workers sit on the paying side. The first three target seats are powerless and constrained or trapped, so they sit nearest full target; domestic workers are moderate with some political voice, so they sit nearer the middle, since they benefit from the protection the regime provides and are undercut by the labour discipline it also provides. The observer seat is analytical, neither collecting nor paying. No overrides are declared: the beneficiary/victim declarations and exit options already carry the structural relationships, and the one genuinely ambiguous seat is handled by an omega rather than by an override.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate (orderly movement, refugee protection, bounded membership) has partly atrophied and partly morphed into rent protection: the security rationale now justifies excluding people fleeing conditions that rich states' arrangements help produce, and the welfare-membership rationale protects fiscal privilege. The regime is not a piton, because concentrated active beneficiaries defend it, and it is not a pure snare from every seat, because the coordination it provides is real. The R5 mismatch check (founding_problem_status contested against disappearance_verdict world_rearranges) does not by itself produce a capture flag; the reading's capture case rests on the beneficiary distribution, not on the origin story.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest_border_normative_status,
    'Which reading of the border_normative_status kernel should govern: the freedom_primary reading instantiated here, or the sibling readings sovereignty_primary and qualified_sovereignty?',
    'No empirical measurement resolves a normative contest. The readings are held by different parties and institutional constellations, and the question is settled by political and legal contestation, not by discovery.',
    'If sovereignty_primary governs, the regime is legitimate coordination with low extraction from outsiders and this reading''s epsilon collapses. If qualified_sovereignty governs, epsilon depends on whether any actual exclusion is proportionate, which shifts the victim set from exclusion as such to specific groups whose exclusion fails the test.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_contest_border_normative_status, preference, 'This constraint is one reading of kernel border_normative_status; the structural disagreement is located on the legitimacy of exclusion and on who bears the burden of justification.').

omega_variable(
    coordination_extraction_separability,
    'Is the security and membership coordination the border regime provides separable from its exclusionary extraction?',
    'Compare jurisdictions with different degrees of openness but comparable security and welfare institutions (EU internal borders, free-movement compacts), and test whether screening functions survive without exclusion of the poor.',
    'If separable, most of the measured extraction is rent protection riding on a coordination function and the regime computes nearer a snare. If inseparable, part of the extraction is the price of coordination and the tangled_rope claim is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_separability, empirical, 'Whether the regime''s coordination and extraction components come apart.').

omega_variable(
    domestic_worker_victim_boundary,
    'Are low-wage domestic workers victims of the standing border regime, or victims of the movement that the freedom_primary reading would authorize?',
    'Natural experiments in wage effects that disentangle immigrant labour supply from the creation of an undocumented, deportable underclass, and check whether wage suppression tracks enforcement intensity or openness.',
    'If the harm comes from deportability rather than from movement, they are victims of the standing arrangement and open movement would relieve them. If the harm comes from competition, they are victims of the reading''s endorsed alternative and the reading must carry a redistributive rider. Under this reading the excluded migrant is not a lawful status at all, so the victim set is named by concrete coercion rather than by exclusion.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(domestic_worker_victim_boundary, empirical, 'Who displaced domestic workers are displaced by.').

omega_variable(
    extraordinary_justification_threshold,
    'What would count as the extraordinary justification this reading demands for exclusion?',
    'Legal and philosophical analysis of the reading''s own standard: does it admit case-by-case, proportionate, evidence-backed exclusion (security screening, pandemic control) or only existential emergencies?',
    'A lax threshold collapses the reading into qualified_sovereignty. A strict one makes exclusion nearly per se impermissible and drives the regime''s epsilon toward the snare end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(extraordinary_justification_threshold, conceptual, 'The burden-of-proof standard the reading leaves unspecified.').

omega_variable(
    receipt_capture_ambiguity,
    'Do the regime''s gains accrue broadly to receiving-state residents, or concentrate in employers and the security apparatus?',
    'Fiscal and wage incidence analysis: estimate the wage premium by skill level, the employer surplus from deportable labour, and procurement flows to enforcement contractors.',
    'If gains concentrate in employers and the security industry, the regime computes closer to a snare with a narrow beneficiary class and the rent-protection account strengthens. If gains are broad, the democratic-defense account is stronger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(receipt_capture_ambiguity, empirical, 'The distribution of capture across the beneficiary seats.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(border_normative_status__freedom_primary, 0, 76).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(bord_tr_t0, border_normative_status__freedom_primary, theater_ratio, 0, 0.2).
narrative_ontology:measurement(bord_tr_t13, border_normative_status__freedom_primary, theater_ratio, 13, 0.24).
narrative_ontology:measurement(bord_tr_t26, border_normative_status__freedom_primary, theater_ratio, 26, 0.28).
narrative_ontology:measurement(bord_tr_t38, border_normative_status__freedom_primary, theater_ratio, 38, 0.33).
narrative_ontology:measurement(bord_tr_t53, border_normative_status__freedom_primary, theater_ratio, 53, 0.36).
narrative_ontology:measurement(bord_tr_t67, border_normative_status__freedom_primary, theater_ratio, 67, 0.4).
narrative_ontology:measurement(bord_tr_t76, border_normative_status__freedom_primary, theater_ratio, 76, 0.42).

% Extraction over time
narrative_ontology:measurement(bord_be_t0, border_normative_status__freedom_primary, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(bord_be_t13, border_normative_status__freedom_primary, base_extractiveness, 13, 0.61).
narrative_ontology:measurement(bord_be_t26, border_normative_status__freedom_primary, base_extractiveness, 26, 0.66).
narrative_ontology:measurement(bord_be_t38, border_normative_status__freedom_primary, base_extractiveness, 38, 0.71).
narrative_ontology:measurement(bord_be_t53, border_normative_status__freedom_primary, base_extractiveness, 53, 0.75).
narrative_ontology:measurement(bord_be_t67, border_normative_status__freedom_primary, base_extractiveness, 67, 0.77).
narrative_ontology:measurement(bord_be_t76, border_normative_status__freedom_primary, base_extractiveness, 76, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(bord_su_t0, border_normative_status__freedom_primary, suppression_requirement, 0, 0.4).
narrative_ontology:measurement(bord_su_t13, border_normative_status__freedom_primary, suppression_requirement, 13, 0.5).
narrative_ontology:measurement(bord_su_t26, border_normative_status__freedom_primary, suppression_requirement, 26, 0.58).
narrative_ontology:measurement(bord_su_t38, border_normative_status__freedom_primary, suppression_requirement, 38, 0.66).
narrative_ontology:measurement(bord_su_t53, border_normative_status__freedom_primary, suppression_requirement, 53, 0.74).
narrative_ontology:measurement(bord_su_t67, border_normative_status__freedom_primary, suppression_requirement, 67, 0.82).
narrative_ontology:measurement(bord_su_t76, border_normative_status__freedom_primary, suppression_requirement, 76, 0.86).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(border_normative_status__freedom_primary, resource_allocation).
narrative_ontology:affects_constraint(border_normative_status__freedom_primary, border_normative_status__sovereignty_primary).
narrative_ontology:affects_constraint(border_normative_status__freedom_primary, border_normative_status__qualified_sovereignty).

% DUAL FORMULATION NOTE:
% Constraint family for kernel border_normative_status. Each reading is a separate epsilon-invariant story over the same standing arrangement: freedom_primary assesses it as substantially extractive and puts the justification burden on the excluding state; qualified_sovereignty assesses specific exclusions as proportionate or not; sovereignty_primary assesses exclusion as low-extraction legitimate coordination. The family link lets contamination propagate: if the rights reading's extraction estimate degrades, the proportionality reading's burden calculation is affected too.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
