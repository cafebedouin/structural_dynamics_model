% ============================================================================
% CONSTRAINT STORY: first_amendment_speech_protection__categorical_balancing_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_first_amendment_speech_protection__categorical_balancing_reading, []).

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
 *   constraint_id: first_amendment_speech_protection__categorical_balancing_reading
 *   human_readable: First Amendment Speech Protection (Categorical Balancing Reading)
 *   domain: legal/political/constitutional
 *
 * SUMMARY:
 *   This constraint is the categorical-balancing reading of the First
 *   Amendment speech-protection kernel. On this reading, 'the freedom of
 *   speech' has no fixed extension: the judiciary decides protection case by
 *   case by weighing the value of expression against the harm it is said to
 *   cause, and those judgments crystallize into categories (obscenity,
 *   incitement, true threats, fighting words, commercial speech at reduced
 *   protection) that sort speakers before any particular case is weighed. The
 *   constraint is one of three readings of the same text (absolutist,
 *   categorical-balancing, harm-limited), each authored as a separate story
 *   with its own single epsilon and linked through
 *   network.affects_constraints; nothing here adjudicates the siblings. The
 *   metrics describe the standing arrangement the reading is about, not the
 *   arrangement the reading would prefer: the existing doctrinal regime as
 *   this reading sees it operate. Claim and metrics are independent authored
 *   facts: the claim is that the structure is hybrid (genuine coordination
 *   plus asymmetric extraction), while the measurements record how
 *   extraction, theatricality, and enforcement capacity moved across 235
 *   years.
 *
 * KEY AGENTS:
 *   - - supreme_court_interpretive_majority: agenda setter and beneficiary (institutional/constrained) â defines categories and keeps line-drawing authority
 *   - - lower_courts_and_juries: payer and secondary administrator (organized/constrained) â apply the tests at volume without guidance
 *   - - speech_litigants: payer (moderate/constrained) â buy uncertainty with fees and delay
 *   - - disfavored_speakers: primary target (powerless/trapped) â sit near or inside the unprotected categories
 *   - - protected_core_speakers: beneficiary (powerful/mobile) â sheltered by the protected core
 *   - - elected_legislatures: excluded seat (powerful/constrained) â displaced value judgments
 *   - - civil_liberties_litigators: payer and partial beneficiary (organized/constrained) â bring the test cases
 *   - - listeners_and_targets_of_protected_speech: excluded seat (powerless/trapped) â carry harms that are weighed but not represented
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(first_amendment_speech_protection__categorical_balancing_reading, 0.57).
domain_priors:suppression_score(first_amendment_speech_protection__categorical_balancing_reading, 0.48).
domain_priors:theater_ratio(first_amendment_speech_protection__categorical_balancing_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(first_amendment_speech_protection__categorical_balancing_reading, extractiveness, 0.57).
narrative_ontology:constraint_metric(first_amendment_speech_protection__categorical_balancing_reading, suppression_requirement, 0.48).
narrative_ontology:constraint_metric(first_amendment_speech_protection__categorical_balancing_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(first_amendment_speech_protection__categorical_balancing_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(first_amendment_speech_protection__categorical_balancing_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(first_amendment_speech_protection__categorical_balancing_reading, tangled_rope).
narrative_ontology:human_readable(first_amendment_speech_protection__categorical_balancing_reading, "First Amendment Speech Protection (Categorical Balancing Reading)").
narrative_ontology:topic_domain(first_amendment_speech_protection__categorical_balancing_reading, "legal/political/constitutional").

domain_priors:requires_active_enforcement(first_amendment_speech_protection__categorical_balancing_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(first_amendment_speech_protection__categorical_balancing_reading, 'a72f8314-5a40-4a8f-aed8-5ecc1da93e23').
narrative_ontology:cs_kernel_codification('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', fixed_text).
narrative_ontology:cs_authority_grounding('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', practice).
narrative_ontology:cs_interpretation_layer_present('a72f8314-5a40-4a8f-aed8-5ecc1da93e23').
narrative_ontology:cs_reading_relation('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', first_amendment_speech_protection__absolutist_reading, coexists_with).
narrative_ontology:cs_reading_relation('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', first_amendment_speech_protection__harm_limited_reading, influences).
narrative_ontology:cs_axiom('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', foundational, protection_tracks_judicial_value_weighing).
narrative_ontology:cs_axiom_status(protection_tracks_judicial_value_weighing, holdable).
narrative_ontology:cs_axiom_grounding('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', protection_tracks_judicial_value_weighing, conventional).
narrative_ontology:cs_axiom('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', secondary, unprotected_categories_remain_judicially_revisable).
narrative_ontology:cs_axiom_status(unprotected_categories_remain_judicially_revisable, holdable).
narrative_ontology:cs_axiom_grounding('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', unprotected_categories_remain_judicially_revisable, instrumental).
narrative_ontology:cs_reference_frame('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', judicial_balancing_primacy).
narrative_ontology:cs_drift_state('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', contemporary_tiered_scrutiny_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('a72f8314-5a40-4a8f-aed8-5ecc1da93e23', '').
narrative_ontology:cs_kernel_id(first_amendment_speech_protection__categorical_balancing_reading, first_amendment_speech_protection).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(first_amendment_speech_protection__categorical_balancing_reading, protected_core_speakers).
narrative_ontology:constraint_beneficiary(first_amendment_speech_protection__categorical_balancing_reading, supreme_court_interpretive_majority).
narrative_ontology:constraint_victim(first_amendment_speech_protection__categorical_balancing_reading, disfavored_speakers).
narrative_ontology:constraint_victim(first_amendment_speech_protection__categorical_balancing_reading, speech_litigants).
narrative_ontology:constraint_victim(first_amendment_speech_protection__categorical_balancing_reading, lower_courts_and_juries).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(first_amendment_speech_protection__categorical_balancing_reading, civil_liberties_litigators).
narrative_ontology:constraint_victim(first_amendment_speech_protection__categorical_balancing_reading, civil_liberties_litigators).
narrative_ontology:constraint_vindicates(first_amendment_speech_protection__categorical_balancing_reading, judicial_interpretive_supremacy).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% A majority of the Supreme Court defines which expression the First Amendment protects by announcing and revising categories and by setting the weight given to speech value against asserted harm. Every new category or balancing formula is a decision the political branches cannot make for it, so the institution accumulates line-drawing authority. Leaving the framework is costly: declining to adjudicate would hand speech policy back to legislatures and states.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__categorical_balancing_reading, supreme_court_interpretive_majority, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(first_amendment_speech_protection__categorical_balancing_reading, supreme_court_interpretive_majority, beneficiary).

% Apply multi-factor tests to ordinary disputes over picketing, permits, student speech, protests, licensing, and criminal charges. They carry the volume: each case demands an estimate of speech value and harm without a fixed metric, and their errors become the raw material from which the higher courts refine categories. They cannot decline the cases that arrive.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__categorical_balancing_reading, lower_courts_and_juries, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(first_amendment_speech_protection__categorical_balancing_reading, lower_courts_and_juries, agenda_setter).

% Individuals, journalists, businesses, and organizations who must litigate to learn whether their expression is protected. They bear legal fees, delay, and uncertainty, and the answer often depends on which factors a particular panel emphasizes. Settlement or self-censorship is usually cheaper than an answer.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__categorical_balancing_reading, speech_litigants, payer,
    moderate, biographical, constrained, national).

% Speakers whose expression is profane, disorderly, sexually explicit, ideologically marginal, or associated with unpopular minorities, and who therefore sit near or inside the categories treated as outside protection. Some face criminal exposure for threats, incitement, or obscenity; most face quieter costs in permit denials, licensing refusals, and chill. Their claim that their speech has value is argued inside the same weighing they are already losing.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__categorical_balancing_reading, disfavored_speakers, payer,
    powerless, immediate, trapped, national).

% Established media, well-resourced political speakers, and commercial publishers whose expression sits in the comfortably protected core. They receive predictable legal shelter and can afford the litigation that makes it real. They do not administer the doctrine, but its categories reliably favor their forms of speech, and they can relocate operations when a particular rule turns against them.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__categorical_balancing_reading, protected_core_speakers, beneficiary,
    powerful, biographical, mobile, national).

% Congress and state assemblies may enact speech rules, but their judgments about which expression is valuable or harmful are displaced when courts reweigh the balance. They keep formal authority and can sometimes draft around a ruling, yet they are excluded from the actual line-drawing. They would object that these are political value judgments that the text assigned to them.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__categorical_balancing_reading, elected_legislatures, excluded,
    powerful, generational, constrained, national).

% Advocacy organizations that bring test cases and argue about where protection should attach. They win occasional expansions of the protected set and pay for the attempt in decades of litigation; their framing is often absorbed into a balancing test in a form they did not choose. They depend on the judiciary as the forum even while arguing against its discretion.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__categorical_balancing_reading, civil_liberties_litigators, payer,
    organized, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(first_amendment_speech_protection__categorical_balancing_reading, civil_liberties_litigators, beneficiary).

% The audiences most directly affected by expression the categories protect: targets of residential picketing, communities exposed to hateful demonstrations, people whose personal information is published. Their asserted harm is the harm side of the scale, but they are not parties to the weighing and cannot appeal its result. They would argue that the harm they carry is systematically discounted against the speech value asserted by others.
narrative_ontology:constraint_stakeholder(first_amendment_speech_protection__categorical_balancing_reading, listeners_and_targets_of_protected_speech, excluded,
    powerless, immediate, trapped, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(first_amendment_speech_protection__categorical_balancing_reading, supreme_court_interpretive_majority).
narrative_ontology:fixing_cost_class(first_amendment_speech_protection__categorical_balancing_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, public framework for resolving conflicts between expression and competing interests without requiring each conflict to become a political settlement: speakers, officials, juries, and courts can anticipate roughly which expression is protected, and disputes get a forum that must give reasons.
% TRANSFER_FUNCTION: Moves interpretive authority from legislatures and speakers to courts; allocates the risk of error between speakers near the protected core (insulated) and speakers near the margins (who carry chill, prosecution risk, and litigation cost); and moves money from litigants to the legal profession.
% ABSENT_VOICES: People chilled before any dispute arises never appear at all. The named excluded seats are the elected legislatures, whose value judgments are displaced, and the listeners and targets who carry the harms being weighed but are not parties to the weighing. Comparative courts, whose frameworks never enter the balance, are absent as well.
% DISAPPEARANCE_RATIONALE: If the doctrine vanished overnight, legislatures and states would immediately fill the space with their own speech rules, lower courts would have no framework for pending cases, and the protected core would lose its shelter. The entire allocation of who may speak and who may complain would be renegotiated.
% FOUNDING_PROBLEM: The founding-era problem was legislative and executive censorship: seditious-libel prosecutions, prior restraints through licensing, and punishment of criticism of the government. The amendment was built to bar Congress from abridging expression.
% FOUNDING_PROBLEM_CORROBORATION: The Court attests the problem is live, citing new censorship threats and platform power. Outside the beneficiary set, founding-era historians document the sedition-prosecution origin, and civil-liberties litigants plus comparative scholars attest that the problem persists in changed form while arguing that judicial balancing has itself become part of the censorship apparatus rather than only its remedy. No party disputes that the original problem was legislative; they dispute whether the present arrangement solves it.
narrative_ontology:disappearance_verdict(first_amendment_speech_protection__categorical_balancing_reading, world_rearranges).
narrative_ontology:founding_problem_status(first_amendment_speech_protection__categorical_balancing_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(first_amendment_speech_protection__categorical_balancing_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(first_amendment_speech_protection__categorical_balancing_reading, 'none', 1).
narrative_ontology:epsilon_provenance(first_amendment_speech_protection__categorical_balancing_reading, 0.57, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(first_amendment_speech_protection__categorical_balancing_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(first_amendment_speech_protection__categorical_balancing_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(first_amendment_speech_protection__categorical_balancing_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Time points are years since 1791, so the interval 0-235 runs from enactment to the present, and every tracked metric is authored at all seven points on that one shared grid. Base extractiveness rises from 0.30 as categories and judicial line-drawing authority accumulate through the 19th and early 20th centuries, peaks near 0.64 in the mid-20th-century repression era (subversive-advocacy and sedition prosecutions under balancing formulas such as clear-and-present-danger), and settles near 0.57 after the modern categorical turn (Brandenburg, strict scrutiny, content neutrality presumptions). Theater ratio measures the gap between the announced method (case-by-case weighing) and the operative one (tier and category): it peaks at 0.47 in the same era and stays substantial at 0.42 because the balancing rhetoric performs a legitimacy the categories themselves deliver. Suppression requirement tracks enforcement capacity: low in the early republic, rising with federal speech prosecution, falling after the 1960s. Accessibility collapse is 0.35 because rival frameworks (absolutism, harm-limited protection, state variation, comparative models) remain available; resistance is 0.55 because dissenting justices, scholars, litigants, legislators, and marginalized speakers actively contest the doctrine.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the structure looks like the only workable response to an impossible text: someone must decide, and courts decide with reasons. From the disfavored-speaker seat the same structure looks like a permission slip whose categories are populated by the preferences of the comfortable. Lower courts meet it as volume without guidance, litigants as cost without answer, protected-core speakers as a reliable shelter they did not build, and the excluded seats as a conversation conducted about them without them. The engine computes these seat differences from the power and exit data; the story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The supreme_court_interpretive_majority both sets the rules and collects interpretive authority, with constrained exit (it cannot abandon the role without ceding authority to legislatures), so its d sits near the beneficiary end despite its agenda-setting role. protected_core_speakers are beneficiaries with mobile exit: d near 0. disfavored_speakers are targets with trapped exit: d near 1. speech_litigants and lower_courts_and_juries are targets with constrained exit: high d but below the trapped seat. The two excluded seats are positioned by role rather than by d. No overrides are declared because the beneficiary/victim structure already differentiates the seats; an override would only be needed if the derivation flattened them.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's original mandate (barring legislative censorship) is plausibly partly obsolete: the text was written against a Congress of a different institutional form, and the judiciary has become a primary speech regulator. Classifying the structure as hybrid rather than pure extraction matters because a pure-extraction reading would treat the coordination service (predictability, reasoned forum, stable expectations for speakers and officials) as incidental cover, while a pure-coordination reading would make invisible the asymmetry in who pays for the categories and who collects the authority. The R5 interview is deliberately not allowed to resolve this: it is consumed only for the mismatch between founding-problem status and disappearance verdict, never as a claim. The fixing-cost judgment is prohibitive because whoever could change the doctrine (the Court itself) would have to surrender the authority that constitutes its seat, or the polity would need a constitutional amendment.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between the categorical-balancing, absolutist, and harm-limited readings structurally located?',
    'Compare case outcomes across the three frameworks: whether the protected set is generated by judicial weighing, by a categorical text rule, or by a demonstrable-harm threshold.',
    'If the disagreement is only rhetorical and all three produce identical category boundaries in practice, the readings collapse into one constraint; if they produce different boundaries for disfavored speakers, they are structurally distinct constraints with different victim sets.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint instantiates one reading of a contested kernel; the reading''s structural location is the open question.').

omega_variable(
    category_selection_majoritarian_bias,
    'Do the protected and unprotected categories track speech value, or the preferences of the deciding majority?',
    'Systematic comparison of outcome patterns across categories by speaker identity (political affiliation, minority status, sexual content, religious content), controlling for asserted harm.',
    'If categories track majority preference more than measured harm, the balancing is a legitimating form and extractiveness is higher than authored; if they track harm, the coordination function is dominant.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(category_selection_majoritarian_bias, empirical, 'Whether categorical balancing is principled or majoritarian.').

omega_variable(
    interpretive_control_benefit_or_cost,
    'Is the judiciary''s interpretive control over speech categories a coordination service or a self-serving extraction?',
    'Compare judicial outcomes with legislative and comparative alternatives on the same disputed expression, and test whether the Court''s categories systematically protect its own authority.',
    'If control is chiefly self-serving, the institutional seat''s directionality shifts toward the target end and the hybrid classification tightens toward extraction; if it is a service, the coordination component dominates.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_control_benefit_or_cost, conceptual, 'Whether judicial line-drawing coordinates or captures.').

omega_variable(
    stated_balancing_vs_operational_rules,
    'Does the doctrine actually operate as case-by-case balancing, or as categorical tiers and rules that the balancing language legitimates?',
    'Code decided cases for whether outcomes are predicted by category membership and scrutiny tier rather than by case-specific weights.',
    'If rules dominate, the theater ratio is understated and the real constraint is a category-enforcement system; if genuine weighing dominates, predictability is lower and the extraction from litigants is higher.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(stated_balancing_vs_operational_rules, empirical, 'The gap between the announced method and the operative one.').

omega_variable(
    victim_set_boundary,
    'Whose costs count in the victim set: only speakers denied protection, or also audiences who carry the harms of protected speech?',
    'Apply a normative choice about whose interests the First Amendment serves (speaker-centered vs audience-centered) consistently to the beneficiary and victim declarations.',
    'An audience-centered accounting moves listeners from excluded bystanders to victims and shifts the directionality of the balancing structure; a speaker-centered one leaves them outside.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, preference, 'Whether audiences harmed by protected speech belong in the victim set.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(first_amendment_speech_protection__categorical_balancing_reading, 0, 235).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(firs_tr_t0, first_amendment_speech_protection__categorical_balancing_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(firs_tr_t40, first_amendment_speech_protection__categorical_balancing_reading, theater_ratio, 40, 0.14).
narrative_ontology:measurement(firs_tr_t80, first_amendment_speech_protection__categorical_balancing_reading, theater_ratio, 80, 0.22).
narrative_ontology:measurement(firs_tr_t120, first_amendment_speech_protection__categorical_balancing_reading, theater_ratio, 120, 0.33).
narrative_ontology:measurement(firs_tr_t160, first_amendment_speech_protection__categorical_balancing_reading, theater_ratio, 160, 0.47).
narrative_ontology:measurement(firs_tr_t200, first_amendment_speech_protection__categorical_balancing_reading, theater_ratio, 200, 0.4).
narrative_ontology:measurement(firs_tr_t235, first_amendment_speech_protection__categorical_balancing_reading, theater_ratio, 235, 0.42).

% Extraction over time
narrative_ontology:measurement(firs_be_t0, first_amendment_speech_protection__categorical_balancing_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(firs_be_t40, first_amendment_speech_protection__categorical_balancing_reading, base_extractiveness, 40, 0.38).
narrative_ontology:measurement(firs_be_t80, first_amendment_speech_protection__categorical_balancing_reading, base_extractiveness, 80, 0.44).
narrative_ontology:measurement(firs_be_t120, first_amendment_speech_protection__categorical_balancing_reading, base_extractiveness, 120, 0.52).
narrative_ontology:measurement(firs_be_t160, first_amendment_speech_protection__categorical_balancing_reading, base_extractiveness, 160, 0.64).
narrative_ontology:measurement(firs_be_t200, first_amendment_speech_protection__categorical_balancing_reading, base_extractiveness, 200, 0.58).
narrative_ontology:measurement(firs_be_t235, first_amendment_speech_protection__categorical_balancing_reading, base_extractiveness, 235, 0.57).

% Suppression requirement over time
narrative_ontology:measurement(firs_su_t0, first_amendment_speech_protection__categorical_balancing_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(firs_su_t40, first_amendment_speech_protection__categorical_balancing_reading, suppression_requirement, 40, 0.3).
narrative_ontology:measurement(firs_su_t80, first_amendment_speech_protection__categorical_balancing_reading, suppression_requirement, 80, 0.38).
narrative_ontology:measurement(firs_su_t120, first_amendment_speech_protection__categorical_balancing_reading, suppression_requirement, 120, 0.5).
narrative_ontology:measurement(firs_su_t160, first_amendment_speech_protection__categorical_balancing_reading, suppression_requirement, 160, 0.68).
narrative_ontology:measurement(firs_su_t200, first_amendment_speech_protection__categorical_balancing_reading, suppression_requirement, 200, 0.45).
narrative_ontology:measurement(firs_su_t235, first_amendment_speech_protection__categorical_balancing_reading, suppression_requirement, 235, 0.48).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(first_amendment_speech_protection__categorical_balancing_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(first_amendment_speech_protection__categorical_balancing_reading, first_amendment_speech_protection__absolutist_reading).
narrative_ontology:affects_constraint(first_amendment_speech_protection__categorical_balancing_reading, first_amendment_speech_protection__harm_limited_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposing the first_amendment_speech_protection kernel into three readings. Each reading is a separate constraint with its own epsilon, beneficiary/victim structure, and victim set; none of them is the 'real' one for classification purposes. This story is the categorical-balancing member.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
