% ============================================================================
% CONSTRAINT STORY: turkish_graphemic_substrate__gradual_transition_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_turkish_graphemic_substrate__gradual_transition_reading, []).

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
 *   constraint_id: turkish_graphemic_substrate__gradual_transition_reading
 *   human_readable: Managed Dual-Script Transition Window (Turkish Graphemic Substrate)
 *   domain: political_linguistics/state_formation/cultural_engineering
 *
 * SUMMARY:
 *   After the 1928 adoption of the Latin alphabet, the Republic had to decide
 *   not whether the script would change but how the change would be carried
 *   out. The Ottoman textual corpus, the religious schools, the legal
 *   archive, and most of the people who could read were in Arabic script; the
 *   new school system, the civil service, and the print economy were being
 *   rebuilt in Latin. This constraint is the arrangement in which both
 *   scripts remain legally and pedagogically alive for a bounded window of
 *   five to fifteen years before the Latin script becomes exclusive. Its
 *   justification is intergenerational transfer: the cohort that holds the
 *   corpus in the old script is still alive and teaching while the cohort
 *   that will inherit it in the new script is still in school. The window is
 *   expensive (dual printing, dual teacher training, a two-track curriculum),
 *   slow (state homogenization proceeds at the pace of the slower track), and
 *   bounded by statute. Epsilon's referent is this arrangement as it
 *   operates, including the public-space restrictions the state keeps
 *   enforcing underneath the coexistence; the reading's endorsed alternative,
 *   a better-funded and longer coexistence, is not the referent.
 *
 * KEY AGENTS:
 *   - kemalist_state_reformers: agenda setter (institutional/constrained) - administers the window, the curriculum, and the sunset date
 *   - ottoman_literate_elite: beneficiary (moderate/constrained) - temporary public usability of the Ottoman corpus
 *   - madrasa_ulema: beneficiary and payer, identity-locked (organized/identity_locked) - institutional life during the window, prosecution underneath it
 *   - rural_older_cohorts: beneficiary but excluded from the negotiation (powerless/constrained) - transmission chain preserved within their lifetime
 *   - arabic_script_print_workers: beneficiary (moderate/trapped) - market extended exactly to the sunset
 *   - dual_literacy_school_cohorts: payer (powerless/constrained) - doubled literacy load with no voice
 *   - secular_nationalist_intelligentsia: payer (organized/mobile) - delayed standardization and a rival institutional sphere kept alive
 *   - kurmanji_kurdish_speakers: excluded (powerless/constrained) - outside the coexistence menu entirely
 *   - language_planning_comparativists: analytical observer (analytical/analytical) - compares transition lengths, decides nothing
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(turkish_graphemic_substrate__gradual_transition_reading, 0.4).
domain_priors:suppression_score(turkish_graphemic_substrate__gradual_transition_reading, 0.45).
domain_priors:theater_ratio(turkish_graphemic_substrate__gradual_transition_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(turkish_graphemic_substrate__gradual_transition_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(turkish_graphemic_substrate__gradual_transition_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(turkish_graphemic_substrate__gradual_transition_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(turkish_graphemic_substrate__gradual_transition_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(turkish_graphemic_substrate__gradual_transition_reading, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(turkish_graphemic_substrate__gradual_transition_reading, scaffold).
narrative_ontology:human_readable(turkish_graphemic_substrate__gradual_transition_reading, "Managed Dual-Script Transition Window (Turkish Graphemic Substrate)").
narrative_ontology:topic_domain(turkish_graphemic_substrate__gradual_transition_reading, "political_linguistics/state_formation/cultural_engineering").

domain_priors:requires_active_enforcement(turkish_graphemic_substrate__gradual_transition_reading).
narrative_ontology:has_sunset_clause(turkish_graphemic_substrate__gradual_transition_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(turkish_graphemic_substrate__gradual_transition_reading, '91c84731-c790-439e-b8ac-d8aec1b59a89').
narrative_ontology:cs_kernel_codification('91c84731-c790-439e-b8ac-d8aec1b59a89', formalized).
narrative_ontology:cs_authority_grounding('91c84731-c790-439e-b8ac-d8aec1b59a89', practice).
narrative_ontology:cs_interpretation_layer_present('91c84731-c790-439e-b8ac-d8aec1b59a89').
narrative_ontology:cs_reading_relation('91c84731-c790-439e-b8ac-d8aec1b59a89', turkish_graphemic_substrate__ottoman_continuity_reading, coexists_with).
narrative_ontology:cs_reading_relation('91c84731-c790-439e-b8ac-d8aec1b59a89', turkish_graphemic_substrate__secular_nationalist_reading, influences).
narrative_ontology:cs_axiom('91c84731-c790-439e-b8ac-d8aec1b59a89', foundational, intergenerational_transfer_sets_transition_pace).
narrative_ontology:cs_axiom_status(intergenerational_transfer_sets_transition_pace, holdable).
narrative_ontology:cs_axiom_grounding('91c84731-c790-439e-b8ac-d8aec1b59a89', intergenerational_transfer_sets_transition_pace, empirically_contingent).
narrative_ontology:cs_axiom('91c84731-c790-439e-b8ac-d8aec1b59a89', foundational, coexistence_is_sunset_bounded).
narrative_ontology:cs_axiom_status(coexistence_is_sunset_bounded, holdable).
narrative_ontology:cs_axiom_grounding('91c84731-c790-439e-b8ac-d8aec1b59a89', coexistence_is_sunset_bounded, instrumental).
narrative_ontology:cs_reference_frame('91c84731-c790-439e-b8ac-d8aec1b59a89', managed_biliteracy_succession).
narrative_ontology:cs_drift_state('91c84731-c790-439e-b8ac-d8aec1b59a89', post_1928_unilateral_implementation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('91c84731-c790-439e-b8ac-d8aec1b59a89', '').
narrative_ontology:cs_kernel_id(turkish_graphemic_substrate__gradual_transition_reading, turkish_graphemic_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__gradual_transition_reading, ottoman_literate_elite).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__gradual_transition_reading, madrasa_ulema).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__gradual_transition_reading, rural_older_cohorts).
narrative_ontology:constraint_beneficiary(turkish_graphemic_substrate__gradual_transition_reading, arabic_script_print_workers).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__gradual_transition_reading, dual_literacy_school_cohorts).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__gradual_transition_reading, secular_nationalist_intelligentsia).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(turkish_graphemic_substrate__gradual_transition_reading, madrasa_ulema).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the substrate transition: sets the statutory sunset date, the school curriculum, the legal domains in which each script may appear, and the budget for dual printing and teacher training. Bears the fiscal and administrative cost of running two textual infrastructures at once, and gives up the speed of homogenization that a single-script program would deliver. Can end the window at any time at low cost to itself, which is the real guarantee structure the other seats have to live with.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__gradual_transition_reading, kemalist_state_reformers, agenda_setter,
    institutional, generational, constrained, national).

% Civil servants, poets, translators, and journalists at home in the Arabic-script Ottoman corpus. The window keeps their competence publicly usable and keeps them employed as transmitters of the corpus. Their benefit is bounded by the sunset: after it, the same competence becomes a private or antiquarian specialty, and they know the date.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__gradual_transition_reading, ottoman_literate_elite, beneficiary,
    moderate, biographical, constrained, national).

% Religious scholars whose students, texts, and waqf income are in Arabic script. The window leaves them legally alive for a few more cohorts of students, while the same years bring the closure of the imam-hatip schools, the ban on the Arabic call to prayer, and prosecutions for Arabic-script copying of religious texts. Their script is not a skill they could trade for another one; it is what their office is.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__gradual_transition_reading, madrasa_ulema, beneficiary,
    organized, generational, identity_locked, national).
narrative_ontology:stakeholder_secondary_role(turkish_graphemic_substrate__gradual_transition_reading, madrasa_ulema, payer).

% Older villagers, especially women, whose access to the Qur'an, to legal documents, and to written religious knowledge runs through Arabic-script literacy or through the person who holds it. The window preserves the chain of transmission they depend on; the sunset breaks it inside their lifetime. They sit in neither the curriculum commissions nor the religious councils that negotiate the window's length.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__gradual_transition_reading, rural_older_cohorts, beneficiary,
    powerless, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(turkish_graphemic_substrate__gradual_transition_reading, rural_older_cohorts, excluded).

% Scribes, calligraphers, typesetters, and the paper and ink trade of the Arabic-script press. The window extends their market for exactly as long as the sunset allows; after it, their craft has no domestic buyers outside private religious copying, which is itself prosecuted in some years.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__gradual_transition_reading, arabic_script_print_workers, beneficiary,
    moderate, biographical, trapped, national).

% Children expected to reach functional literacy in two scripts inside the window, in a school system with the same teachers and a longer curriculum. They carry the doubled learning load and the uneven quality of the transition's schools, and they have no voice in setting either the curriculum or the sunset date. Their cost is concentrated precisely in the years the window is meant to protect.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__gradual_transition_reading, dual_literacy_school_cohorts, payer,
    powerless, biographical, constrained, national).

% Teachers, writers, and officials who hold that the civilizational break is the condition of modernization. The window delays the standard print market they depend on, keeps a rival institutional sphere publicly alive, and contests their account of what the change was for. They are not trapped: they organize, publish, and litigate, and they administer the very curriculum they criticize.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__gradual_transition_reading, secular_nationalist_intelligentsia, payer,
    organized, generational, mobile, national).

% Speakers of Kurdish and other non-Turkish script communities whose writing was suppressed in the same years and whose Latin alphabet was itself banned. The window's menu of coexistence covers Ottoman Turkish in Arabic script and Turkish in Latin script; they are outside it by construction, and their schools and publications are closed whether the window is open or not.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__gradual_transition_reading, kurmanji_kurdish_speakers, excluded,
    powerless, generational, constrained, regional).

% Scholars and advisers who compare script transitions (Azerbaijan, Central Asia, Korea's mixed script, Japan's postwar simplification) and model how the length of a dual-script period interacts with literacy rates and intergenerational transmission. They hold no decision seat; their comparisons are cited by every other seat and settle nothing.
narrative_ontology:constraint_stakeholder(turkish_graphemic_substrate__gradual_transition_reading, language_planning_comparativists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(turkish_graphemic_substrate__gradual_transition_reading, diffuse).
narrative_ontology:fixing_cost_class(turkish_graphemic_substrate__gradual_transition_reading, cheap).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: A script coordinates access to a shared textual corpus, a school system, and a print market. During a substrate change the coordination problem is the hand-off: the generation that holds knowledge in the old script must still be able to hand it to the generation being schooled in the new one. The window coordinates that hand-off, and it coordinates the competing claims of the religious and the secular textual spheres on the same national community.
% TRANSFER_FUNCTION: Moves literacy labor, fiscal resources, and public standing. From the school cohorts (who learn twice) and the treasury (which pays for dual printing and teaching) toward the preservation of the Ottoman corpus's usability, held by the older literate cohorts, the religious scholars, and the Arabic-script print trade; and, at the sunset, converts the public standing of the Arabic-script world into Latin-script print capital.
% ABSENT_VOICES: Kurdish and other non-Turkish script communities, whose writing was suppressed in the same years and who are outside the coexistence menu, and the illiterate rural majority, especially women, whose access to text is mediated by others and who sit in neither the state's nor the ulema's councils. The rural old would object to the sunset; the Kurdish speakers would object to the menu; neither is in the room where the window's length is set.
% DISAPPEARANCE_RATIONALE: If the window vanished (either closed early or extended indefinitely), the school curriculum, the print market, the ulema's institutional standing, the Ottoman literary professions, and the timetable of state homogenization would all reorganize. The one thing that would not change is the eventual dominance of the Latin script in public life; what the window determines is who pays for the transition and over how many generations.
% FOUNDING_PROBLEM: The Republic needed a mass print public and universal schooling while most of the legitimate textual world was in Arabic script and knowledge transmission ran through religious institutions. The substrate change was the instrument; the pace of it is the problem this arrangement addresses.
% FOUNDING_PROBLEM_CORROBORATION: The state attests that the problem was solved by the 1928 change and that the window is only transitional; Ottoman literary scholars, religious press circles, and later comparative language planners attest that the transmission problem was deferred rather than solved. Corroboration from outside the benefiting parties comes from the state's own literacy and school statistics, from foreign education advisers the state itself invited, and from the recurring public debate over access to the Ottoman corpus in the decades after the window closed, including the recurring 2010s disputes over Ottoman in the secondary curriculum.
narrative_ontology:disappearance_verdict(turkish_graphemic_substrate__gradual_transition_reading, world_rearranges).
narrative_ontology:founding_problem_status(turkish_graphemic_substrate__gradual_transition_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(turkish_graphemic_substrate__gradual_transition_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(turkish_graphemic_substrate__gradual_transition_reading, 'none', 1).
narrative_ontology:epsilon_provenance(turkish_graphemic_substrate__gradual_transition_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(turkish_graphemic_substrate__gradual_transition_reading_tests).
:- end_tests(turkish_graphemic_substrate__gradual_transition_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is moderate (0.40) and spread: the doubled school curriculum falls on children, the fiscal cost on the treasury, and the slow conversion of the Arabic-script world's public standing on its bearers. Suppression is higher than extraction (0.45) because the window does not suspend the state's restrictions on the old script in public space; the suppression_requirement series rises to a peak in the mid-1930s, when the call to prayer, the religious schools, and Arabic-script copying were all being closed or prosecuted, and then falls as the coercive work is done by normalization rather than force. Theater rises monotonically (0.16 to 0.40) as the sunset is administered rather than approached: commissions, curriculum revisions, and declarations of coexistence accumulate while the institutional base the window is supposed to protect shrinks. The measurement grid is shared across all three metrics at six time points; the points after 1931 are marked projected because the window as designed was not the window that ran.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently because their structural positions differ. From the administering state's seat the window is a managed coordination process with a fiscal cost and a legitimacy gain, and its directionality is roughly symmetric. From the school cohort's seat the same arrangement is a doubled burden with no voice, and its directionality sits near the target end. From the ulema's seat the window is a reprieve granted by the same authority that prosecutes them, which makes them simultaneous beneficiaries and payers. From the Ottoman literate elite's seat it is a deferral of obsolescence. The engine computes each seat's type from power, exit, and directionality data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiaries are the seats whose textual world stays usable while the window is open: the Ottoman literate elite, the religious scholars, the older rural cohorts, and the Arabic-script print trade. The victims are the seats that bear the costs: the school cohorts, who learn twice, and the secular nationalist intelligentsia, whose print standardization and institutional project are delayed. Exit options modulate the values: the school cohorts are powerless with constrained exit, so they sit near the full-target end; the ulema are identity-locked, which keeps their directionality high even though they benefit, because the window's end is the end of their office. The single override is for the institutional power atom: the state administration is neither a beneficiary nor a victim of the window it runs, and a derivation from beneficiary/victim membership alone would misplace it, so its d is set at 0.45 to express the fiscal cost it bears against the legitimacy and control it retains.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the window is coordination that happens to cost something, or extraction wearing a transition's clothes. The authored claim is scaffold: a temporary, sunset-bounded support whose justification is the hand-off rather than the steady state. The metrics are authored independently and do not flatter that claim: suppression above extraction, a theater ratio that rises as the sunset approaches, and an accessibility collapse that is only moderate because the window keeps both textual worlds reachable. If the engine computes a more extractive profile from this data, that divergence is the finding: the administered coexistence and the public-space suppression are the same arrangement, and the transition may be the form in which the old script's extinction is scheduled rather than prevented. The receipt surface is authored as diffuse with a cheap fixing cost: the window's gains are a deferral distributed across several seats rather than a revenue captured by one, and the administering state can end the window at low cost to itself, which is what makes the arrangement a transition rather than a settled institution.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the disagreement among readings of the Turkish graphemic substrate actually sit: in which script is legitimate, or in how fast the state may homogenize?',
    'Compare the readings'' beneficiary and victim sets and their suppression profiles side by side. If the readings agree on the coordination function of a shared script and differ only in timetable, the disagreement is about pace; if they differ on who holds public legitimacy, it is about legitimacy.',
    'If the disagreement is mainly about pace, this reading and the secular-nationalist reading are variants of one position and should share most of their structural data; if about legitimacy, they are distinct constraints with different victim sets.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading (gradual_transition_reading) of kernel turkish_graphemic_substrate; the omega records where the contest is located.').

omega_variable(
    sibling_readings_structural_delta,
    'What would the sibling readings change structurally if they were the reading in force?',
    'Read this constraint against its siblings: ottoman_continuity_reading makes the Arabic-script textual world the permanent beneficiary and the Latin print economy the constrained party; secular_nationalist_reading concentrates the Ottoman literate cohorts'' losses into a single generation with immediate replacement.',
    'Under continuity, the ulema move from temporary beneficiaries to structural beneficiaries and the school cohorts stop carrying a double load; under secular nationalism, the window''s beneficiaries lose their deferral and the extraction is compressed into one generation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_readings_structural_delta, conceptual, 'Structural deltas of the sibling readings (ottoman_continuity_reading, secular_nationalist_reading).').

omega_variable(
    coexistence_or_staged_extinction,
    'Is the dual-script window genuine coexistence, or a staged extinction of the Arabic-script textual world administered more slowly?',
    'Track institutional survival during and after the window: Arabic-script instruction, religious press output, prosecutions for Arabic-script copying, and whether public-space restrictions rise while the window is nominally open.',
    'If it is staged extinction, the beneficiaries'' gains are a deferral rather than a transfer and the measured coexistence overstates the protection the window provides.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coexistence_or_staged_extinction, empirical, 'Whether the window is real coexistence or a slower rate of extinction.').

omega_variable(
    transition_window_length,
    'What window length actually preserves intergenerational transfer: five, fifteen, or a full generational cycle of twenty-five to thirty years?',
    'Literacy and transmission data from comparable script changes, correlated with the age structure of the literate cohort and the share of teachers competent in the old script.',
    'A window shorter than one generational cycle shifts the burden onto the school cohorts and fails the transmission goal; a longer window raises implementation costs and turns the temporary arrangement into a permanent dual system.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(transition_window_length, empirical, 'Optimal length of the dual-script window.').

omega_variable(
    sunset_credibility,
    'Will the statutory sunset be honored, or extended indefinitely by the authority that administers it?',
    'Observe whether the sunset date is revised, whether dual-script institutional funding rises or falls as the date approaches, and whether the administering authority''s own interests align with termination.',
    'If the sunset is not credible, the arrangement is a permanent settlement presented as a transition, and the beneficiaries'' temporary gains become structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sunset_credibility, empirical, 'Credibility of the sunset clause.').

omega_variable(
    suppression_structural_or_internalized,
    'Is the suppression of the Arabic-script world during the window structural (bans, closures, prosecutions) or internalized (its bearers coming to treat their own script as backward)?',
    'Post-window persistence: if Arabic-script literacy survives privately once the legal bans lift, the suppression was structural and reversible; if it does not, internalization is the deeper mechanism.',
    'If internalized, the measured suppression understates the constraint''s force and the window''s protective claim is weaker than the coexistence framing suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural vs. internalized suppression of the old script.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(turkish_graphemic_substrate__gradual_transition_reading, 1928, 1943).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(turk_tr_t1928, turkish_graphemic_substrate__gradual_transition_reading, theater_ratio, 1928, 0.16).
narrative_ontology:measurement_basis(turk_tr_t1928, observed).
narrative_ontology:measurement(turk_tr_t1931, turkish_graphemic_substrate__gradual_transition_reading, theater_ratio, 1931, 0.22).
narrative_ontology:measurement_basis(turk_tr_t1931, observed).
narrative_ontology:measurement(turk_tr_t1934, turkish_graphemic_substrate__gradual_transition_reading, theater_ratio, 1934, 0.3).
narrative_ontology:measurement_basis(turk_tr_t1934, projected).
narrative_ontology:measurement(turk_tr_t1937, turkish_graphemic_substrate__gradual_transition_reading, theater_ratio, 1937, 0.36).
narrative_ontology:measurement_basis(turk_tr_t1937, projected).
narrative_ontology:measurement(turk_tr_t1940, turkish_graphemic_substrate__gradual_transition_reading, theater_ratio, 1940, 0.39).
narrative_ontology:measurement_basis(turk_tr_t1940, projected).
narrative_ontology:measurement(turk_tr_t1943, turkish_graphemic_substrate__gradual_transition_reading, theater_ratio, 1943, 0.4).
narrative_ontology:measurement_basis(turk_tr_t1943, projected).

% Extraction over time
narrative_ontology:measurement(turk_be_t1928, turkish_graphemic_substrate__gradual_transition_reading, base_extractiveness, 1928, 0.28).
narrative_ontology:measurement_basis(turk_be_t1928, observed).
narrative_ontology:measurement(turk_be_t1931, turkish_graphemic_substrate__gradual_transition_reading, base_extractiveness, 1931, 0.34).
narrative_ontology:measurement_basis(turk_be_t1931, observed).
narrative_ontology:measurement(turk_be_t1934, turkish_graphemic_substrate__gradual_transition_reading, base_extractiveness, 1934, 0.41).
narrative_ontology:measurement_basis(turk_be_t1934, projected).
narrative_ontology:measurement(turk_be_t1937, turkish_graphemic_substrate__gradual_transition_reading, base_extractiveness, 1937, 0.44).
narrative_ontology:measurement_basis(turk_be_t1937, projected).
narrative_ontology:measurement(turk_be_t1940, turkish_graphemic_substrate__gradual_transition_reading, base_extractiveness, 1940, 0.42).
narrative_ontology:measurement_basis(turk_be_t1940, projected).
narrative_ontology:measurement(turk_be_t1943, turkish_graphemic_substrate__gradual_transition_reading, base_extractiveness, 1943, 0.4).
narrative_ontology:measurement_basis(turk_be_t1943, projected).

% Suppression requirement over time
narrative_ontology:measurement(turk_su_t1928, turkish_graphemic_substrate__gradual_transition_reading, suppression_requirement, 1928, 0.3).
narrative_ontology:measurement_basis(turk_su_t1928, observed).
narrative_ontology:measurement(turk_su_t1931, turkish_graphemic_substrate__gradual_transition_reading, suppression_requirement, 1931, 0.42).
narrative_ontology:measurement_basis(turk_su_t1931, observed).
narrative_ontology:measurement(turk_su_t1934, turkish_graphemic_substrate__gradual_transition_reading, suppression_requirement, 1934, 0.55).
narrative_ontology:measurement_basis(turk_su_t1934, projected).
narrative_ontology:measurement(turk_su_t1937, turkish_graphemic_substrate__gradual_transition_reading, suppression_requirement, 1937, 0.58).
narrative_ontology:measurement_basis(turk_su_t1937, projected).
narrative_ontology:measurement(turk_su_t1940, turkish_graphemic_substrate__gradual_transition_reading, suppression_requirement, 1940, 0.52).
narrative_ontology:measurement_basis(turk_su_t1940, projected).
narrative_ontology:measurement(turk_su_t1943, turkish_graphemic_substrate__gradual_transition_reading, suppression_requirement, 1943, 0.45).
narrative_ontology:measurement_basis(turk_su_t1943, projected).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(turkish_graphemic_substrate__gradual_transition_reading, identity_coordination).
narrative_ontology:affects_constraint(turkish_graphemic_substrate__gradual_transition_reading, turkish_graphemic_substrate__ottoman_continuity_reading).
narrative_ontology:affects_constraint(turkish_graphemic_substrate__gradual_transition_reading, turkish_graphemic_substrate__secular_nationalist_reading).

% DUAL FORMULATION NOTE:
% Constraint family turkish_graphemic_substrate: three readings of one kernel, each a separate constraint with its own epsilon, beneficiaries, and victims. This reading (gradual_transition_reading) links to both siblings because the window's length is the variable both sibling readings contest: continuity wants it permanent, secular nationalism wants it zero.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(turkish_graphemic_substrate__gradual_transition_reading, institutional, 0.45).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
