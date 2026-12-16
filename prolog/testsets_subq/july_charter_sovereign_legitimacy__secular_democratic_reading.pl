% ============================================================================
% CONSTRAINT STORY: july_charter_sovereign_legitimacy__secular_democratic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_july_charter_sovereign_legitimacy__secular_democratic_reading, []).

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
    narrative_ontology:suppression_profile/2,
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
 *   constraint_id: july_charter_sovereign_legitimacy__secular_democratic_reading
 *   human_readable: July Charter Sovereign Legitimacy (Secular-Democratic Reading): secular democratic institutions and civilian supremacy over the armed forces
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   The July Charter is the political accord that followed Bangladesh's July
 *   2024 uprising and the collapse of the Hasina government. It is a
 *   contested kernel: signatories and non-signatories read the same text as
 *   (a) an Islamic-nationalist framework grounding legitimacy in religious
 *   identity, (b) a ratification of the military's permanent custodial role,
 *   or (c) a mandate for secular democratic institutions with the armed
 *   forces under civilian authority. This story is reading (c) only. Under
 *   the secular-democratic reading, the charter's sovereign-legitimacy clause
 *   entitles a civilian, elected government to command the armed forces,
 *   commits the state to equal citizenship irrespective of religion, and
 *   treats political Islam as one competitor inside the process rather than
 *   as the ground of the state. The reading is contested in practice: the
 *   interim government administers the text without an electoral mandate,
 *   Jamaat-e-Islami and other Islamist actors dispute its constitutional
 *   vision, and the officer corps retains discretionary power the charter
 *   formally removes.
 *
 * KEY AGENTS:
 *   - interim_government: agenda setter (institutional / immediate / constrained) - administers the charter and the election calendar without an electoral mandate
 *   - electoral_civilian_parties: beneficiary (organized / biographical / mobile) - the elected authority the settlement would create
 *   - student_uprising_coalitions: beneficiary (organized / immediate / mobile) - street power that drove the transition but does not control the procedure
 *   - civil_society_organizations: beneficiary (organized / biographical / mobile) - rights and reform constituency
 *   - religious_minority_communities: beneficiary (powerless / biographical / constrained) - depend on an enforceable secular guarantee
 *   - jamaat_e_islami: payer (organized / generational / constrained) - mass Islamist party whose constitutional vision this reading subordinates
 *   - military_officer_corps: payer with agenda-setting capacity (institutional / generational / constrained) - formally subordinated, de facto leverage retained
 *   - awami_league_remnants: excluded (moderate / biographical / trapped) - ousted party network outside the process
 *   - constitutional_law_scholars: observer (analytical / generational / analytical) - assess the charter's legal status
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(july_charter_sovereign_legitimacy__secular_democratic_reading, 0.55).
domain_priors:suppression_score(july_charter_sovereign_legitimacy__secular_democratic_reading, 0.4).
domain_priors:theater_ratio(july_charter_sovereign_legitimacy__secular_democratic_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__secular_democratic_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__secular_democratic_reading, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__secular_democratic_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__secular_democratic_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__secular_democratic_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(july_charter_sovereign_legitimacy__secular_democratic_reading, tangled_rope).
narrative_ontology:human_readable(july_charter_sovereign_legitimacy__secular_democratic_reading, "July Charter Sovereign Legitimacy (Secular-Democratic Reading): secular democratic institutions and civilian supremacy over the armed forces").
narrative_ontology:topic_domain(july_charter_sovereign_legitimacy__secular_democratic_reading, "political/constitutional").

domain_priors:requires_active_enforcement(july_charter_sovereign_legitimacy__secular_democratic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(july_charter_sovereign_legitimacy__secular_democratic_reading, '1683ef53-b67c-42c4-9320-c0c298fe0ec0').
narrative_ontology:cs_kernel_codification('1683ef53-b67c-42c4-9320-c0c298fe0ec0', fixed_text).
narrative_ontology:cs_authority_grounding('1683ef53-b67c-42c4-9320-c0c298fe0ec0', distributed).
narrative_ontology:cs_reading_relation('1683ef53-b67c-42c4-9320-c0c298fe0ec0', july_charter_sovereign_legitimacy__guided_nationalism_reading, coexists_with).
narrative_ontology:cs_reading_relation('1683ef53-b67c-42c4-9320-c0c298fe0ec0', july_charter_sovereign_legitimacy__military_custodian_reading, forecloses).
narrative_ontology:cs_axiom('1683ef53-b67c-42c4-9320-c0c298fe0ec0', foundational, sovereignty_resides_in_the_people).
narrative_ontology:cs_axiom_status(sovereignty_resides_in_the_people, holdable).
narrative_ontology:cs_axiom_grounding('1683ef53-b67c-42c4-9320-c0c298fe0ec0', sovereignty_resides_in_the_people, deontological).
narrative_ontology:cs_axiom('1683ef53-b67c-42c4-9320-c0c298fe0ec0', foundational, equal_citizenship_irrespective_of_religion).
narrative_ontology:cs_axiom_status(equal_citizenship_irrespective_of_religion, holdable).
narrative_ontology:cs_axiom_grounding('1683ef53-b67c-42c4-9320-c0c298fe0ec0', equal_citizenship_irrespective_of_religion, deontological).
narrative_ontology:cs_axiom('1683ef53-b67c-42c4-9320-c0c298fe0ec0', secondary, military_subject_to_elected_civilian_authority).
narrative_ontology:cs_axiom_status(military_subject_to_elected_civilian_authority, holdable).
narrative_ontology:cs_axiom_grounding('1683ef53-b67c-42c4-9320-c0c298fe0ec0', military_subject_to_elected_civilian_authority, conventional).
narrative_ontology:cs_reference_frame('1683ef53-b67c-42c4-9320-c0c298fe0ec0', popular_sovereignty_constitutional_order).
narrative_ontology:cs_drift_state('1683ef53-b67c-42c4-9320-c0c298fe0ec0', post_charter_contested_implementation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('1683ef53-b67c-42c4-9320-c0c298fe0ec0', '').
narrative_ontology:cs_kernel_id(july_charter_sovereign_legitimacy__secular_democratic_reading, july_charter_sovereign_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(july_charter_sovereign_legitimacy__secular_democratic_reading, electoral_civilian_parties).
narrative_ontology:constraint_beneficiary(july_charter_sovereign_legitimacy__secular_democratic_reading, student_uprising_coalitions).
narrative_ontology:constraint_beneficiary(july_charter_sovereign_legitimacy__secular_democratic_reading, civil_society_organizations).
narrative_ontology:constraint_beneficiary(july_charter_sovereign_legitimacy__secular_democratic_reading, religious_minority_communities).
narrative_ontology:constraint_victim(july_charter_sovereign_legitimacy__secular_democratic_reading, jamaat_e_islami).
narrative_ontology:constraint_victim(july_charter_sovereign_legitimacy__secular_democratic_reading, military_officer_corps).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the July Charter: drafts implementing ordinances, convenes the signatory parties, sets and re-sets the election calendar, and speaks for the state abroad. Its authority comes from the uprising's mandate rather than from any election, so it must borrow compliance from the armed forces it formally commands and from parties it cannot coerce. It collects agenda-setting power from the settlement while carrying the risk that the settlement fails before it hands over.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__secular_democratic_reading, interim_government, agenda_setter,
    institutional, immediate, constrained, national).

% Led the 2024 uprising that removed the previous government and pressed for the charter's democratic content. They hold street power and moral standing but few state offices, and the charter turns their mobilization into a procedure they do not control. Their exit is open (organize, protest, contest elections), but their influence depends on the settlement surviving.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__secular_democratic_reading, student_uprising_coalitions, beneficiary,
    organized, immediate, mobile, national).

% Compete for the elected authority the charter would create. They collect a legitimacy framework that favors electoral competition and international recognition, and they accept limits on how power may be won. Their options are wide while the transition holds; if it collapses, they must bargain with whoever commands force.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__secular_democratic_reading, electoral_civilian_parties, beneficiary,
    organized, biographical, mobile, national).

% Rights groups, media, lawyers, and professional associations that pushed for the charter's civil-liberties content. They collect legal protections and a reform agenda in principle, while their practical protection depends on implementation they do not control. They can operate internationally but are rooted in domestic politics.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__secular_democratic_reading, civil_society_organizations, beneficiary,
    organized, biographical, mobile, national).

% Hindus, Ahmadiyya, Christians, Buddhists, and other minorities who would gain from an enforceable guarantee of equal citizenship. They suffered communal attacks after the uprising and have little political weight to compel enforcement. Their exit is limited: emigration is possible for some, but most have nowhere else to go.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__secular_democratic_reading, religious_minority_communities, beneficiary,
    powerless, biographical, constrained, national).

% A mass Islamist party whose constitutional vision rests on Islamic identity. It participates in the process and can contest elections, but this reading subordinates its claim to define the state's legitimacy; its cadres have faced tribunals and street hostility. Its options are narrow: contest within a system whose premise it rejects, or mobilize outside it at the risk of suppression.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__secular_democratic_reading, jamaat_e_islami, payer,
    organized, generational, constrained, national).

% The armed forces that oversaw the transition and remain the ultimate guarantor of public order. The charter subordinates them to civilian authority and so removes formal autonomy; in practice they retain leverage over security policy and the timing of the transition. They bear the constraint's costs while their capacity to defect remains the settlement's central risk.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__secular_democratic_reading, military_officer_corps, payer,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(july_charter_sovereign_legitimacy__secular_democratic_reading, military_officer_corps, agenda_setter).

% Supporters, officials, and former legislators of the ousted party, many facing prosecution or in exile. They are outside the charter process and would contest it as victor's justice. Their power is broken and their exit is blocked by charges, possible bans, and hostile public opinion.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__secular_democratic_reading, awami_league_remnants, excluded,
    moderate, biographical, trapped, national).

% Legal academics and practitioners who assess whether the charter is a political declaration or a binding constitutional instrument, how it interacts with the existing constitution, and what an amendment would require. They advise and testify without collecting or paying in the settlement.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__secular_democratic_reading, constitutional_law_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(july_charter_sovereign_legitimacy__secular_democratic_reading, diffuse).
narrative_ontology:fixing_cost_class(july_charter_sovereign_legitimacy__secular_democratic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared, signable procedure for transferring power from a collapsed autocracy to elected civilian government, settling who legitimately commands the armed forces, and giving parties with incompatible visions a common path (elections, reform commissions, a constituent process) instead of a winner-take-all rupture.
% TRANSFER_FUNCTION: Moves legitimacy and command authority: from the ousted regime's remnants and from the armed forces' discretionary power toward elected civilian institutions. It also shifts the burden of accepting a secular-democratic framework onto Islamist actors, who must participate in a system whose constitutional vision excludes theirs, and onto the officer corps, whose formal autonomy the charter removes.
% ABSENT_VOICES: Awami League constituencies, excluded from the process and facing prosecution; conservative rural constituencies, represented only indirectly through Jamaat's leadership; and the armed forces' own institutional voice, present only behind the scenes. The first would argue victor's justice, the second that a secular reading overrides a religious majority, the third that premature subordination risks instability.
% DISAPPEARANCE_RATIONALE: If the settlement vanished overnight, the transition would lose its agreed procedure: the election calendar and reform commissions would collapse, parties would return to street mobilization, and the armed forces would resume open agenda-setting. Islamist and secular blocs would renegotiate from raw power positions rather than from a signed text.
% FOUNDING_PROBLEM: The July 2024 uprising destroyed the Hasina government and left a legitimacy vacuum: no elected authority, an armed forces that had overseen the transition, parties with incompatible constitutional visions, and a public demanding reform and accountability.
% FOUNDING_PROBLEM_CORROBORATION: The interim government attests that the charter solves the transition problem. Jamaat-e-Islami and other Islamist actors attest that the problem has shifted from ending autocracy to preventing a secular minority from overriding a religious majority. The officer corps attests that stability remains at risk. Constitutional scholars, election analysts, and international observers outside the benefiting set document the unresolved election timeline and the gap between the charter's civilian-supremacy text and the armed forces' continued discretionary role.
narrative_ontology:disappearance_verdict(july_charter_sovereign_legitimacy__secular_democratic_reading, world_rearranges).
narrative_ontology:founding_problem_status(july_charter_sovereign_legitimacy__secular_democratic_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(july_charter_sovereign_legitimacy__secular_democratic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(july_charter_sovereign_legitimacy__secular_democratic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(july_charter_sovereign_legitimacy__secular_democratic_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(july_charter_sovereign_legitimacy__secular_democratic_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(july_charter_sovereign_legitimacy__secular_democratic_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(july_charter_sovereign_legitimacy__secular_democratic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope and the metrics are descriptive judgments authored independently of that claim. The settlement genuinely coordinates: it is the only agreed procedure for the transition. It also genuinely allocates burdens: Islamist actors lose constitutional standing, the officer corps loses formal autonomy, and enforcement is active rather than optional. Extractiveness is 0.55 because real costs fall on identifiable seats, though they are shared and negotiated rather than total. Suppression is 0.40 because political competition continues and Jamaat can organize, while tribunals, policing, and the exclusion of the ousted party supply the coercive component. Theater is 0.45 because the charter's principles are grandly declared while civilian supremacy and the secular guarantee remain partly declaratory. Accessibility collapse is 0.45 because alternatives (military rule, an Islamic republic, restoration) remain available. Resistance is 0.60 because Islamist constituencies, the officer corps, and the ousted party's remnants all push back. The measurement grid is shared across both tracked metrics at seven points spaced four months apart, from the July 2024 rupture (t=0) to the mid-2026 assessment (t=24); all points are observed rather than projected.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence follows the structural asymmetry. From the agenda-setter's seat the charter is coordination: a text that prevents a second rupture. From Jamaat's seat the same text is exclusion wearing the form of procedure, since it is asked to legitimize a framework that denies its constitutional premise. From the officer corps' seat it is a legitimacy constraint that removes formal autonomy while leaving practical leverage. From the minorities' seat it is a promise they cannot compel. The engine computes these differences from role, power, and exit; the prose does not classify them.
 *
 * DIRECTIONALITY LOGIC:
 *   The beneficiary declarations place civilian parties, the student coalitions, civil-society organizations, and religious minorities near the subsidized end: the settlement gives them legitimacy, protections, and a procedure they could not have obtained by force alone. Minorities sit nearer the middle because their benefit is contingent and their exit constrained. The victim declarations place Jamaat-e-Islami and the officer corps near the target end: both are constrained rather than mobile, and both bear costs imposed through the same structure that coordinates everyone else. The interim government is declared neither beneficiary nor victim; it administers the settlement, gains agenda-setting power from it, and cannot exit it, so its position is intermediate and depends on how much authority it actually exercises.
 *
 * MANDATROPHY ANALYSIS:
 *   The charter's mandate came from the uprising: end the autocracy, restore legitimacy, reform institutions. Parts of that mandate are live (elections, accountability), parts may already have outlived their function (the unelected interim arrangement), and the secular-democratic content may be aspirational while the state-religion question remains unsettled. Because this reading is one pole of a live contest, the analysis cannot declare the mandate resolved: the omega variables track the open questions (substantive versus declaratory civilian supremacy, the religion clauses, exclusion versus constrained inclusion of Islamists) instead of settling them. If the election is held and civilian command is exercised, the mandate is live; if the armed forces arbitrate the transition's end, the settlement keeps its form while its function atrophies.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    civilian_supremacy_substance,
    'Is the charter''s civilian supremacy over the armed forces substantive or declaratory?',
    'Track military appointments, budget authority, and crisis decision-making across the first elected government''s term; observe whether civilian direction is obeyed against the officer corps'' preference.',
    'If declaratory, the armed forces are not a real target but a co-signatory retaining autonomy, and the victim set is narrower than this reading asserts; if substantive, the declared burden on the officer corps is real.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(civilian_supremacy_substance, empirical, 'Substantive versus declaratory civilian control of the armed forces.').

omega_variable(
    state_religion_settlement,
    'Does the charter''s text commit to secularism or retain Islam as the state religion, and does the secular-democratic reading therefore describe the text or a minority interpretation of it?',
    'Authoritative textual analysis of the charter''s religion clauses plus implementing statutes and any amendment process.',
    'If the text retains a religious-identity clause, the secular reading is one pole of the contest rather than the charter''s own meaning, and the guided-nationalism reading coexists rather than being displaced.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(state_religion_settlement, empirical, 'Whether the charter''s religion clauses support the secular reading.').

omega_variable(
    jamaat_inclusion_boundary,
    'Are political Islam actors excluded from the settlement or merely constrained within it?',
    'Observe whether Jamaat-e-Islami contests and is seated in the elections and the constituent process, or is barred by judicial or political action.',
    'Exclusion would push the constraint toward a pure-appropriation profile for that seat; participation keeps it a bargaining relationship with a constrained partner.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(jamaat_inclusion_boundary, empirical, 'Exclusion versus constrained inclusion of political Islam actors.').

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of kernel july_charter_sovereign_legitimacy: where is the disagreement between the secular-democratic reading and its siblings located?',
    'Compare the readings'' foundational axioms: sovereignty_resides_in_the_people and equal_citizenship_irrespective_of_religion (this reading) against religious-identity grounding (guided nationalism) and permanent guardianship (military custodian).',
    'If the disagreement is located at the legitimacy ground rather than at the charter''s text, the readings are competing constitutional commitments rather than competing factual claims, and no textual discovery resolves them.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame omega locating the kernel disagreement.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(july_charter_sovereign_legitimacy__secular_democratic_reading, 0, 24).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(july_tr_t0, july_charter_sovereign_legitimacy__secular_democratic_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(july_tr_t4, july_charter_sovereign_legitimacy__secular_democratic_reading, theater_ratio, 4, 0.24).
narrative_ontology:measurement(july_tr_t8, july_charter_sovereign_legitimacy__secular_democratic_reading, theater_ratio, 8, 0.28).
narrative_ontology:measurement(july_tr_t12, july_charter_sovereign_legitimacy__secular_democratic_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(july_tr_t16, july_charter_sovereign_legitimacy__secular_democratic_reading, theater_ratio, 16, 0.35).
narrative_ontology:measurement(july_tr_t20, july_charter_sovereign_legitimacy__secular_democratic_reading, theater_ratio, 20, 0.4).
narrative_ontology:measurement(july_tr_t24, july_charter_sovereign_legitimacy__secular_democratic_reading, theater_ratio, 24, 0.45).

% Extraction over time
narrative_ontology:measurement(july_be_t0, july_charter_sovereign_legitimacy__secular_democratic_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(july_be_t4, july_charter_sovereign_legitimacy__secular_democratic_reading, base_extractiveness, 4, 0.36).
narrative_ontology:measurement(july_be_t8, july_charter_sovereign_legitimacy__secular_democratic_reading, base_extractiveness, 8, 0.42).
narrative_ontology:measurement(july_be_t12, july_charter_sovereign_legitimacy__secular_democratic_reading, base_extractiveness, 12, 0.46).
narrative_ontology:measurement(july_be_t16, july_charter_sovereign_legitimacy__secular_democratic_reading, base_extractiveness, 16, 0.49).
narrative_ontology:measurement(july_be_t20, july_charter_sovereign_legitimacy__secular_democratic_reading, base_extractiveness, 20, 0.52).
narrative_ontology:measurement(july_be_t24, july_charter_sovereign_legitimacy__secular_democratic_reading, base_extractiveness, 24, 0.55).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(july_charter_sovereign_legitimacy__secular_democratic_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(july_charter_sovereign_legitimacy__secular_democratic_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(july_charter_sovereign_legitimacy__secular_democratic_reading, july_charter_sovereign_legitimacy__guided_nationalism_reading).
narrative_ontology:affects_constraint(july_charter_sovereign_legitimacy__secular_democratic_reading, july_charter_sovereign_legitimacy__military_custodian_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition per the epsilon-invariance principle: July Charter sovereign legitimacy is a label covering three structurally distinct claims. This story authors the secular-democratic reading; the guided-nationalism and military-custodian readings are separate stories with their own extractiveness, stakeholders, and classifications, linked here as network neighbors. Do not merge them: the readings differ in beneficiary and victim structure, not in measurement.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
