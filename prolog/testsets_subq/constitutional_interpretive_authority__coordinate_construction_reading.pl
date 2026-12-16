% ============================================================================
% CONSTRAINT STORY: constitutional_interpretive_authority__coordinate_construction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_interpretive_authority__coordinate_construction_reading, []).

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
 *   constraint_id: constitutional_interpretive_authority__coordinate_construction_reading
 *   human_readable: Dispersed Constitutional Interpretive Authority (Coordinate Construction)
 *   domain: legal/political
 *
 * SUMMARY:
 *   A constitutional order with coequal branches must allocate authority to
 *   say what the constitution means. This story is the
 *   coordinate-construction reading of that allocation: no single branch
 *   possesses final interpretive authority, and constitutional meaning is
 *   constructed through inter-branch dialogue and political contestation. The
 *   standing arrangement under contest is the existing allocation of
 *   interpretive authority; assessed by this reading's own lights it is
 *   neither pure coordination nor pure extraction. It solves a real regress
 *   problem and preserves a correction path short of amendment, while
 *   transferring the costs of interpretive instability onto claimants who
 *   cannot participate in the contestation. The claimed type is tangled rope
 *   and the authored metrics describe substantially extractive, actively
 *   enforced operation with a substantial and rising theatrical component;
 *   claim and metrics are independent authored facts, and the engine computes
 *   seat-level classifications from the declared structure.
 *
 * KEY AGENTS:
 *   - national_legislature: agenda setter and beneficiary (institutional/constrained) - sets statutory meaning and controls jurisdiction, budget, and composition
 *   - political_executive: agenda setter and beneficiary (institutional/constrained) - controls enforcement and appointments, commands the coercive apparatus
 *   - apex_courts: agenda setter (institutional/constrained) - adjudicates constitutional claims, holds one claim among several to the last word
 *   - organized_political_coalitions: beneficiary (organized/mobile) - convert contestation into policy advantage across whichever branch they control
 *   - minority_rights_claimants: payer (powerless/constrained) - protections provisional in proportion to political voice
 *   - ordinary_litigants: payer (moderate/constrained) - bear the cost of uncertain rights and forum-dependent outcomes
 *   - disenfranchised_non_citizens: excluded (powerless/trapped) - no vote, limited standing, exposed to whatever interpretation settles
 *   - constitutional_scholars: analytical observer (analytical/analytical) - supply the terms in which the contestation is understood
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_interpretive_authority__coordinate_construction_reading, 0.52).
domain_priors:suppression_score(constitutional_interpretive_authority__coordinate_construction_reading, 0.45).
domain_priors:theater_ratio(constitutional_interpretive_authority__coordinate_construction_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_interpretive_authority__coordinate_construction_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(constitutional_interpretive_authority__coordinate_construction_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(constitutional_interpretive_authority__coordinate_construction_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_interpretive_authority__coordinate_construction_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(constitutional_interpretive_authority__coordinate_construction_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_interpretive_authority__coordinate_construction_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_interpretive_authority__coordinate_construction_reading, "Dispersed Constitutional Interpretive Authority (Coordinate Construction)").
narrative_ontology:topic_domain(constitutional_interpretive_authority__coordinate_construction_reading, "legal/political").

domain_priors:requires_active_enforcement(constitutional_interpretive_authority__coordinate_construction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_interpretive_authority__coordinate_construction_reading, '0b9b79ca-4d2f-4581-87ef-c708707f8739').
narrative_ontology:cs_kernel_codification('0b9b79ca-4d2f-4581-87ef-c708707f8739', fixed_text).
narrative_ontology:cs_authority_grounding('0b9b79ca-4d2f-4581-87ef-c708707f8739', distributed).
narrative_ontology:cs_reading_relation('0b9b79ca-4d2f-4581-87ef-c708707f8739', constitutional_interpretive_authority__judicial_supremacy_reading, forecloses).
narrative_ontology:cs_reading_relation('0b9b79ca-4d2f-4581-87ef-c708707f8739', constitutional_interpretive_authority__parliamentary_supremacy_reading, coexists_with).
narrative_ontology:cs_axiom('0b9b79ca-4d2f-4581-87ef-c708707f8739', foundational, no_single_branch_possesses_final_interpretive_authority).
narrative_ontology:cs_axiom_status(no_single_branch_possesses_final_interpretive_authority, holdable).
narrative_ontology:cs_axiom_grounding('0b9b79ca-4d2f-4581-87ef-c708707f8739', no_single_branch_possesses_final_interpretive_authority, conventional).
narrative_ontology:cs_axiom('0b9b79ca-4d2f-4581-87ef-c708707f8739', secondary, interpretive_instability_is_preferable_to_entrenched_error).
narrative_ontology:cs_axiom_status(interpretive_instability_is_preferable_to_entrenched_error, holdable).
narrative_ontology:cs_axiom_grounding('0b9b79ca-4d2f-4581-87ef-c708707f8739', interpretive_instability_is_preferable_to_entrenched_error, instrumental).
narrative_ontology:cs_reference_frame('0b9b79ca-4d2f-4581-87ef-c708707f8739', inter_branch_departmental_equilibrium).
narrative_ontology:cs_drift_state('0b9b79ca-4d2f-4581-87ef-c708707f8739', contemporary_judicial_supremacy_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('0b9b79ca-4d2f-4581-87ef-c708707f8739', '').
narrative_ontology:cs_kernel_id(constitutional_interpretive_authority__coordinate_construction_reading, constitutional_interpretive_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__coordinate_construction_reading, organized_political_coalitions).
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__coordinate_construction_reading, national_legislature).
narrative_ontology:constraint_beneficiary(constitutional_interpretive_authority__coordinate_construction_reading, political_executive).
narrative_ontology:constraint_victim(constitutional_interpretive_authority__coordinate_construction_reading, minority_rights_claimants).
narrative_ontology:constraint_victim(constitutional_interpretive_authority__coordinate_construction_reading, ordinary_litigants).
narrative_ontology:constraint_vindicates(constitutional_interpretive_authority__coordinate_construction_reading, departmentalist_constitutionalism).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Writes the statutes that courts construe and controls the courts' jurisdiction, budget, and composition. It treats its own constitutional judgments as authoritative within its sphere and can answer a judicial interpretation by amending the statute, restricting jurisdiction, or beginning a constitutional amendment. Its members answer to electorates, so its interpretive positions track coalition politics.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__coordinate_construction_reading, national_legislature, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_interpretive_authority__coordinate_construction_reading, national_legislature, beneficiary).

% Enforces or declines to enforce statutes and judgments, sets prosecution policy, appoints judges, and speaks to constitutional meaning through vetoes, signing statements, and enforcement discretion. Because it commands the coercive apparatus, its choices determine whether a judicial or legislative interpretation is actually applied. It cannot leave the contestation it administers.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__coordinate_construction_reading, political_executive, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_interpretive_authority__coordinate_construction_reading, political_executive, beneficiary).

% Adjudicate constitutional claims and issue interpretations that the other branches may accept, ignore, or contest. In ordinary cases their rulings are obeyed as a matter of course; on contested questions they hold one claim among several to the last word. They bear reversal costs when the political branches respond, and they set the agenda for most constitutional questions because claimants bring disputes to them first.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__coordinate_construction_reading, apex_courts, agenda_setter,
    institutional, generational, constrained, national).

% Organize around parties and movements and convert interpretive contestation into policy advantage: they win through elections, appointments, and amendment campaigns what they could not win in court, and the reverse. A dispersed authority structure is worth more to them than a settled hierarchy would be, because they can use whichever branch they currently control. They carry little of the uncertainty cost, since they have the resources to keep contesting.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__coordinate_construction_reading, organized_political_coalitions, beneficiary,
    organized, biographical, mobile, national).

% Bring constitutional claims that courts may vindicate and political branches may then reverse or refuse to enforce. Their protections are provisional in proportion to their lack of political voice: a favorable interpretation can be answered by jurisdiction limits, non-enforcement, or a new appointment cycle. They cannot exit the arrangement, since the alternative forums are the same branches, and a reversal lands within a single lifetime.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__coordinate_construction_reading, minority_rights_claimants, payer,
    powerless, biographical, constrained, national).

% Use the interpretive system for ordinary disputes and bear its instability: repeated litigation, uncertain rights, forum-dependent outcomes, and the expense of anticipating which branch's interpretation will hold. They have moderate resources and constrained exit, cannot opt out of the constitutional order, and cannot usually participate in the political contestation that settles its meaning.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__coordinate_construction_reading, ordinary_litigants, payer,
    moderate, biographical, constrained, national).

% Have no vote, limited access to courts, and are exposed to whatever interpretation the political branches settle on. They would have the strongest objection to provisional protections, but they hold no seat in the contestation that produces the settlement: no coalition represents them, and the courts' countermajoritarian role is precisely what the coordinate reading denies as final. Citizenship and standing rules keep them out rather than an explicit exclusion.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__coordinate_construction_reading, disenfranchised_non_citizens, excluded,
    powerless, biographical, trapped, national).

% Reconstruct the history and theory of the settlement, arguing whether coordinate practice or judicial supremacy describes the order. They decide nothing, but they supply the terms in which the branches and coalitions understand their own contestation, and their readings shift with the political settlement they describe.
narrative_ontology:constraint_stakeholder(constitutional_interpretive_authority__coordinate_construction_reading, constitutional_scholars, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_interpretive_authority__coordinate_construction_reading, organized_political_coalitions).
narrative_ontology:fixing_cost_class(constitutional_interpretive_authority__coordinate_construction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Answers the regress question that arises whenever coequal branches disagree about constitutional meaning: with no single authoritative interpreter, each branch must decide boundary disputes itself, and the arrangement supplies a shared practice of mutual deference, reciprocal contestation, and eventual political settlement that lets the system continue without either a Hobbesian resolution by force or an unrevisable interpreter. It also preserves a correction path for constitutional error that does not require amendment.
% TRANSFER_FUNCTION: Moves interpretive authority, and the policy consequences riding on it, from whichever seat loses a contestation to whichever wins it, and moves the costs of that instability onto claimants who depend on constitutional protection but cannot participate in the contestation. It also moves constitutional meaning toward the electoral coalitions that staff the branches.
% ABSENT_VOICES: Non-citizens, disenfranchised populations, defendants without counsel, and future generations would object that a coordinate order makes their protections provisional and revisable by whoever wins the next election. They are absent because the settlement is negotiated among branches and the coalitions that staff them; they hold no seat in the contestation and no durable litigation advantage that survives it.
% DISAPPEARANCE_RATIONALE: If a single branch were vested with final interpretive authority overnight, the other branches' interpretive practices would lose their point: jurisdiction-limiting bills, non-enforcement strategies, appointment politics, and amendment campaigns organized around contested meaning would reorganize around the single forum. Litigants would redirect every claim there, and coalitions that now invest across branches would invest in one.
% FOUNDING_PROBLEM: Cooqual branches holding a common commission must resolve boundary disputes without a superior, and an entrenched interpreter risks entrenching its own error with no correction path short of amendment or rebellion. The arrangement exists to keep constitutional meaning contestable and correctable without conceding a final judge.
% FOUNDING_PROBLEM_CORROBORATION: The courts attest that the problem is solved by judicial supremacy and that finality is already theirs; the political branches attest it is still live by acting on independent constitutional interpretations (jurisdiction bills, non-enforcement, amendment campaigns). Outside the benefiting parties, constitutional historians and comparative practice corroborate the contested status: the legislative model in the United Kingdom, the override provision in Canada, and the historical record of political settlements of constitutional meaning (after Dred Scott, after the New Deal) show that no settlement has held permanently.
narrative_ontology:disappearance_verdict(constitutional_interpretive_authority__coordinate_construction_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_interpretive_authority__coordinate_construction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_interpretive_authority__coordinate_construction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_interpretive_authority__coordinate_construction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_interpretive_authority__coordinate_construction_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_interpretive_authority__coordinate_construction_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_interpretive_authority__coordinate_construction_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_interpretive_authority__coordinate_construction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness at the end of the interval (0.52) reflects the concentrated cost of interpretive instability on claimants rather than a commission-like transfer: what the arrangement moves is authority to whoever can contest it, which is worth most to those with political resources. Suppression (0.45) is moderate: persistence depends on each branch's continued ability to enforce its own interpretation (contempt, injunctions, standing rules, enforcement discretion), which is real coercion but is not aimed at a single target class. Theater (0.42) is substantial and rising: much inter-branch dialogue is performative (hearings, statements, threatened jurisdiction bills that never pass) while actual settlement runs through appointments and elections. Accessibility collapse (0.40) is moderate because alternatives remain plainly available and advocated - a single final interpreter in either the courts or the legislature - and resistance (0.55) is high because each seat resists the others' finality claims. The claimed type is tangled rope: genuine coordination (regress resolution, error correction without amendment) and asymmetric extraction (instability costs onto the politically voiceless) are carried by the same structure, and the structure requires active enforcement to hold. The measurement series runs on one shared grid (0, 6, 12, 18, 24, 30); the dip in extractiveness at t=18 models a period of political-branch assertion whose gains were later reversed, and the t=30 values are the base properties.
 *
 * PERSPECTIVAL GAP:
 *   From the branches' seats the arrangement is a working constitutional practice: each interprets within its sphere, disagreements are resolved by reciprocal action, and no one's errors are permanent. From the claimants' seats the same structure is a lottery whose odds track political power: a right won in court can be legislated, defunded, or simply not enforced away, and the uncertainty is borne by people who cannot participate in the settlement. The engine computes this divergence from the declared beneficiary/victim structure and exit options; the authored claim does not adjudicate between the seats.
 *
 * DIRECTIONALITY LOGIC:
 *   organized_political_coalitions is a declared beneficiary with mobile exit - it can shift between electoral, judicial, and amendment channels - and it collects the flexibility the arrangement produces, so its derived d sits near the beneficiary end. The legislature and the executive are beneficiaries of the same flexibility while also administering it, which is why they appear in beneficiaries[] and are seated as agenda_setters: they collect without bearing the instability costs. minority_rights_claimants and ordinary_litigants are declared victims with constrained exit, so their d sits near the full-target end, with the powerless claimants nearer still than the moderate litigants because their exit is not merely constrained but politically unavailable. apex_courts is deliberately in neither array: it is a beneficiary of ordinary deference and a target of contestation in roughly equal measure, so a near-symmetric derived d is the honest description and no override is warranted - an override keyed to the institutional power atom would blur the three branches together, which is exactly the distinction the story turns on.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two misreadings. A pure coordination reading would erase the victim set: it would treat dispersed authority as costless pluralism and miss that the flexibility is worth systematically more to organized coalitions than to unorganized claimants. A pure extraction reading would erase the coordination function: it would treat the arrangement as cover for political capture and miss that the regress problem is real and that the arrangement supplies an error-correction path a single entrenched interpreter would not. Tangled rope keeps both - the coordination is genuine and the extraction is asymmetric through the same structure. The atrophied-function question is separate and empirical, recorded in the de_facto_finality omega: if political contestation no longer actually changes constitutional meaning, the coordination function has withered and what remains is theatrical maintenance of a pluralist self-image. The measurements show a rising theater ratio but not collapse of function, so that reading is not established at the end of the interval.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the kernel constitutional_interpretive_authority; where is the disagreement with its siblings located, and what would a sibling reading change structurally?',
    'Generate the sibling readings as separate stories and diff their structural elements: which seat is assigned finality, the beneficiary and victim sets, the branches'' exit options, and the extraction profile.',
    'If the siblings differ only in which branch is named final, the kernel is one constraint with a parameter. If they differ in victim sets and extraction profiles, they are distinct constraints with distinct epsilon values, and this reading''s delta - dispersed authority, higher tolerance for interpretive instability - is the measured difference.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Records that this story is the coordinate_construction_reading of the constitutional_interpretive_authority kernel, with judicial_supremacy_reading and parliamentary_supremacy_reading as siblings.').

omega_variable(
    de_facto_finality,
    'Is interpretive authority actually coordinate in operation, or does the coordinate description mask de facto judicial or executive supremacy?',
    'Count instances where political-branch contestation actually changed constitutional meaning without amendment (jurisdiction statutes, appointment cycles, non-enforcement, amendment campaigns) against instances where judicial interpretations held despite sustained political opposition.',
    'If de facto supremacy holds, the coordination function is largely theatrical and the theater ratio should approach atrophied-function territory; if contestation is effective, the coordinate reading describes the operating structure and the tangled rope classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(de_facto_finality, empirical, 'Whether dispersed interpretive authority is the operating structure or a normative description of a hierarchical one.').

omega_variable(
    instability_cost_incidence,
    'Are the costs of interpretive instability concentrated on politically weak claimants or diffused across the population?',
    'Compare outcomes for claimants with and without political mobilization capacity across interpretive reversals: do reversals fall systematically on those without electoral or financial voice?',
    'If concentrated, the asymmetric half of the classification is confirmed and the victim set is the politically voiceless; if diffuse, the constraint moves toward pure coordination and the extraction score should fall.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(instability_cost_incidence, empirical, 'Whether the price of interpretive instability is borne by those who cannot participate in the contestation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_interpretive_authority__coordinate_construction_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_interpretive_authority__coordinate_construction_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(cons_tr_t6, constitutional_interpretive_authority__coordinate_construction_reading, theater_ratio, 6, 0.26).
narrative_ontology:measurement(cons_tr_t12, constitutional_interpretive_authority__coordinate_construction_reading, theater_ratio, 12, 0.31).
narrative_ontology:measurement(cons_tr_t18, constitutional_interpretive_authority__coordinate_construction_reading, theater_ratio, 18, 0.34).
narrative_ontology:measurement(cons_tr_t24, constitutional_interpretive_authority__coordinate_construction_reading, theater_ratio, 24, 0.38).
narrative_ontology:measurement(cons_tr_t30, constitutional_interpretive_authority__coordinate_construction_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_interpretive_authority__coordinate_construction_reading, base_extractiveness, 0, 0.38).
narrative_ontology:measurement(cons_be_t6, constitutional_interpretive_authority__coordinate_construction_reading, base_extractiveness, 6, 0.42).
narrative_ontology:measurement(cons_be_t12, constitutional_interpretive_authority__coordinate_construction_reading, base_extractiveness, 12, 0.46).
narrative_ontology:measurement(cons_be_t18, constitutional_interpretive_authority__coordinate_construction_reading, base_extractiveness, 18, 0.44).
narrative_ontology:measurement(cons_be_t24, constitutional_interpretive_authority__coordinate_construction_reading, base_extractiveness, 24, 0.49).
narrative_ontology:measurement(cons_be_t30, constitutional_interpretive_authority__coordinate_construction_reading, base_extractiveness, 30, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_interpretive_authority__coordinate_construction_reading, suppression_requirement, 0, 0.36).
narrative_ontology:measurement(cons_su_t6, constitutional_interpretive_authority__coordinate_construction_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(cons_su_t12, constitutional_interpretive_authority__coordinate_construction_reading, suppression_requirement, 12, 0.4).
narrative_ontology:measurement(cons_su_t18, constitutional_interpretive_authority__coordinate_construction_reading, suppression_requirement, 18, 0.42).
narrative_ontology:measurement(cons_su_t24, constitutional_interpretive_authority__coordinate_construction_reading, suppression_requirement, 24, 0.44).
narrative_ontology:measurement(cons_su_t30, constitutional_interpretive_authority__coordinate_construction_reading, suppression_requirement, 30, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_interpretive_authority__coordinate_construction_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_interpretive_authority__coordinate_construction_reading, constitutional_interpretive_authority__judicial_supremacy_reading).
narrative_ontology:affects_constraint(constitutional_interpretive_authority__coordinate_construction_reading, constitutional_interpretive_authority__parliamentary_supremacy_reading).

% DUAL FORMULATION NOTE:
% One kernel, three readings, three constraints. constitutional_interpretive_authority decomposes into this coordinate_construction_reading (authority dispersed, no branch final) and its siblings judicial_supremacy_reading (final authority in courts) and parliamentary_supremacy_reading (final authority in the legislature). They share a referent - the standing allocation of interpretive authority - but differ in beneficiary/victim structure and extraction profile: the judicial reading concentrates authority in a countermajoritarian seat and its extraction falls on political majorities; the parliamentary reading concentrates it in the electoral majority and its extraction falls on countermajoritarian claimants; this reading disperses it and its extraction falls on claimants who cannot participate in contestation at all. Because the epsilon values differ by a wide margin, they are separate stories, not one story with a parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
