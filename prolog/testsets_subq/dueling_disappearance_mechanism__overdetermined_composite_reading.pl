% ============================================================================
% CONSTRAINT STORY: dueling_disappearance_mechanism__overdetermined_composite_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_dueling_disappearance_mechanism__overdetermined_composite_reading, []).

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
 *   constraint_id: dueling_disappearance_mechanism__overdetermined_composite_reading
 *   human_readable: Aristocratic Honor-Duel Enforcement Complex
 *   domain: historical_sociology/cultural_anthropology/legal_history
 *
 * SUMMARY:
 *   From the sixteenth century into the twentieth, the code duello governed
 *   elite dispute in Europe and the Americas. An insulted gentleman had to
 *   demand satisfaction or lose standing; the challenged had to stand or be
 *   ruined; seconds, surgeons, and courts of honor administered the ritual;
 *   legislatures prohibited the practice while juries acquitted; and
 *   officers' honor courts enforced it precisely where civil courts had
 *   receded. This constraint models that honor-enforcement complex as the
 *   standing arrangement. Its decline is read here as overdetermined: legal
 *   prohibition, institutional modernization, cultural displacement, and the
 *   trauma of mass war were each independently sufficient to end it, and none
 *   was necessary. The seats below are the agents through which those
 *   mechanisms ran. The interval 0-150 spans roughly 1750-1900, the period in
 *   which the Anglophone practice collapsed and the French and German officer
 *   systems began their long rear-guard.
 *
 * KEY AGENTS:
 *   - - honor_tribunals: Administers the code ([organized]/[constrained]) - rules on challenges, terms, and refusals
 *   - - state_magistracy: Sets and unsets the law ([institutional]/[arbitrage]) - tolerates, then prosecutes
 *   - - aristocratic_honor_elite: Primary beneficiary ([powerful]/[mobile]) - gathers deference and office from the code
 *   - - military_command_structure: Beneficiary ([organized]/[constrained]) - gains discipline and caste cohesion
 *   - - duelists_killed_or_maimed: Primary target ([moderate]/[trapped]) - stands on the field
 *   - - widows_and_dependents: Primary target ([powerless]/[trapped]) - bears the household cost
 *   - - bourgeois_and_evangelical_reformers: Excluded ([organized]/[mobile]) - speaks outside the tribunal
 *   - - commercial_and_professional_classes: Excluded ([organized]/[mobile]) - outcompetes the honor economy
 *   - - historians_of_dueling: Analytical observer ([analytical]/[analytical]) - reconstructs the decline and disputes its cause
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(dueling_disappearance_mechanism__overdetermined_composite_reading, 0.55).
domain_priors:suppression_score(dueling_disappearance_mechanism__overdetermined_composite_reading, 0.66).
domain_priors:theater_ratio(dueling_disappearance_mechanism__overdetermined_composite_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__overdetermined_composite_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__overdetermined_composite_reading, suppression_requirement, 0.66).
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__overdetermined_composite_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__overdetermined_composite_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(dueling_disappearance_mechanism__overdetermined_composite_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(dueling_disappearance_mechanism__overdetermined_composite_reading, tangled_rope).
narrative_ontology:human_readable(dueling_disappearance_mechanism__overdetermined_composite_reading, "Aristocratic Honor-Duel Enforcement Complex").
narrative_ontology:topic_domain(dueling_disappearance_mechanism__overdetermined_composite_reading, "historical_sociology/cultural_anthropology/legal_history").

domain_priors:requires_active_enforcement(dueling_disappearance_mechanism__overdetermined_composite_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(dueling_disappearance_mechanism__overdetermined_composite_reading, 'f50c1fb6-3084-43fb-94fa-e44ace16e4ed').
narrative_ontology:cs_kernel_codification('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', distributed).
narrative_ontology:cs_authority_grounding('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', distributed).
narrative_ontology:cs_reading_relation('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', dueling_disappearance_mechanism__contraction_reading, influences).
narrative_ontology:cs_reading_relation('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', dueling_disappearance_mechanism__institutional_displacement_reading, coexists_with).
narrative_ontology:cs_axiom('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', foundational, multiple_independent_sufficient_conditions).
narrative_ontology:cs_axiom_status(multiple_independent_sufficient_conditions, holdable).
narrative_ontology:cs_axiom_grounding('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', multiple_independent_sufficient_conditions, empirically_contingent).
narrative_ontology:cs_axiom('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', foundational, causal_pathway_non_separability).
narrative_ontology:cs_axiom_status(causal_pathway_non_separability, holdable).
narrative_ontology:cs_axiom_grounding('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', causal_pathway_non_separability, empirically_contingent).
narrative_ontology:cs_reference_frame('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', causal_overdetermination_framework).
narrative_ontology:cs_drift_state('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', contemporary_causal_inference_era, gap(axiom_overriding, substantial, true)).
narrative_ontology:cs_created_at('f50c1fb6-3084-43fb-94fa-e44ace16e4ed', '').
narrative_ontology:cs_kernel_id(dueling_disappearance_mechanism__overdetermined_composite_reading, dueling_disappearance_mechanism).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(dueling_disappearance_mechanism__overdetermined_composite_reading, aristocratic_honor_elite).
narrative_ontology:constraint_beneficiary(dueling_disappearance_mechanism__overdetermined_composite_reading, military_command_structure).
narrative_ontology:constraint_victim(dueling_disappearance_mechanism__overdetermined_composite_reading, duelists_killed_or_maimed).
narrative_ontology:constraint_victim(dueling_disappearance_mechanism__overdetermined_composite_reading, widows_and_dependents).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Courts of honor and councils of officers decide whether an insult requires a challenge, whether a refusal is dishonorable, and what terms the field will use. They rule through seconds and their rulings can end a man's public life. The tribunal sits inside the code it administers: its members are bound by the same honor they enforce, and a ruling against a powerful complainant is itself a risk.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__overdetermined_composite_reading, honor_tribunals, agenda_setter,
    organized, generational, constrained, national).

% Legislatures criminalize the duel while juries and magistrates quietly acquit for generations; military and diplomatic exemptions keep the practice alive inside the state's own officer corps. The state gains from private honor as a cheap discipline while the courts are weak, and gains from suppressing it once police and courts are strong. Its posture shifts across the interval and is never single: the same government prosecutes duellists and seats them in the cabinet.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__overdetermined_composite_reading, state_magistracy, agenda_setter,
    institutional, generational, arbitrage, national).

% Landowning and political families whose standing rests on honor. A duel won brings deference, office, and marriage prospects; a refusal costs the same. Wealth lets them choose the field, negotiate terms through seconds, or retire to private life, and senior figures fight rarely while their juniors fight often. They gather the status the code produces.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__overdetermined_composite_reading, aristocratic_honor_elite, beneficiary,
    powerful, biographical, mobile, national).

% The officer corps uses honor as a disciplinary instrument: courts of honor can compel resignations, enforce obedience, and sustain a caste monopoly on command. Officers who refuse challenges are dismissed the regiment. The corps gains cohesion and obedience; it pays in dead officers; and it is the last institution to abandon the code, holding honor courts into the twentieth century.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__overdetermined_composite_reading, military_command_structure, beneficiary,
    organized, generational, constrained, national).

% Men who stood on the field. Once a challenge is issued and the tribunal rules it valid, refusal is dishonor and acceptance is a real chance of death or maiming. The pistols are often deliberately misaimed, but not always. Their bodies and their prospects are what the code spends, and they have no seat at the tribunal that sets the terms.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__overdetermined_composite_reading, duelists_killed_or_maimed, payer,
    moderate, immediate, trapped, local).

% Households that lose a husband or father to a duel, or nurse a maimed one. They have no standing in the tribunal, no voice in the terms, and no claim on the estate of a man killed in an affair of honor. Their situation is the clearest cost the honor economy produces and the least represented in its proceedings.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__overdetermined_composite_reading, widows_and_dependents, payer,
    powerless, biographical, trapped, local).

% Anti-dueling societies, evangelical clergy, and bourgeois moralists who petition legislatures and publish the names of duellists. They cannot sit in a court of honor, but they can act in the press, the pulpit, and parliament. Their proposals are routinely ignored by the tribunals and increasingly useful to the state.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__overdetermined_composite_reading, bourgeois_and_evangelical_reformers, excluded,
    organized, biographical, mobile, national).

% Bankers, lawyers, merchants, and publishers whose credit and reputation run on ledgers, contracts, and print rather than courage. They have no seat in the honor tribunals and cannot duel without absurdity, but their institutions increasingly settle the disputes and allocate the reputations the code once controlled.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__overdetermined_composite_reading, commercial_and_professional_classes, excluded,
    organized, generational, mobile, national).

% Historians and sociologists who reconstruct the decline from statutes, correspondence, duel records, and newspapers. They disagree about which mechanism dominated, and their disagreement is the kernel this story reads. They neither gather from the honor economy nor bear its costs.
narrative_ontology:constraint_stakeholder(dueling_disappearance_mechanism__overdetermined_composite_reading, historians_of_dueling, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(dueling_disappearance_mechanism__overdetermined_composite_reading, aristocratic_honor_elite).
narrative_ontology:fixing_cost_class(dueling_disappearance_mechanism__overdetermined_composite_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Allocates honor and settles insult among armed elites who cannot rely on a weak state for reputation protection: the duel provides a credible signal of courage and a shared procedure (challenge, seconds, terms, satisfaction) that limits feuding and coordinates who holds standing.
% TRANSFER_FUNCTION: Moves deference and political standing toward men who demonstrate willingness to risk death, and moves that risk onto the same men and their families; the state transfers its disciplinary function to private honor courts, and the officer corps transfers its cohesion costs onto junior officers.
% ABSENT_VOICES: The dependents of duellists, the lower-ranking men who could not decline a challenge from a superior, and women had no seat in the courts of honor. Evangelical and bourgeois reformers spoke for them outside the tribunal, and commercial classes whose credit economies ran on different reputations were excluded from the honor conversation entirely.
% DISAPPEARANCE_RATIONALE: If the honor complex vanished overnight at its height, elite reputation allocation, military discipline, and political recruitment would all need new foundations; historically they were rebuilt on courts, libel law, professional licensing, and party politics. The composite reading's point is that several of those replacements were independently sufficient, so the rearrangement could have happened by more than one route and did happen by different routes in different countries.
% FOUNDING_PROBLEM: How does a landed, armed elite settle insult and allocate standing without endless feud or dependence on a state too weak to protect reputation?
% FOUNDING_PROBLEM_CORROBORATION: Historians of dueling outside the beneficiary set (V. G. Kiernan; Francois Billacois; Ute Frevert; Steven Hughes; Bertram Wyatt-Brown) agree that the honor-dispute problem is the origin, but disagree whether it is dead (replaced by law and markets), transformed (reputational politics), or merely relocated. No beneficiary attests its death; the officer corps' honor courts attest its persistence into the twentieth century.
narrative_ontology:disappearance_verdict(dueling_disappearance_mechanism__overdetermined_composite_reading, world_rearranges).
narrative_ontology:founding_problem_status(dueling_disappearance_mechanism__overdetermined_composite_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(dueling_disappearance_mechanism__overdetermined_composite_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(dueling_disappearance_mechanism__overdetermined_composite_reading, 'none', 1).
narrative_ontology:epsilon_provenance(dueling_disappearance_mechanism__overdetermined_composite_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(dueling_disappearance_mechanism__overdetermined_composite_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(dueling_disappearance_mechanism__overdetermined_composite_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(dueling_disappearance_mechanism__overdetermined_composite_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The arrangement is claimed as a tangled rope because it genuinely coordinated something (dispute settlement and reputation allocation among armed elites) while distributing costs asymmetrically: the tribunal and the senior elite set the terms, and junior men and their households stood on the field. Extractiveness is moderate rather than extreme (0.55) because the coordination was real and often bloodless - many affairs ended in shots deliberately aimed wide, an apology, or a tribunal ruling - while suppression is higher (0.66) because refusal was punished by exclusion from office, marriage markets, and the officer corps, not merely by criticism. Theater rises across the interval (0.22 to 0.55) as the ritual outlived its dispute-settling function and became a status-protection ceremony for officer castes; that rise is recorded, not used to reclassify by fiat. Accessibility collapse (0.45) and resistance (0.50) are mid-range: legal and commercial alternatives existed and grew, and reformers, dissenting officers, and the families of the dead actively opposed the code, though it retained most elite compliance through the interval. All three metric series share one six-point grid (0, 30, 60, 90, 120, 150) so no metric is sampled on a different time base. The fixing-cost judgment is 'prohibitive' because for any single fixer the cost exceeded what it could capture: a gentleman could not refuse without ruin, a legislature could not enforce while officers sat in the cabinet, and the eventual fix required several independent mechanisms to share the cost.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the aristocratic and officer seats, the code is a legitimate and even burdensome duty that coordinates honor and preserves the profession; from the duellist's and household's seats, the same code is an unrefusable risk. From the tribunal's seat, the enforcement is procedural and rule-bound; from the reformer's seat, it is private violence the state refuses to see. The engine computes this divergence from the structural data (power atoms, exit options, beneficiary and victim positions); the authoring claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the aristocratic honor elite gains deference and office from the code, and the military command structure gains discipline and caste cohesion; both should derive near the beneficiary end (d low), with the elite's mobility pushing it lowest and the officer corps' constrained exit keeping it above the elite. Victims: the killed and maimed duellists and their dependents should derive near the target end (d high), the households highest because they are powerless and trapped. The state is declared agenda_setter only: it both tolerated and prohibited the duel across the interval, so assigning it a beneficiary or victim position would flatten a real ambivalence. The excluded commercial and reforming classes sit outside the honor conversation and are neither coordinated nor extracted by it, though the modernization mechanism runs through them.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the late honor complex is still a tangled rope (coordination plus extraction) or has become a piton (performance without function). The measurements give the honest answer: extractiveness falls while theater rises, and the officer corps' courts of honor in the decades before 1914 adjudicated reputations that civil courts could already handle. The composite reading makes this ambiguity structural rather than incidental: if several mechanisms were each sufficient, then no single mechanism's function is required for the arrangement's persistence at any moment, and the arrangement can outlive any one of its functions while remaining jointly supported. That is why the claimed type stays tangled rope rather than piton: the extraction persists and has beneficiaries, whereas a piton is characterized by no one benefiting enough to maintain it. The late-period theater is recorded, not used to reclassify by fiat.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_attribution,
    'This constraint is one reading (overdetermined_composite_reading) of kernel dueling_disappearance_mechanism; sibling readings (contraction_reading, institutional_displacement_reading) attribute the decline to one dominant mechanism. Which reading does the evidence support?',
    'Comparative tests across jurisdictions where mechanisms were present or absent at different times: early prohibition with persistent dueling, rapid commercial modernization with durable honor courts, cultural change without legal change. If decline tracks one mechanism''s timing across cases, a sibling reading wins; if decline occurs through different pathways in different cases (equifinality), this composite reading wins.',
    'Under a sibling reading the constraint''s type, beneficiary set, and extractiveness would change: contraction concentrates gains in the culture-carrying class, institutional displacement in commercial and legal institutions, while this reading distributes them across several mechanisms.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_attribution, empirical, 'Which reading of the dueling-decline kernel the evidence supports.').

omega_variable(
    victim_set_dependence_on_dominant_mechanism,
    'Who is the victim of this constraint? If legal prohibition dominated, the dueling class and prosecuted duellists bear the costs; if the honor institution is the referent, the killed duellists and their dependents bear them; if cultural displacement dominated, the losers are the honor elite''s status economy.',
    'Compare prosecution and court-martial records with challenge and mortality records: measure who actually bore costs in each jurisdiction across the interval.',
    'Changes whether aristocratic_honor_elite derives as beneficiary or target, and whether the state derives as suppressor or co-opted party.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(victim_set_dependence_on_dominant_mechanism, conceptual, 'Victim identity depends on which decline mechanism dominated.').

omega_variable(
    no_single_epsilon_for_non_separable_pathways,
    'Can a single extractiveness value be assigned when the legal, institutional, cultural, and war pathways are non-separable?',
    'Decompose only where natural experiments exist (a jurisdiction missing one mechanism while retaining others); otherwise report a composite value with wide uncertainty.',
    'If separable, this story should split into sibling constraint stories per the epsilon-invariance principle, each with its own extractiveness; if not, the composite reading stands as one constraint with a wide-uncertainty value.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(no_single_epsilon_for_non_separable_pathways, conceptual, 'Whether the composite extractiveness is one measurement or several.').

omega_variable(
    equifinality_falsifiability,
    'Is overdetermination a falsifiable empirical claim or an accommodation that absorbs any evidence?',
    'Pre-register what would count against it: decline occurring where only one mechanism was present, or a mechanism present without decline.',
    'If unfalsifiable, the reading''s authority is narrative rather than empirical, and its tangled_rope type is a residual category rather than a measurement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(equifinality_falsifiability, conceptual, 'Whether the composite reading can be tested.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(dueling_disappearance_mechanism__overdetermined_composite_reading, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(duel_tr_t0, dueling_disappearance_mechanism__overdetermined_composite_reading, theater_ratio, 0, 0.22).
narrative_ontology:measurement(duel_tr_t30, dueling_disappearance_mechanism__overdetermined_composite_reading, theater_ratio, 30, 0.27).
narrative_ontology:measurement(duel_tr_t60, dueling_disappearance_mechanism__overdetermined_composite_reading, theater_ratio, 60, 0.33).
narrative_ontology:measurement(duel_tr_t90, dueling_disappearance_mechanism__overdetermined_composite_reading, theater_ratio, 90, 0.4).
narrative_ontology:measurement(duel_tr_t120, dueling_disappearance_mechanism__overdetermined_composite_reading, theater_ratio, 120, 0.48).
narrative_ontology:measurement(duel_tr_t150, dueling_disappearance_mechanism__overdetermined_composite_reading, theater_ratio, 150, 0.55).

% Extraction over time
narrative_ontology:measurement(duel_be_t0, dueling_disappearance_mechanism__overdetermined_composite_reading, base_extractiveness, 0, 0.64).
narrative_ontology:measurement(duel_be_t30, dueling_disappearance_mechanism__overdetermined_composite_reading, base_extractiveness, 30, 0.6).
narrative_ontology:measurement(duel_be_t60, dueling_disappearance_mechanism__overdetermined_composite_reading, base_extractiveness, 60, 0.54).
narrative_ontology:measurement(duel_be_t90, dueling_disappearance_mechanism__overdetermined_composite_reading, base_extractiveness, 90, 0.46).
narrative_ontology:measurement(duel_be_t120, dueling_disappearance_mechanism__overdetermined_composite_reading, base_extractiveness, 120, 0.33).
narrative_ontology:measurement(duel_be_t150, dueling_disappearance_mechanism__overdetermined_composite_reading, base_extractiveness, 150, 0.19).

% Suppression requirement over time
narrative_ontology:measurement(duel_su_t0, dueling_disappearance_mechanism__overdetermined_composite_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(duel_su_t30, dueling_disappearance_mechanism__overdetermined_composite_reading, suppression_requirement, 30, 0.64).
narrative_ontology:measurement(duel_su_t60, dueling_disappearance_mechanism__overdetermined_composite_reading, suppression_requirement, 60, 0.7).
narrative_ontology:measurement(duel_su_t90, dueling_disappearance_mechanism__overdetermined_composite_reading, suppression_requirement, 90, 0.68).
narrative_ontology:measurement(duel_su_t120, dueling_disappearance_mechanism__overdetermined_composite_reading, suppression_requirement, 120, 0.54).
narrative_ontology:measurement(duel_su_t150, dueling_disappearance_mechanism__overdetermined_composite_reading, suppression_requirement, 150, 0.38).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(dueling_disappearance_mechanism__overdetermined_composite_reading, identity_coordination).
narrative_ontology:affects_constraint(dueling_disappearance_mechanism__overdetermined_composite_reading, dueling_disappearance_mechanism__contraction_reading).
narrative_ontology:affects_constraint(dueling_disappearance_mechanism__overdetermined_composite_reading, dueling_disappearance_mechanism__institutional_displacement_reading).

% DUAL FORMULATION NOTE:
% Constraint family: kernel dueling_disappearance_mechanism decomposes into three readings (contraction, institutional displacement, overdetermined composite), each a separate constraint with its own extractiveness. This reading treats the mechanisms as jointly sufficient and non-separable, which is why its value is a composite with wide uncertainty rather than a single mechanism's value.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
