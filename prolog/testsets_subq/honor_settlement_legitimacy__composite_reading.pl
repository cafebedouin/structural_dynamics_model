% ============================================================================
% CONSTRAINT STORY: honor_settlement_legitimacy__composite_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [HISTORICAL]
% ============================================================================

:- module(constraint_honor_settlement_legitimacy__composite_reading, []).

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
 *   constraint_id: honor_settlement_legitimacy__composite_reading
 *   human_readable: Honor-Settlement Regime of the European Elite (Dueling Complex)
 *   domain: historical_sociology/legal_history/cultural_anthropology
 *
 * SUMMARY:
 *   The honor-settlement regime of the European elite: a normative system in
 *   which an insult obliges a gentleman to seek satisfaction through the
 *   duel, adjudicated by seconds and courts of honor, enforced by social
 *   opinion and exclusion, and tolerated (while formally criminalized) by the
 *   state. The constraint is the standing arrangement, not the single fight.
 *   This story is the composite reading of the honor_settlement_legitimacy
 *   kernel: it holds that dueling's decline was overdetermined, with cultural
 *   contraction (the duel becoming unthinkable) dominant but reinforced by
 *   material and institutional changes (effective prosecution, railways and
 *   insurance, the mass press, army professionalization, the growth of
 *   impersonal reputation systems) that would have suppressed the practice
 *   independently. It is one Îµ-invariant constraint: Îµ is written for the
 *   standing arrangement under contest, assessed by this reading's lights,
 *   and the sibling readings (contraction_reading, drop_reading) are separate
 *   constraints in the same family, not alternative framings folded into this
 *   one.
 *
 * KEY AGENTS:
 *   - dueling_gentry: Primary target (powerful/identity_locked) â carries the mortal risk and the compulsion to answer
 *   - line_officers: Secondary target (moderate/constrained) â compelled by the honor courts and dismissable for refusal
 *   - elite_women: Target (powerless/trapped) â bears the consequences without standing in the court of honor
 *   - honor_arbiters: Beneficiary and administrator (organized/constrained) â collects deference from the code and adjudicates satisfaction
 *   - military_honor_courts: Agenda setter (institutional/constrained) â institutional enforcement inside the officer corps
 *   - state_legal_apparatus: Agenda setter (institutional/arbitrage) â criminalizes and tolerates, with real discretion between the two
 *   - anti_dueling_reformers: Excluded (organized/constrained) â objects without jurisdiction
 *   - plebeian_disputants: Excluded (powerless/trapped) â outside the honor system, handled by the criminal law
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_settlement_legitimacy__composite_reading, 0.52).
domain_priors:suppression_score(honor_settlement_legitimacy__composite_reading, 0.58).
domain_priors:theater_ratio(honor_settlement_legitimacy__composite_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_settlement_legitimacy__composite_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(honor_settlement_legitimacy__composite_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(honor_settlement_legitimacy__composite_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_settlement_legitimacy__composite_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(honor_settlement_legitimacy__composite_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_settlement_legitimacy__composite_reading, tangled_rope).
narrative_ontology:human_readable(honor_settlement_legitimacy__composite_reading, "Honor-Settlement Regime of the European Elite (Dueling Complex)").
narrative_ontology:topic_domain(honor_settlement_legitimacy__composite_reading, "historical_sociology/legal_history/cultural_anthropology").

domain_priors:requires_active_enforcement(honor_settlement_legitimacy__composite_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_settlement_legitimacy__composite_reading, 'ab5bee9d-879d-4b69-949d-def28cc77981').
narrative_ontology:cs_kernel_codification('ab5bee9d-879d-4b69-949d-def28cc77981', formalized).
narrative_ontology:cs_authority_grounding('ab5bee9d-879d-4b69-949d-def28cc77981', practice).
narrative_ontology:cs_interpretation_layer_present('ab5bee9d-879d-4b69-949d-def28cc77981').
narrative_ontology:cs_reading_relation('ab5bee9d-879d-4b69-949d-def28cc77981', honor_settlement_legitimacy__contraction_reading, influences).
narrative_ontology:cs_reading_relation('ab5bee9d-879d-4b69-949d-def28cc77981', honor_settlement_legitimacy__drop_reading, coexists_with).
narrative_ontology:cs_axiom('ab5bee9d-879d-4b69-949d-def28cc77981', foundational, decline_overdetermined_by_convergent_mechanisms).
narrative_ontology:cs_axiom_status(decline_overdetermined_by_convergent_mechanisms, holdable).
narrative_ontology:cs_axiom_grounding('ab5bee9d-879d-4b69-949d-def28cc77981', decline_overdetermined_by_convergent_mechanisms, empirically_contingent).
narrative_ontology:cs_axiom('ab5bee9d-879d-4b69-949d-def28cc77981', foundational, contraction_primacy_with_material_reinforcement).
narrative_ontology:cs_axiom_status(contraction_primacy_with_material_reinforcement, holdable).
narrative_ontology:cs_axiom_grounding('ab5bee9d-879d-4b69-949d-def28cc77981', contraction_primacy_with_material_reinforcement, empirically_contingent).
narrative_ontology:cs_reference_frame('ab5bee9d-879d-4b69-949d-def28cc77981', duel_as_obligatory_honor_satisfaction).
narrative_ontology:cs_drift_state('ab5bee9d-879d-4b69-949d-def28cc77981', late_nineteenth_century_liberal_industrial_order, gap(axiom_overriding, severe, true)).
narrative_ontology:cs_created_at('ab5bee9d-879d-4b69-949d-def28cc77981', '').
narrative_ontology:cs_kernel_id(honor_settlement_legitimacy__composite_reading, honor_settlement_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_settlement_legitimacy__composite_reading, honor_arbiters).
narrative_ontology:constraint_victim(honor_settlement_legitimacy__composite_reading, dueling_gentry).
narrative_ontology:constraint_victim(honor_settlement_legitimacy__composite_reading, line_officers).
narrative_ontology:constraint_victim(honor_settlement_legitimacy__composite_reading, elite_women).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Men of the landed, professional, and political elite whose standing depends on publicly credible honor. An insult, a published accusation, or a rival's challenge obliges an answer; refusal means exclusion from clubs, offices, and the marriage market. Seconds negotiate terms and most disputes stop short of a meeting, but once a challenge is public the code admits no respectable alternative, and the risk of death or maiming is carried personally.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__composite_reading, dueling_gentry, payer,
    powerful, biographical, identity_locked, national).

% Junior officers whose commissions depend on the judgment of the officer corps's honor courts. They can be required to answer slights they would rather ignore, and refusal is grounds for dismissal. Their pay is modest and their prospects depend on superiors who came up under the same code, so exit means abandoning a career for which they have already trained.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__composite_reading, line_officers, payer,
    moderate, biographical, constrained, national).

% Wives, mothers, and sisters of the dueling class. They cannot issue or receive a challenge, sit on a tribunal, or adjudicate satisfaction; the court of honor is closed to them. They carry the consequences of the men's encounters (widowhood, grief, the loss of income and status) while managing the household and the marriage market in which honor standing is priced.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__composite_reading, elite_women, payer,
    powerless, biographical, trapped, local).

% Seconds, witnesses, and members of the civilian courts of honor who decide whether a matter is serious enough to require a meeting, set weapons and distances, and broker apologies. They hold no formal office; their deference comes from the code being taken seriously, and their influence vanishes with it. They are drawn from the same class as the men whose disputes they settle.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__composite_reading, honor_arbiters, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(honor_settlement_legitimacy__composite_reading, honor_arbiters, agenda_setter).

% The officer corps's own tribunals (the German Ehrengerichte and comparable bodies), embedded in the state's military justice. They can order or forbid a meeting and can dismiss officers who refuse one. Their authority over careers is real, and it depends on the code being honored by the corps they discipline.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__composite_reading, military_honor_courts, agenda_setter,
    institutional, generational, constrained, national).

% Prosecutors, juries, and parliaments that criminalize dueling while often declining to punish it. Juries acquit duelists, sentences for seconds are nominal, and in some states the military honor courts are part of the legal system. Legislatures debate abolition while the political class that votes on it still duels. The apparatus can enforce or not, and its choice varies by state and by the standing of the parties.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__composite_reading, state_legal_apparatus, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(honor_settlement_legitimacy__composite_reading, state_legal_apparatus, observer).

% Press campaigners, physicians who publish casualty lists, churchmen, feminists, socialists, and parliamentary abolitionists who argue that the duel is murder dressed as honor. They are not admitted to the court of honor and cannot adjudicate satisfaction; the code treats their objections as outside its jurisdiction. They gain influence over public opinion and the legislature, but not over the terms of a meeting.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__composite_reading, anti_dueling_reformers, excluded,
    organized, generational, constrained, national).

% Working-class and rural men whose quarrels are handled by police courts and summary punishment. They can neither issue nor receive a challenge: an insult that would give an elite man standing gives them a criminal record. From their position the duel's function as a marker of membership is visible, because the same violence is punished as ordinary assault when they commit it.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__composite_reading, plebeian_disputants, excluded,
    powerless, immediate, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_settlement_legitimacy__composite_reading, honor_arbiters).
narrative_ontology:fixing_cost_class(honor_settlement_legitimacy__composite_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a bounded, rule-governed procedure for settling disputes of honor among men whose credit and standing rest on public reputation, at a time when courts could not reliably deliver satisfaction for insult and an unanswered insult could escalate into uncontrolled violence. The seconds' negotiation and the court of honor resolve most cases without a meeting; the meeting itself caps the violence at a single exchange under agreed terms.
% TRANSFER_FUNCTION: Moves honor-credit from the class to the individual who demonstrates willingness to risk death, and moves risk, blood, and career from individual men and their dependents to the honor establishment. Also transfers the boundary of membership: those admitted to the code gain standing, while those outside it are handled by the criminal law for the same conduct.
% ABSENT_VOICES: Elite women, who bear the consequences of a fatal outcome but have no standing in the court of honor; plebeian disputants, whose identical insults are criminalized rather than ennobled; conscientious objectors within the elite (clergy, some officers, Quakers), who were shamed rather than heard; and the anti-dueling reformers, who are admitted to the public debate but not to the adjudication of satisfaction.
% DISAPPEARANCE_RATIONALE: If the honor-settlement regime vanished overnight at the end of the interval, the officer corps would have to reorganize its discipline around another source of cohesion, the courts of honor and seconds would lose their social function, the political press would lose a ritual of credibility, and the boundary between elite and plebeian violence would lose its marker. In the civilian sphere the rearrangement would be mild, since the duel had already become largely ceremonial in some countries, which is itself evidence of the contraction; in the military sphere it was substantial enough that abolition had to wait for the collapse of the empire in 1918-19.
% FOUNDING_PROBLEM: How to assure reputation and settle disputes of honor within a class whose credit depended on public credibility, when no impersonal institution (police, reliable courts, professional licensing, a reputation market) could do it, and how to bound the violence that insults would otherwise unleash.
% FOUNDING_PROBLEM_CORROBORATION: The honor establishment itself attests the problem as live (the written code duello, the courts of honor, the officer-corps tribunals). Outside the benefiting parties the evidence attests the opposite: by the later nineteenth century civil courts routinely handled insult and assault, the press provided a rival reputation forum, and anti-dueling campaigners, physicians publishing casualty lists, and parliamentary jurists argued that the duel had become a caste ritual rather than a settlement mechanism. No corroborating source outside the honor establishment maintains that the founding problem was still live at the end of the interval, and the honor establishment's own postwar reform conceded much of the point.
narrative_ontology:disappearance_verdict(honor_settlement_legitimacy__composite_reading, world_rearranges).
narrative_ontology:founding_problem_status(honor_settlement_legitimacy__composite_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_settlement_legitimacy__composite_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_settlement_legitimacy__composite_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_settlement_legitimacy__composite_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_settlement_legitimacy__composite_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(honor_settlement_legitimacy__composite_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(honor_settlement_legitimacy__composite_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The metrics describe the arrangement at the end of the interval (c. 1900), when the composite reading's convergence is most visible, and the temporal series trace how it got there on a single shared time grid. Extractiveness (0.52) is moderate: per-participant risk stayed real while the number of men genuinely obligated shrank. Suppression (0.58) stays substantial because the cost of refusal was still ruinous for officers and for politicians. Theater ratio (0.45) is high and rising, because a growing share of late encounters were bloodless rituals in the civilian sphere while officer duels remained lethal. Accessibility collapse (0.45) is moderate: alternatives (courts, press, apology, resignation) existed and were used, but at real cost. Resistance (0.60) is high: anti-dueling leagues, churches, feminists, socialists, and parliamentary reformers were all active. The claim (tangled_rope) and the metrics are authored independently: the claim states what the arrangement structurally was across the interval, the metrics state what I believe was descriptively true of its operation, and any divergence between them is the measurement this corpus exists to take.
 *
 * PERSPECTIVAL GAP:
 *   From the honor establishment's seat the code is a functioning assurance of reputation that it administers impartially; from the dueling gentry's seat it is a compulsion with mortal stakes; from the officer's seat it is a condition of employment; from elite women's seat it is a system that spends their security on other people's credit; from the plebeian seat it is the visible line at which identical violence changes from honor to crime. The engine computes these divergences from power and exit options; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: honor_arbiters collect social authority from administering the code, so they sit nearer the beneficiary end (low d). Victims: dueling_gentry (powerful but identity-locked), line_officers (moderate and constrained), and elite_women (powerless and trapped) all bear costs they cannot exit, so they sit nearer the target end (high d) â elite_women nearest the full-target end because their exit is the most completely closed. The state apparatus sits near the middle: it underwrites the code through military justice and criminalizes it through the penal code, with real discretion between the two (arbitrage). Excluded seats are outside the adjudication but not outside the consequences: plebeian disputants are exposed to the state's ordinary violence, anti-dueling reformers to the code's contempt. No directionality override is authored: the beneficiary/victim declarations plus exit options already carry these relationships.
 *
 * MANDATROPHY ANALYSIS:
 *   The composite reading is built to prevent a false choice between coordination and extraction explanations of the duel's persistence. Read as pure extraction (a snare), the practice's survival after its function was hollowed out is unexplained; read as pure coordination (a rope), the caste closure and the deaths are unexplained. The composite reading holds that the arrangement was a hybrid whose coordination function was real and whose extraction fell asymmetrically, and that its decline was overdetermined: contraction removed the framework of meaning while material changes removed the conditions that made the coordination function necessary. Mandatrophy is visible in the late period, when the code's function was largely served by other institutions while the code persisted in the officer corps and the press. The R5 status is contested because the honor establishment and the reformers disagree about whether the founding problem was still live, and the corroboration field records that no source outside the honor establishment maintains that it was.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the honor_settlement_legitimacy kernel: what would the sibling readings change structurally, and where is the disagreement located?',
    'Compare the three readings'' authored causal attributions against disaggregated evidence: national decline timing, duel lethality statistics, and the social origin of duelists after the practice became rare.',
    'If the contraction reading alone accounts for the evidence, the composite reading''s material pathways are epiphenomenal; if the drop reading accounts for the late period, the composite reading''s contraction edge is overstated for the residual.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer-axis: which reading of the honor-settlement kernel this constraint instantiates, and what changes across the sibling set.').

omega_variable(
    contraction_vs_material_causal_weight,
    'Can the independent contribution of material and institutional changes (legal abolition, effective prosecution, railways, insurance, the mass press, army professionalization) be separated from the cultural contraction that made the duel unthinkable?',
    'Comparative national histories with divergent material conditions but similar cultural timing, and the reverse; cases in which dueling persisted where institutions were weak despite comparable material development.',
    'If material changes alone suffice, the composite reading collapses into an institutional-suppression reading and the contraction edge is lost; if contraction dominates, material changes are reinforcing conditions rather than causes.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(contraction_vs_material_causal_weight, empirical, 'Relative causal weight of contraction versus material suppression.').

omega_variable(
    residual_honor_culture_persistence,
    'After 1900, was the practice a performative remnant or a still-functioning honor institution among residual adherents (officer corps, dueling fraternities, political elites)?',
    'Disaggregated duel statistics by lethality and social origin; the post-1918 conduct of the officer corps and the dueling fraternities; the presence or absence of genuine career consequences for refusal.',
    'If the residual was still honor-bearing, the drop reading survives as a description of the fringe and the composite reading''s contraction edge needs qualification; if the residual was performative, the composite and contraction readings are supported.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(residual_honor_culture_persistence, empirical, 'Whether the post-1900 residual was functional honor culture or theater.').

omega_variable(
    coordination_versus_caste_monopoly,
    'Was the honor-settlement regime a genuine coordination mechanism (reputation assurance and violence-capping) or a caste monopoly dressed as coordination?',
    'Counterfactual comparison with societies that lacked the duel but had similar honor norms, and with the dispute outcomes the code actually produced.',
    'If the coordination function was real, the arrangement is a hybrid with a genuine coordination component; if it was cover, the extraction is the whole story and the beneficiaries are the caste rather than the arbiters.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_versus_caste_monopoly, conceptual, 'Whether the honor code coordinated a real problem or only maintained caste closure.').

omega_variable(
    national_case_aggregation,
    'Do the metrics describe a European composite, or are they dominated by one national case (bloodless civilian duels versus lethal officer duels)?',
    'Author per-national-case stories linked as a family, or disaggregate the measurements by country.',
    'An aggregate dominated by the bloodless civilian case would overstate theater and understate extractiveness; one dominated by the military case would do the reverse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(national_case_aggregation, empirical, 'Whether the aggregate metrics are an artifact of national aggregation.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_settlement_legitimacy__composite_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_settlement_legitimacy__composite_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(hono_tr_t20, honor_settlement_legitimacy__composite_reading, theater_ratio, 20, 0.2).
narrative_ontology:measurement(hono_tr_t40, honor_settlement_legitimacy__composite_reading, theater_ratio, 40, 0.26).
narrative_ontology:measurement(hono_tr_t60, honor_settlement_legitimacy__composite_reading, theater_ratio, 60, 0.33).
narrative_ontology:measurement(hono_tr_t80, honor_settlement_legitimacy__composite_reading, theater_ratio, 80, 0.4).
narrative_ontology:measurement(hono_tr_t100, honor_settlement_legitimacy__composite_reading, theater_ratio, 100, 0.45).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_settlement_legitimacy__composite_reading, base_extractiveness, 0, 0.6).
narrative_ontology:measurement(hono_be_t20, honor_settlement_legitimacy__composite_reading, base_extractiveness, 20, 0.64).
narrative_ontology:measurement(hono_be_t40, honor_settlement_legitimacy__composite_reading, base_extractiveness, 40, 0.66).
narrative_ontology:measurement(hono_be_t60, honor_settlement_legitimacy__composite_reading, base_extractiveness, 60, 0.64).
narrative_ontology:measurement(hono_be_t80, honor_settlement_legitimacy__composite_reading, base_extractiveness, 80, 0.58).
narrative_ontology:measurement(hono_be_t100, honor_settlement_legitimacy__composite_reading, base_extractiveness, 100, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t0, honor_settlement_legitimacy__composite_reading, suppression_requirement, 0, 0.5).
narrative_ontology:measurement(hono_su_t20, honor_settlement_legitimacy__composite_reading, suppression_requirement, 20, 0.56).
narrative_ontology:measurement(hono_su_t40, honor_settlement_legitimacy__composite_reading, suppression_requirement, 40, 0.62).
narrative_ontology:measurement(hono_su_t60, honor_settlement_legitimacy__composite_reading, suppression_requirement, 60, 0.66).
narrative_ontology:measurement(hono_su_t80, honor_settlement_legitimacy__composite_reading, suppression_requirement, 80, 0.62).
narrative_ontology:measurement(hono_su_t100, honor_settlement_legitimacy__composite_reading, suppression_requirement, 100, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_settlement_legitimacy__composite_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_settlement_legitimacy__composite_reading, honor_settlement_legitimacy__contraction_reading).
narrative_ontology:affects_constraint(honor_settlement_legitimacy__composite_reading, honor_settlement_legitimacy__drop_reading).

% DUAL FORMULATION NOTE:
% The honor_settlement_legitimacy kernel decomposes into three readings of one commitment: composite (this story), contraction, and drop. They share the practice description and the beneficiary/victim structure but disagree on the causal weighting of the decline. This reading links to both siblings: it absorbs the contraction reading as the dominant pathway and coexists with the drop reading's residual-persistence description.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
