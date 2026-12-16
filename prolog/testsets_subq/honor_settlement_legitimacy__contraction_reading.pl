% ============================================================================
% CONSTRAINT STORY: honor_settlement_legitimacy__contraction_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_honor_settlement_legitimacy__contraction_reading, []).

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
 *   constraint_id: honor_settlement_legitimacy__contraction_reading
 *   human_readable: Honor Settlement Legitimacy (Contraction Reading)
 *   domain: historical sociology / legal history / cultural anthropology
 *
 * SUMMARY:
 *   Between the 1780s and the 1870s the British gentleman's code of honor
 *   lost its standing as a jurisdiction for settling disputes. This story is
 *   the contraction reading of the honor_settlement_legitimacy kernel: the
 *   decisive change was a transformation of the cultural framework, in which
 *   honor culture itself left the normative possibility space and duelling
 *   became not merely prohibited but incomprehensible as legitimate action.
 *   The constraint is the standing arrangement under contest: an honor
 *   settlement regime administered by the officer corps and the opinion of
 *   the world, which compelled challenged gentlemen to risk their lives,
 *   transferred deference and status to those who could give and take
 *   satisfaction, and consigned the costs to families with no seat in the
 *   adjudication. The sibling readings locate the decline elsewhere: the drop
 *   reading in a residual fringe of honor-culture adherents, the composite
 *   reading in an overdetermined set of reinforcing mechanisms with a
 *   contraction edge. The metrics authored here describe the arrangement's
 *   actual operation across the interval, with extraction and suppression
 *   declining and theater rising. The claimed type describes what I take the
 *   arrangement to be structurally: a hybrid that coordinated a real problem
 *   while extracting asymmetrically. Claim and metrics are authored
 *   independently.
 *
 * KEY AGENTS:
 *   - aristocratic_officer_corps: primary beneficiary and agenda-setter (powerful / identity_locked) - administers the code and collects deference
 *   - challenged_gentlemen: primary target (moderate / constrained) - bears the mortal risk of the exchange
 *   - duelists_families: secondary target (powerless / trapped) - bears widowhood and dependency without standing
 *   - crown_law_officers: rival adjudicator (institutional / constrained) - prosecutes but is nullified by gentleman juries
 *   - evangelical_and_middle_class_reformers: excluded moral claimants (organized / mobile) - outside honor's conversation, increasingly inside the public one
 *   - press_reporters: analytical observer (moderate / mobile) - publicizes the code's costs
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(honor_settlement_legitimacy__contraction_reading, 0.46).
domain_priors:suppression_score(honor_settlement_legitimacy__contraction_reading, 0.5).
domain_priors:theater_ratio(honor_settlement_legitimacy__contraction_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(honor_settlement_legitimacy__contraction_reading, extractiveness, 0.46).
narrative_ontology:constraint_metric(honor_settlement_legitimacy__contraction_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(honor_settlement_legitimacy__contraction_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(honor_settlement_legitimacy__contraction_reading, accessibility_collapse, 0.32).
narrative_ontology:constraint_metric(honor_settlement_legitimacy__contraction_reading, resistance, 0.38).

% --- Constraint claim ---
narrative_ontology:constraint_claim(honor_settlement_legitimacy__contraction_reading, tangled_rope).
narrative_ontology:human_readable(honor_settlement_legitimacy__contraction_reading, "Honor Settlement Legitimacy (Contraction Reading)").
narrative_ontology:topic_domain(honor_settlement_legitimacy__contraction_reading, "historical sociology / legal history / cultural anthropology").

domain_priors:requires_active_enforcement(honor_settlement_legitimacy__contraction_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(honor_settlement_legitimacy__contraction_reading, '3e86db1d-f44a-4a71-8c36-bdcea57980dc').
narrative_ontology:cs_kernel_codification('3e86db1d-f44a-4a71-8c36-bdcea57980dc', distributed).
narrative_ontology:cs_authority_grounding('3e86db1d-f44a-4a71-8c36-bdcea57980dc', practice).
narrative_ontology:cs_interpretation_layer_present('3e86db1d-f44a-4a71-8c36-bdcea57980dc').
narrative_ontology:cs_reading_relation('3e86db1d-f44a-4a71-8c36-bdcea57980dc', honor_settlement_legitimacy__drop_reading, influences).
narrative_ontology:cs_reading_relation('3e86db1d-f44a-4a71-8c36-bdcea57980dc', honor_settlement_legitimacy__composite_reading, coexists_with).
narrative_ontology:cs_axiom('3e86db1d-f44a-4a71-8c36-bdcea57980dc', foundational, honor_settlement_has_no_public_standing).
narrative_ontology:cs_axiom_status(honor_settlement_has_no_public_standing, holdable).
narrative_ontology:cs_axiom_grounding('3e86db1d-f44a-4a71-8c36-bdcea57980dc', honor_settlement_has_no_public_standing, conventional).
narrative_ontology:cs_axiom('3e86db1d-f44a-4a71-8c36-bdcea57980dc', secondary, prohibition_ratifies_unthinkability).
narrative_ontology:cs_axiom_status(prohibition_ratifies_unthinkability, holdable).
narrative_ontology:cs_axiom_grounding('3e86db1d-f44a-4a71-8c36-bdcea57980dc', prohibition_ratifies_unthinkability, instrumental).
narrative_ontology:cs_reference_frame('3e86db1d-f44a-4a71-8c36-bdcea57980dc', honor_competence_as_recognized_jurisdiction).
narrative_ontology:cs_drift_state('3e86db1d-f44a-4a71-8c36-bdcea57980dc', industrial_public_sphere, gap(authority_erosion, severe, false)).
narrative_ontology:cs_created_at('3e86db1d-f44a-4a71-8c36-bdcea57980dc', '').
narrative_ontology:cs_kernel_id(honor_settlement_legitimacy__contraction_reading, honor_settlement_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(honor_settlement_legitimacy__contraction_reading, aristocratic_officer_corps).
narrative_ontology:constraint_victim(honor_settlement_legitimacy__contraction_reading, challenged_gentlemen).
narrative_ontology:constraint_victim(honor_settlement_legitimacy__contraction_reading, duelists_families).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the code of honor through seconds, courts of honor, and mess opinion, and enforces it by withholding standing from any gentleman who refuses satisfaction. Its commission, its club membership, and its political weight depend on demonstrated honor competence, and it collects the deference the code produces. Exit would mean ceasing to be the thing it is.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__contraction_reading, aristocratic_officer_corps, agenda_setter,
    powerful, generational, identity_locked, national).

% Must answer a challenge or be posted as a coward. He may choose weapons and seconds, but not whether the exchange happens; his life and his family's security are the stake. The law offers a formal alternative, but a jury of his peers would not convict a duellist and his circle would not receive him if he declined.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__contraction_reading, challenged_gentlemen, payer,
    moderate, biographical, constrained, national).

% Bear the consequences of a settlement they cannot join: widowhood, mourning, dependent children, estates encumbered by the debts of a man who had to fight. They have no standing in the honor adjudication and no way to refuse its outcomes.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__contraction_reading, duelists_families, payer,
    powerless, generational, trapped, regional).

% Prosecute duels as homicide and press Parliament for statutes, but are constrained by juries of gentlemen who acquit, by the army's autonomy over its officers, and by the political weight of the classes that duel. They can punish the poor duellist and the surgeon, rarely the gentleman.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__contraction_reading, crown_law_officers, agenda_setter,
    institutional, generational, constrained, national).

% Stand outside the honor conversation: they hold that honor is vanity and duelling murder, and say so from pulpits, pamphlets, and the press. They have no seat in the adjudication, but their idiom of conscience, sentiment, and respectability increasingly supplies the vocabulary in which the gentlemen's own children judge the code.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__contraction_reading, evangelical_and_middle_class_reformers, excluded,
    organized, biographical, mobile, national).

% Report duels, inquests, and assizes to a reading public that includes the duellists' own class. They do not adjudicate honor, but they make the code's costs public and translate its verdicts into a language of scandal and sentiment.
narrative_ontology:constraint_stakeholder(honor_settlement_legitimacy__contraction_reading, press_reporters, observer,
    moderate, immediate, mobile, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(honor_settlement_legitimacy__contraction_reading, aristocratic_officer_corps).
narrative_ontology:fixing_cost_class(honor_settlement_legitimacy__contraction_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: It gave an elite whose disputes were otherwise unadjudicable a shared grammar of satisfaction: who was owed what, what counted as an insult, what response restored standing, and how a quarrel terminated without a feud. It also certified membership: a man who could give and take satisfaction was a man whose word and rank could be trusted with command.
% TRANSFER_FUNCTION: It moved deference and standing: from the challenged man's life and his family's security into the honor ledger of the corps. It converted an insult into a claim on the other man's risk, and it converted the fear of being posted a coward into obedience to the code.
% ABSENT_VOICES: The families of the men who fought, the servants and tenants who had no honor standing, and the women who bore widowhood and mourning without a seat in the adjudication. The reformers and the press were outside the honor conversation at the start of the interval and inside the public one at its end.
% DISAPPEARANCE_RATIONALE: The corps attests that army discipline, aristocratic standing, and the reputation economy would have to be rebuilt without the honor ledger. The Crown's lawyers and the reformers attest that courts, the press, and party discipline already adjudicate what honor once settled, so its disappearance would be an administrative detail. The reading's claim is that the second attestation became true over the interval even though the first remained sincerely asserted.
% FOUNDING_PROBLEM: How an elite that acknowledged no common superior in matters of personal standing could settle insults and disputes without feud, and how a gentleman could certify that he remained fit for command and trust.
% FOUNDING_PROBLEM_CORROBORATION: The Crown's law officers and legal historians attest that the problem is dead for the public order: King's Bench and county courts, libel actions, and party management absorbed the disputes. The officer corps attests that it is live as a professional-identity problem, since its honor courts and mess rituals continue. No source outside the benefiting corps attests a live need for honor settlement.
narrative_ontology:disappearance_verdict(honor_settlement_legitimacy__contraction_reading, contested).
narrative_ontology:founding_problem_status(honor_settlement_legitimacy__contraction_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(honor_settlement_legitimacy__contraction_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(honor_settlement_legitimacy__contraction_reading, 'none', 1).
narrative_ontology:epsilon_provenance(honor_settlement_legitimacy__contraction_reading, 0.46, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(honor_settlement_legitimacy__contraction_reading_tests).
:- end_tests(honor_settlement_legitimacy__contraction_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction starts high (0.70) and ends moderate (0.46): the compulsion to answer a challenge weakened as the honor ledger lost its power to confer or withhold standing, but the class institutions that carried it - the army, the court, the public schools - kept extracting deference and conformity. Suppression falls from 0.80 to 0.50: the active force that held the code in place was the opinion of the world, and its sanctions thinned from ostracism to ceremony. Theater rises from 0.15 to 0.55: courts of honor, seconds, and mess ritual persisted long after a real settlement had become impossible, so a growing share of the code's activity is maintenance of forms. Accessibility collapse (0.32) and resistance (0.38) are authored at the interval's end, when legal and commercial alternatives are fully available and the residual code meets the resistance of its own reforming heirs. The claimed type is tangled_rope because the arrangement genuinely coordinated - a shared grammar of satisfaction that ended quarrels without feud, plus a reputation mechanism in a weak-state setting - and genuinely extracted: compelled mortal risk, class monopoly, family cost. By the end the metrics show that hybrid decaying into ceremony; the divergence between claim and end-state metrics is the measurement, not an error to reconcile.
 *
 * PERSPECTIVAL GAP:
 *   From the officer corps's seat the code is the guarantee of professional identity: a man without honor competence cannot command. From the challenged gentleman's seat the same code is a coercive risk he cannot decline without social death. From the family's seat it is an unaccountable cost. From the Crown's seat it usurps jurisdiction. From the reformers' seat it is a sin. The engine computes each seat's type from the structural data; this reading does not adjudicate between the seats, it describes the framework in which they all stood and its transformation.
 *
 * DIRECTIONALITY LOGIC:
 *   The aristocratic officer corps is the declared beneficiary and the seat that administers the code: it collects deference and the status monopoly, so it sits near the beneficiary end with low d. Challenged gentlemen and duellists' families are the declared targets: they bear the risk and the consequences with constrained or trapped exit, so they sit near the target end with high d. The Crown's law officers are neither declared beneficiary nor victim: they are an institutional rival jurisdiction whose derived directionality comes from its power atom and constrained exit. Reformers and the press are outside the exchange - excluded claimants and an analytical observer. No directionality overrides are authored, because the beneficiary and victim declarations plus exit options already distinguish the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether the honor code was coordination with a cost or extraction with a cover story. Reading it as pure coordination would miss the compelled risk and the class monopoly; reading it as pure extraction would miss the real service it rendered in a state that could not yet adjudicate elite disputes. The contraction reading adds a temporal claim: by the end of the interval the mandate has atrophied. The R5 interview records the founding problem as contested - the Crown's lawyers and legal historians attest it dead for public order, while the officer corps attests it live as a professional-identity problem - and the disappearance verdict is contested for the same reason. No dead-plus-world-rearranges mismatch is authored, because I do not claim a captured zombie: I claim the arrangement has contracted to ceremony.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contraction,
    'Is honor settlement''s decline a contraction of the normative possibility space (this reading), a persistence at the fringe (drop_reading), or an overdetermined effect of several reinforcing mechanisms (composite_reading)?',
    'Compare the three readings'' structural data over the same kernel: if post-1850 duelling is confined to honor-culture adherents without public standing, the drop reading explains the residue; if several mechanisms are independently sufficient, the composite reading; if the practice is unintelligible as legitimate to all parties including its practitioners, the contraction reading.',
    'If drop is right, the constraint retains a live honor population and its suppression stays high; if composite, this reading''s single-mechanism claim overstates the framework transformation and the measured extraction should be shared across mechanisms; if contraction, the residual practice has no normative standing and the constraint''s theater ratio approaches the ceremonial.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contraction, conceptual, 'Committer structure: this story is one reading of kernel honor_settlement_legitimacy, the contraction_reading. The disagreement with the siblings is located at the level of the practice''s thinkability, not at the level of events.').

omega_variable(
    framework_transformation_locus,
    'Which transformation did the work: sentimental and humanitarian sensibility, evangelical moral reform, commercial credit society, the state''s monopoly of violence, the growth of the press, or army regulation?',
    'Trace the vocabulary of anti-duelling argument and the social composition of duellists and jurors across the interval; a mechanism that changes the terms of the argument before it changes the law is upstream.',
    'If the transformation is primarily sensibility, the constraint''s extraction declines from within its own beneficiaries; if primarily state enforcement, the reading collapses toward prohibition and the contraction is an effect of coercion rather than of framework.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(framework_transformation_locus, empirical, 'Which cultural transformation made duelling unthinkable.').

omega_variable(
    suppression_mechanism,
    'Was the code''s suppression structural (ostracism, army discipline, legal exposure) or internalized (shame, honor-identity)?',
    'Post-contraction trajectory: if officers who no longer faced ostracism still felt compelled to answer challenges, the suppression was internalized; if the compulsion faded with the external sanctions, it was structural.',
    'If internalized, the contraction required a change in the self, not merely in the sanctions, and the constraint''s suppression is understated by the external measure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism, empirical, 'Structural versus internalized suppression in the honor code.').

omega_variable(
    honor_coordination_extraction_separability,
    'Is the honor code''s coordination function (dispute settlement, reputation assurance, command certification) separable from its extraction (compelled risk, class monopoly, family cost)?',
    'Natural experiment: assess the institutions that replaced honor settlement - libel law, party management, regimental discipline, professional reputation - for whether they solved the same problems without the mortal risk.',
    'If separable, the code''s extraction was not the price of its coordination and the tangled-rope claim is too generous to it; if inseparable, part of the measured extraction is the cost of coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(honor_coordination_extraction_separability, conceptual, 'Whether honor''s coordination and extraction are structurally separable.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(honor_settlement_legitimacy__contraction_reading, 0, 90).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hono_tr_t0, honor_settlement_legitimacy__contraction_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(hono_tr_t15, honor_settlement_legitimacy__contraction_reading, theater_ratio, 15, 0.2).
narrative_ontology:measurement(hono_tr_t30, honor_settlement_legitimacy__contraction_reading, theater_ratio, 30, 0.26).
narrative_ontology:measurement(hono_tr_t45, honor_settlement_legitimacy__contraction_reading, theater_ratio, 45, 0.34).
narrative_ontology:measurement(hono_tr_t60, honor_settlement_legitimacy__contraction_reading, theater_ratio, 60, 0.42).
narrative_ontology:measurement(hono_tr_t75, honor_settlement_legitimacy__contraction_reading, theater_ratio, 75, 0.49).
narrative_ontology:measurement(hono_tr_t90, honor_settlement_legitimacy__contraction_reading, theater_ratio, 90, 0.55).

% Extraction over time
narrative_ontology:measurement(hono_be_t0, honor_settlement_legitimacy__contraction_reading, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(hono_be_t15, honor_settlement_legitimacy__contraction_reading, base_extractiveness, 15, 0.73).
narrative_ontology:measurement(hono_be_t30, honor_settlement_legitimacy__contraction_reading, base_extractiveness, 30, 0.7).
narrative_ontology:measurement(hono_be_t45, honor_settlement_legitimacy__contraction_reading, base_extractiveness, 45, 0.63).
narrative_ontology:measurement(hono_be_t60, honor_settlement_legitimacy__contraction_reading, base_extractiveness, 60, 0.56).
narrative_ontology:measurement(hono_be_t75, honor_settlement_legitimacy__contraction_reading, base_extractiveness, 75, 0.5).
narrative_ontology:measurement(hono_be_t90, honor_settlement_legitimacy__contraction_reading, base_extractiveness, 90, 0.46).

% Suppression requirement over time
narrative_ontology:measurement(hono_su_t0, honor_settlement_legitimacy__contraction_reading, suppression_requirement, 0, 0.8).
narrative_ontology:measurement(hono_su_t15, honor_settlement_legitimacy__contraction_reading, suppression_requirement, 15, 0.82).
narrative_ontology:measurement(hono_su_t30, honor_settlement_legitimacy__contraction_reading, suppression_requirement, 30, 0.79).
narrative_ontology:measurement(hono_su_t45, honor_settlement_legitimacy__contraction_reading, suppression_requirement, 45, 0.72).
narrative_ontology:measurement(hono_su_t60, honor_settlement_legitimacy__contraction_reading, suppression_requirement, 60, 0.64).
narrative_ontology:measurement(hono_su_t75, honor_settlement_legitimacy__contraction_reading, suppression_requirement, 75, 0.56).
narrative_ontology:measurement(hono_su_t90, honor_settlement_legitimacy__contraction_reading, suppression_requirement, 90, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(honor_settlement_legitimacy__contraction_reading, identity_coordination).
narrative_ontology:affects_constraint(honor_settlement_legitimacy__contraction_reading, honor_settlement_legitimacy__drop_reading).
narrative_ontology:affects_constraint(honor_settlement_legitimacy__contraction_reading, honor_settlement_legitimacy__composite_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the honor_settlement_legitimacy kernel: the same standing arrangement is read three ways (contraction, drop, composite). Each reading carries its own epsilon over the same referent; they are linked, never merged into one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
