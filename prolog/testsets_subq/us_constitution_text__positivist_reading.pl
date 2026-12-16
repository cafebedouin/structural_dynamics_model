% ============================================================================
% CONSTRAINT STORY: us_constitution_text__positivist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_text__positivist_reading, []).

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
 *   constraint_id: us_constitution_text__positivist_reading
 *   human_readable: Source-Validity Rule of Recognition (Article V Enactment Chain)
 *   domain: constitutional_law/legal_philosophy
 *
 * SUMMARY:
 *   The positivist reading holds that a constitutional provision is
 *   authoritative because of how it came to be, not because of what it says
 *   or what it was originally meant: validity runs through the Article V
 *   enactment chain (proposal by two-thirds of Congress or a national
 *   convention; ratification by three-fourths of the states) and through the
 *   institutional hierarchy that applies enacted text. On this reading judges
 *   are bound by source-validity rather than outcome-validity, and the formal
 *   amendment process is the only legitimate revision channel. The
 *   arrangement genuinely coordinates: one impersonal criterion for supreme
 *   law lets branches, states, courts, and private parties settle disputes
 *   without litigating each other's moral premises. It also distributes: the
 *   supermajority threshold gives an amendment-blocking minority a durable
 *   veto, and claimants whose substantive claims lack enacted form bear the
 *   cost of that stability. This file is one reading of the
 *   us_constitution_text kernel; the sibling readings locate the determinacy
 *   of meaning at ratification (originalist) or at contemporary application
 *   (living), and are separate constraints linked through the network
 *   section.
 *
 * KEY AGENTS:
 *   - apex_constitutional_court: administers the recognition rule and collects institutional finality (institutional/constrained)
 *   - article_v_amending_supermajorities: holds the formal revision channel (institutional/arbitrage)
 *   - small_population_ratifying_states: structural veto over amendment (organized/arbitrage)
 *   - reliance_parties_under_settled_rules: collects predictability (organized/mobile)
 *   - claimants_lacking_formal_enactment: bears the cost of the stability (powerless/constrained)
 *   - moral_reading_jurists: excluded from the recognition rule (organized/constrained)
 *   - comparative_constitutional_scholar: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_text__positivist_reading, 0.56).
domain_priors:suppression_score(us_constitution_text__positivist_reading, 0.58).
domain_priors:theater_ratio(us_constitution_text__positivist_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_text__positivist_reading, extractiveness, 0.56).
narrative_ontology:constraint_metric(us_constitution_text__positivist_reading, suppression_requirement, 0.58).
narrative_ontology:constraint_metric(us_constitution_text__positivist_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_text__positivist_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(us_constitution_text__positivist_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_text__positivist_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_text__positivist_reading, "Source-Validity Rule of Recognition (Article V Enactment Chain)").
narrative_ontology:topic_domain(us_constitution_text__positivist_reading, "constitutional_law/legal_philosophy").

domain_priors:requires_active_enforcement(us_constitution_text__positivist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_text__positivist_reading, 'b470743c-8455-4d82-9c42-4a40fe90975b').
narrative_ontology:cs_kernel_codification('b470743c-8455-4d82-9c42-4a40fe90975b', fixed_text).
narrative_ontology:cs_authority_grounding('b470743c-8455-4d82-9c42-4a40fe90975b', lineage).
narrative_ontology:cs_interpretation_layer_present('b470743c-8455-4d82-9c42-4a40fe90975b').
narrative_ontology:cs_reading_relation('b470743c-8455-4d82-9c42-4a40fe90975b', us_constitution_text__originalist_reading, coexists_with).
narrative_ontology:cs_reading_relation('b470743c-8455-4d82-9c42-4a40fe90975b', us_constitution_text__living_constitutionalist_reading, influences).
narrative_ontology:cs_axiom('b470743c-8455-4d82-9c42-4a40fe90975b', foundational, source_validity_sole_criterion).
narrative_ontology:cs_axiom_status(source_validity_sole_criterion, holdable).
narrative_ontology:cs_axiom_grounding('b470743c-8455-4d82-9c42-4a40fe90975b', source_validity_sole_criterion, conventional).
narrative_ontology:cs_axiom('b470743c-8455-4d82-9c42-4a40fe90975b', foundational, article_v_exclusive_revision_channel).
narrative_ontology:cs_axiom_status(article_v_exclusive_revision_channel, holdable).
narrative_ontology:cs_axiom_grounding('b470743c-8455-4d82-9c42-4a40fe90975b', article_v_exclusive_revision_channel, conventional).
narrative_ontology:cs_axiom('b470743c-8455-4d82-9c42-4a40fe90975b', secondary, judicial_duty_to_apply_enacted_text).
narrative_ontology:cs_axiom_status(judicial_duty_to_apply_enacted_text, holdable).
narrative_ontology:cs_axiom_grounding('b470743c-8455-4d82-9c42-4a40fe90975b', judicial_duty_to_apply_enacted_text, deontological).
narrative_ontology:cs_reference_frame('b470743c-8455-4d82-9c42-4a40fe90975b', article_v_enactment_chain).
narrative_ontology:cs_drift_state('b470743c-8455-4d82-9c42-4a40fe90975b', contemporary_interpretive_pluralism, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b470743c-8455-4d82-9c42-4a40fe90975b', '').
narrative_ontology:cs_kernel_id(us_constitution_text__positivist_reading, us_constitution_text).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_text__positivist_reading, apex_constitutional_court).
narrative_ontology:constraint_beneficiary(us_constitution_text__positivist_reading, article_v_amending_supermajorities).
narrative_ontology:constraint_beneficiary(us_constitution_text__positivist_reading, small_population_ratifying_states).
narrative_ontology:constraint_beneficiary(us_constitution_text__positivist_reading, reliance_parties_under_settled_rules).
narrative_ontology:constraint_victim(us_constitution_text__positivist_reading, claimants_lacking_formal_enactment).
narrative_ontology:constraint_vindicates(us_constitution_text__positivist_reading, source_validity_thesis).
narrative_ontology:constraint_vindicates(us_constitution_text__positivist_reading, rule_of_recognition_legality).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decides what counts as supreme law by tracing a provision to its enactment and by declining to treat moral content or founding-era intent as independent grounds of validity. Its authority rests on the claim that it applies the enacted text rather than its own preferences, which also binds it: it cannot openly update the text, so change must run through the amendment channel or through increasingly strained readings. Collects institutional finality from the arrangement; bears the cost of deciding under a criterion it did not write.
narrative_ontology:constraint_stakeholder(us_constitution_text__positivist_reading, apex_constitutional_court, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_text__positivist_reading, apex_constitutional_court, beneficiary).

% The two-thirds congressional (or convention) proposal and three-fourths state ratification bodies that hold the only formal revision channel. Their enactments are authoritative by construction, and they can change the constraint's content without any court's permission. In practice they rarely act: the threshold is high enough that most proposed revisions die, so the seat's power is as much the power to leave the text alone as to change it.
narrative_ontology:constraint_stakeholder(us_constitution_text__positivist_reading, article_v_amending_supermajorities, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(us_constitution_text__positivist_reading, article_v_amending_supermajorities, beneficiary).

% State legislatures with small populations whose ratification is arithmetically required, since the threshold counts states rather than people. They can block an amendment supported by a large majority of the national population, and can trade that blocking power for concessions. They carry the constraint lightly: their position inside it is a veto, not a burden.
narrative_ontology:constraint_stakeholder(us_constitution_text__positivist_reading, small_population_ratifying_states, beneficiary,
    organized, generational, arbitrage, national).

% Firms, property holders, creditors, and ordinary transacting parties who plan against settled constitutional meaning. Predictability is the good they collect: they need to know what counts as law, not which moral theory is correct. They can rearrange their affairs, but the value of those affairs depends on the recognition rule staying put.
narrative_ontology:constraint_stakeholder(us_constitution_text__positivist_reading, reliance_parties_under_settled_rules, beneficiary,
    organized, biographical, mobile, national).

% Litigants who bring constitutional claims with real substantive weight but no enacted basis: asserted rights not traceable to the text, or claims defeated by an amendment they cannot obtain. The merits are reached only after a prior question they usually cannot answer. Their options are to persuade a court that the text already contains their claim, to wait on a supermajority they cannot assemble, or to leave the forum. They bear the cost of the arrangement's stability.
narrative_ontology:constraint_stakeholder(us_constitution_text__positivist_reading, claimants_lacking_formal_enactment, payer,
    powerless, biographical, constrained, national).

% Judges and scholars who hold that moral content or contemporary meaning is itself a criterion of constitutional validity. They are inside the profession but outside the recognition rule: their arguments are heard, cited, and rarely dispositive as grounds. Their presence marks where the arrangement's excluded alternatives live.
narrative_ontology:constraint_stakeholder(us_constitution_text__positivist_reading, moral_reading_jurists, excluded,
    organized, generational, constrained, national).

% Studies recognition rules across constitutional systems, comparing revision thresholds, amendment rates, and the distribution of blocking power. Neither collects from nor pays to this constraint; observes the structure from outside it.
narrative_ontology:constraint_stakeholder(us_constitution_text__positivist_reading, comparative_constitutional_scholar, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_text__positivist_reading, apex_constitutional_court).
narrative_ontology:fixing_cost_class(us_constitution_text__positivist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a shared, impersonal criterion for what counts as supreme law: a provision is authoritative when it was enacted through the Article V chain. Coordinate branches, states, courts, and private parties can then settle disputes by reference to enacted text rather than by contesting one another's moral or historical premises.
% TRANSFER_FUNCTION: Moves final authority over constitutional change from courts and moral argument into the Article V supermajority machinery. In operation it transfers the cost of unrealized justice claims onto litigants who cannot command a supermajority, while securing for those who can block ratification a durable veto over change.
% ABSENT_VOICES: Claimants whose substantive claims lack an enacted basis; jurists who hold that moral content is itself a validity criterion; and the residents of territories and the disenfranchised populations historically excluded from ratifying majorities. They would argue that a rule which calls itself neutral about content is not neutral about whose content gets enacted.
% DISAPPEARANCE_RATIONALE: Without the source-validity criterion no branch would have an agreed answer to what counts as supreme law. Courts, legislatures, and states would litigate the criterion itself in every case, and the amendment machinery's authority would be contested rather than presumed. The stability currently collected by reliance parties and by the Court would be redistributed to whoever could command the strongest moral or historical argument in the moment.
% FOUNDING_PROBLEM: How to constitute a supreme law binding on states and coordinate branches whose authority rested on neither royal prerogative nor the personal moral authority of its drafters, and how to make that law revisable without revolution.
% FOUNDING_PROBLEM_CORROBORATION: The Court's citation practice and the continued use of the amendment machinery attest that the founding problem is live. Legal historians and comparative constitutional scholars, from outside the benefiting set, attest that the 1787 settlement merged source-validity with natural-law argument rather than adopting the positivist reading alone, and that the problem is now partly one of distributing revision power. Living-constitutionalist jurists dispute the status. No party outside the beneficiaries attests that the arrangement solves only the original problem.
narrative_ontology:disappearance_verdict(us_constitution_text__positivist_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_text__positivist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_text__positivist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_text__positivist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_text__positivist_reading, 0.56, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_text__positivist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(us_constitution_text__positivist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(us_constitution_text__positivist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.56: source-validity is a real coordination achievement, but it is not costless. The revision channel is a supermajority channel, so the cost of constitutional change falls on whoever cannot assemble one, and the merits of a claim are reached only after a formal question. Suppression 0.58: the constraint does not coerce by violence, it excludes by criterion. Courts decline to treat moral content as an independent ground of validity, and the professional sanction against result-oriented reasoning is real, though softer than the suppression figures of a coercive constraint. Accessibility collapse 0.58: alternatives are not destroyed. Moral-reading and natural-law accounts stay live in scholarship and at the margins of practice, and Article V is itself an escape hatch, expensive but open. Resistance 0.55: organized and persistent, from living constitutionalists, natural lawyers, critical scholars, and from every claimant defeated on formal grounds. Theater 0.30: the citation ritual has a performative component, since the operative grounds of decision are sometimes narrower than the recited ones, but the constraint mostly does what it says. All three series share one time grid (0, 45, 90, 135, 180, 235) so no metric is backfilled from its endpoint. Suppression requirement is tracked because the enforcement apparatus genuinely hardened over the interval: from a sparse practice of constitutional review to a routine doctrinal machinery of justiciability, standing, and remedial limits that filters claims before the merits.
 *
 * PERSPECTIVAL GAP:
 *   From the Court's seat the arrangement is the precondition of principled adjudication, the thing that distinguishes applying law from imposing preference. From the claimant's seat the same arrangement resolves the merits by asking a prior question the claimant cannot answer, so that the more novel the injustice, the more certainly the claim is dismissed without a hearing on it. From the ratifying state's seat it is a federalism protection; from the excluded jurist's seat it is a contested criterion of validity presented in the grammar of neutrality. The engine computes these divergences from the declared structure; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   Declared beneficiaries are the Court (institutional authority grounded in source rather than content), the amending supermajorities (whose enactments are authoritative by construction), small-population ratifying states (a structural veto disproportionate to population), and reliance parties (settled expectations). Declared victim is the claimant class (powerless, constrained exit), which pays the arrangement's stability cost. The reliance parties' mobile exit separates them from the small states' arbitrage position even though both hold organized power, and the claimants' constrained exit separates them from the excluded jurists, who are neither declared beneficiaries nor victims and therefore take the engine's canonical directionality fallback rather than a derived one.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two misreadings. A pure extraction reading would misdescribe the arrangement: a shared criterion of validity is a genuine collective-action solution, and nobody is forced by violence to accept that a ratified text is law. A pure coordination reading would misdescribe the distribution: the same rule that settles what law is determines who can change it, and the supermajority threshold converts a coordination device into a veto. The tangled-rope reading holds both at once. Enforcement is active, since courts must apply the rule and must refuse alternatives; beneficiaries and payers are separately identifiable; and the same structure produces both the coordination and the extraction. The mandate question is whether the founding function is still live, which the R5 interview records as contested rather than dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    enactment_authority_vs_contested_legitimacy,
    'Is the source-validity criterion a genuine coordination achievement, or a constructed constraint that concentrates revision power in the amendment-blocking minority?',
    'Compare amendment rates and blocked-amendment histories across constitutional systems with different revision thresholds, and measure whose preferred policies survive as unamendable.',
    'If it concentrates power, the beneficiary set should be extended to status-quo incumbents and extractiveness raised. If it genuinely coordinates, the measured extraction is the price of a shared rule rather than a rent.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enactment_authority_vs_contested_legitimacy, empirical, 'Whether the recognition rule coordinates or concentrates revision power.').

omega_variable(
    moral_content_residuality,
    'Does the positivist reading actually exclude moral content from adjudication, or does moral judgment re-enter wherever the enacted text is underdetermined?',
    'Code judicial decisions for the recited grounds versus the operative grounds of decision, and examine how textually open provisions are actually resolved.',
    'If moral content is ineliminable, the distance between this reading and the living reading narrows considerably, and part of the measured suppression is the suppression of an honest description rather than of a practice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(moral_content_residuality, conceptual, 'Whether source-validity can exclude content-based reasoning in practice.').

omega_variable(
    kernel_reading_identity,
    'This constraint is one reading of the kernel us_constitution_text. What would a sibling reading change structurally?',
    'Generate the sibling readings as separate constraints (us_constitution_text__originalist_reading, us_constitution_text__living_constitutionalist_reading) and compare beneficiary sets, victim sets, and extractiveness.',
    'The readings differ on where constitutional determinacy is located: in the enacting act (this reading), in original public understanding, or in contemporary application. The originalist reading would shift the beneficiary set toward actors able to marshal historical evidence; the living reading would shift it toward contemporary governing coalitions and toward claimants whose claims track present moral consensus.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_identity, conceptual, 'Kernel-reading identity: positivist reading of us_constitution_text.').

omega_variable(
    amendment_threshold_distribution,
    'Does Article V''s supermajority requirement protect federalism and deliberation, or does it hand a small-population minority a permanent veto?',
    'Measure the population share needed to block ratification, and compare the policy content of enacted amendments against repeatedly proposed and repeatedly defeated ones.',
    'If the veto is systematically held by a small minority, the claimant class''s extraction is structural rather than incidental, and the reading tilts toward the extraction pole from the claimant''s seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(amendment_threshold_distribution, empirical, 'Whether the revision threshold protects deliberation or entrenches a minority veto.').

omega_variable(
    gain_accrual_locus,
    'Do the arrangement''s gains accrue to the Court as interpretive finality, to the amendment-blocking minority as status-quo entrenchment, or diffusely to reliance parties?',
    'Trace who actually gains from defeated claims: jurisdictional authority, entrenched policy, or settled expectations, across a sample of blocked and decided constitutional disputes.',
    'A different accrual seat would change the receipt reading from captured toward diffuse, and would shift which seat the extraction is understood to serve.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(gain_accrual_locus, empirical, 'Where the arrangement''s extraction actually accrues.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_text__positivist_reading, 0, 235).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t0, us_constitution_text__positivist_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(us_c_tr_t45, us_constitution_text__positivist_reading, theater_ratio, 45, 0.2).
narrative_ontology:measurement(us_c_tr_t90, us_constitution_text__positivist_reading, theater_ratio, 90, 0.24).
narrative_ontology:measurement(us_c_tr_t135, us_constitution_text__positivist_reading, theater_ratio, 135, 0.27).
narrative_ontology:measurement(us_c_tr_t180, us_constitution_text__positivist_reading, theater_ratio, 180, 0.29).
narrative_ontology:measurement(us_c_tr_t235, us_constitution_text__positivist_reading, theater_ratio, 235, 0.3).

% Extraction over time
narrative_ontology:measurement(us_c_be_t0, us_constitution_text__positivist_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(us_c_be_t45, us_constitution_text__positivist_reading, base_extractiveness, 45, 0.38).
narrative_ontology:measurement(us_c_be_t90, us_constitution_text__positivist_reading, base_extractiveness, 90, 0.46).
narrative_ontology:measurement(us_c_be_t135, us_constitution_text__positivist_reading, base_extractiveness, 135, 0.5).
narrative_ontology:measurement(us_c_be_t180, us_constitution_text__positivist_reading, base_extractiveness, 180, 0.53).
narrative_ontology:measurement(us_c_be_t235, us_constitution_text__positivist_reading, base_extractiveness, 235, 0.56).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t0, us_constitution_text__positivist_reading, suppression_requirement, 0, 0.22).
narrative_ontology:measurement(us_c_su_t45, us_constitution_text__positivist_reading, suppression_requirement, 45, 0.32).
narrative_ontology:measurement(us_c_su_t90, us_constitution_text__positivist_reading, suppression_requirement, 90, 0.44).
narrative_ontology:measurement(us_c_su_t135, us_constitution_text__positivist_reading, suppression_requirement, 135, 0.5).
narrative_ontology:measurement(us_c_su_t180, us_constitution_text__positivist_reading, suppression_requirement, 180, 0.55).
narrative_ontology:measurement(us_c_su_t235, us_constitution_text__positivist_reading, suppression_requirement, 235, 0.58).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_text__positivist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_text__positivist_reading, us_constitution_text__originalist_reading).
narrative_ontology:affects_constraint(us_constitution_text__positivist_reading, us_constitution_text__living_constitutionalist_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the us_constitution_text kernel. This positivist reading sets the validity criterion that the sibling readings must operate within: it asks where authority comes from, while originalism and living constitutionalism ask where meaning comes from. The readings have different beneficiary structures and different extractiveness profiles and are therefore separate constraints, not one constraint viewed from several angles. This reading influences the siblings without foreclosing either, since both can accept source-validity while disagreeing about interpretation.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
