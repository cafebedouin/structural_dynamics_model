% ============================================================================
% CONSTRAINT STORY: ai_alignment_commitment__integrated_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-11
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_ai_alignment_commitment__integrated_reading, []).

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
 *   constraint_id: ai_alignment_commitment__integrated_reading
 *   human_readable: Integrated Alignment Commitment (control and justice as non-exclusive)
 *   domain: ai_governance/technology_ethics
 *
 * SUMMARY:
 *   The alignment commitment is the field's shared promise to make advanced
 *   AI systems safe and beneficial. This reading holds that the promise
 *   cannot be discharged by control work alone or by justice work alone:
 *   alignment requires simultaneous attention to both, as non-exclusive. The
 *   arrangement it contests is the institutional split that assigns
 *   'alignment' to engineering-style safety work while routing bias, labor,
 *   consent, and distributional questions into advisory responsible-AI or
 *   policy units. On this reading the split is not neutral specialization: it
 *   allocates the word, the money, and the release gates to one side, and it
 *   leaves present affected communities and future generations bearing costs
 *   that neither side's procedure is built to register. Interval units are
 *   years, t=0 is 2014 and t=12 is 2026.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(ai_alignment_commitment__integrated_reading, 0.62).
domain_priors:suppression_score(ai_alignment_commitment__integrated_reading, 0.55).
domain_priors:theater_ratio(ai_alignment_commitment__integrated_reading, 0.55).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(ai_alignment_commitment__integrated_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(ai_alignment_commitment__integrated_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(ai_alignment_commitment__integrated_reading, theater_ratio, 0.55).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(ai_alignment_commitment__integrated_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(ai_alignment_commitment__integrated_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(ai_alignment_commitment__integrated_reading, tangled_rope).
narrative_ontology:human_readable(ai_alignment_commitment__integrated_reading, "Integrated Alignment Commitment (control and justice as non-exclusive)").
narrative_ontology:topic_domain(ai_alignment_commitment__integrated_reading, "ai_governance/technology_ethics").

domain_priors:requires_active_enforcement(ai_alignment_commitment__integrated_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(ai_alignment_commitment__integrated_reading, '33a6ca26-5582-407f-97fc-dd0465218a11').
narrative_ontology:cs_kernel_codification('33a6ca26-5582-407f-97fc-dd0465218a11', distributed).
narrative_ontology:cs_authority_grounding('33a6ca26-5582-407f-97fc-dd0465218a11', distributed).
narrative_ontology:cs_reading_relation('33a6ca26-5582-407f-97fc-dd0465218a11', ai_alignment_commitment__safety_control_reading, influences).
narrative_ontology:cs_reading_relation('33a6ca26-5582-407f-97fc-dd0465218a11', ai_alignment_commitment__ethics_justice_reading, coexists_with).
narrative_ontology:cs_axiom('33a6ca26-5582-407f-97fc-dd0465218a11', foundational, alignment_requires_joint_control_and_justice).
narrative_ontology:cs_axiom_status(alignment_requires_joint_control_and_justice, holdable).
narrative_ontology:cs_axiom_grounding('33a6ca26-5582-407f-97fc-dd0465218a11', alignment_requires_joint_control_and_justice, instrumental).
narrative_ontology:cs_axiom('33a6ca26-5582-407f-97fc-dd0465218a11', foundational, victim_standing_spans_present_and_future_parties).
narrative_ontology:cs_axiom_status(victim_standing_spans_present_and_future_parties, holdable).
narrative_ontology:cs_axiom_grounding('33a6ca26-5582-407f-97fc-dd0465218a11', victim_standing_spans_present_and_future_parties, deontological).
narrative_ontology:cs_reference_frame('33a6ca26-5582-407f-97fc-dd0465218a11', integrated_control_and_justice_alignment).
narrative_ontology:cs_drift_state('33a6ca26-5582-407f-97fc-dd0465218a11', contemporary_siloed_field, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('33a6ca26-5582-407f-97fc-dd0465218a11', '').
narrative_ontology:cs_kernel_id(ai_alignment_commitment__integrated_reading, ai_alignment_commitment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(ai_alignment_commitment__integrated_reading, frontier_ai_laboratories).
narrative_ontology:constraint_beneficiary(ai_alignment_commitment__integrated_reading, control_oriented_safety_researchers).
narrative_ontology:constraint_beneficiary(ai_alignment_commitment__integrated_reading, alignment_funders).
narrative_ontology:constraint_victim(ai_alignment_commitment__integrated_reading, affected_communities).
narrative_ontology:constraint_victim(ai_alignment_commitment__integrated_reading, future_generations).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(ai_alignment_commitment__integrated_reading, ai_ethics_researchers).
narrative_ontology:constraint_vindicates(ai_alignment_commitment__integrated_reading, alignment_is_a_technical_control_problem).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Own and deploy the frontier models. They organize 'alignment' as an engineering function under safety and security, while fairness, labor, and policy work sits in separate legal-adjacent or responsible-AI units that advise but do not gate releases. They set the vocabulary and the headcount that decide which problems count as technical, and the split lets them present a credible safety story to regulators while continuing to deploy. They bear little of the cost of the fragmentation they administer.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__integrated_reading, frontier_ai_laboratories, agenda_setter,
    institutional, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(ai_alignment_commitment__integrated_reading, frontier_ai_laboratories, beneficiary).

% Work on interpretability, evaluations, red-teaming, and control. They hold the technical prestige of the word 'alignment' because their problems are legible to engineers and to funders. They genuinely solve hard coordination problems (shared benchmarks, threat models, evaluation standards), and the split protects their authority over the term. Their employment is mobile across labs, though the framing they were trained in is less mobile than their jobs.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__integrated_reading, control_oriented_safety_researchers, beneficiary,
    organized, biographical, mobile, global).

% Work on bias, labor, consent, disability, and global inequality in AI, often housed in policy, law, or HCI units. They can produce findings and principles documents but rarely control a release gate; their findings become checklists and disclosures rather than engineering constraints, and their budgets are a fraction of safety budgets. They would object that alignment is being defined without them, but their objections arrive after the architecture is set.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__integrated_reading, ai_ethics_researchers, excluded,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(ai_alignment_commitment__integrated_reading, ai_ethics_researchers, payer).

% Data workers, content moderators, and people subject to deployed systems in credit, hiring, policing, and healthcare. They bear present harms now and have no seat at the tables where alignment is defined. The split routes their concerns into a non-blocking ethics track while the safety track focuses on scenarios in which they are not the primary casualty. They cannot opt out of the systems, and the review bodies that speak about them do not answer to them.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__integrated_reading, affected_communities, payer,
    powerless, immediate, trapped, global).

% Persons who will exist after the decisions at issue. They have no procedural standing in either silo. Both sides claim to speak for them, the control side as existential risk and the ethics side as intergenerational justice, but neither gives them a seat or a veto. They bear whatever is deferred, and they cannot refuse the arrangement.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__integrated_reading, future_generations, payer,
    powerless, civilizational, trapped, universal).

% Philanthropies, corporate safety funds, and public agencies. They fund what reads as urgent and legible, which is catastrophic risk and capability evaluation. Their grant categories reproduce the split, and they collect reputational credit for supporting alignment without having to adjudicate between the two programs. They are mobile across causes, and the field's framing follows their portfolio.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__integrated_reading, alignment_funders, beneficiary,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(ai_alignment_commitment__integrated_reading, alignment_funders, agenda_setter).

% Take testimony and read laboratory safety policies. They depend on the vocabulary the labs supply and generally lack the capacity to evaluate either control or justice claims on their merits. They can impose disclosure or evaluation requirements, which changes the enforcement surface without changing the split.
narrative_ontology:constraint_stakeholder(ai_alignment_commitment__integrated_reading, ai_governance_regulators, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(ai_alignment_commitment__integrated_reading, frontier_ai_laboratories).
narrative_ontology:fixing_cost_class(ai_alignment_commitment__integrated_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a working division of research labor across genuinely distinct problem classes (interpretability and control; bias, labor, and consent), with shared benchmarks, threat models, and evaluation standards, in a field where no single researcher can master every method.
% TRANSFER_FUNCTION: Moves money, headcount, prestige, and the authority to define the word 'alignment' toward control-oriented safety work and the laboratories that host it, and away from justice-oriented work and the communities bearing present harms. It also transfers moral burden forward, assigning future generations costs they had no part in choosing and no procedure to refuse.
% ABSENT_VOICES: Present affected communities (data workers, moderators, people subject to deployed systems) and future generations have no seat in the bodies that define alignment; where they appear it is through proxies who are not accountable to them. Justice-oriented researchers are seated but do not gate. They would object that the split converts their harms into non-binding documents.
% DISAPPEARANCE_RATIONALE: If the split vanished overnight, laboratory org charts, funding categories, conference tracks, hiring ladders, the responsible-AI compliance industry, and the vocabulary regulators use would all have to reorganize, and each lab would have to decide which findings gate releases. The technical work would continue, but the allocation of the term and of release authority would not.
% FOUNDING_PROBLEM: A young field needed a division of labor: near-term social harm and long-term control risk require different methods, different evidence standards, and different literatures, and no single researcher could hold both.
% FOUNDING_PROBLEM_CORROBORATION: Laboratory safety teams and safety funders attest the problem is still live, citing depth requirements and the different expertise involved. Justice-oriented researchers, affected-community advocates, and science-and-technology-studies scholarship outside the beneficiary set attest that the division is now maintained by funding categories and prestige rather than by the problem, and that cross-training is feasible at current field size. No party outside the benefiting set attests that the split is necessary in its current form.
narrative_ontology:disappearance_verdict(ai_alignment_commitment__integrated_reading, world_rearranges).
narrative_ontology:founding_problem_status(ai_alignment_commitment__integrated_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(ai_alignment_commitment__integrated_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(ai_alignment_commitment__integrated_reading, 'none', 1).
narrative_ontology:epsilon_provenance(ai_alignment_commitment__integrated_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(ai_alignment_commitment__integrated_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(ai_alignment_commitment__integrated_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(ai_alignment_commitment__integrated_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.62: the split converts scarce interdisciplinary capacity into two non-communicating pipelines and routes findings from one into non-binding documents, so effort is captured rather than destroyed. Suppression 0.55: alternatives are suppressed by funding categories, publication norms, hiring ladders, and the 'not technical' label rather than by force. Theater 0.55: principles documents, ethics review boards, and safety commitments that do not gate releases are performative maintenance of the arrangement. Accessibility collapse 0.45: integrated work exists and is visible, but it is career-costly rather than foreclosed. Resistance 0.55: justice advocates and control researchers resist the framing for opposite reasons. All metrics share one time grid (t = 0, 2, 4, 6, 8, 10, 12) so no metric's end-state value is substituted into an earlier row; the rising series trace institutionalization, as growing budgets carried the allocation asymmetry and the compliance apparatus with them. Claimed type and metrics are authored independently: the claim is tangled_rope, and the engine decides certification from the structural data.
 *
 * PERSPECTIVAL GAP:
 *   From the laboratory seat the split is responsible specialization: safety gets engineering rigor and ethics gets policy channels. From affected communities it is a machine that converts their harms into non-binding documents. From control-oriented researchers it is the only framing that keeps the work honest against vague normative demands. From ethics researchers it is a structure that lets their findings be cited without being obeyed. The engine computes per-seat classifications from power, exit, and the beneficiary/victim declarations; the authored claim does not adjudicate between these seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit near the beneficiary end: frontier laboratories (institutional, mobile) collect deployment legitimacy; control-oriented safety researchers (organized, mobile) collect the technical definition and the resources that follow it; funders collect reputational credit at low cost. Victims sit near the target end: affected communities (powerless, trapped) bear present harms, and future generations (powerless, trapped) bear deferred harms with no procedure to refuse them. Ethics researchers appear in neither array, so the derivation would place them near symmetric; the moderate override to d = 0.6 records that the split structurally de-powers their findings even though they are employed by it and sometimes benefit from it.
 *
 * MANDATROPHY ANALYSIS:
 *   The arrangement's mandate was a division of labor for a small field with scarce interdisciplinary expertise. It persists through institutional inertia: funding categories, conference tracks, and org charts reproduce the split even where the original rationale no longer binds, and cross-training is feasible at current field size. A piton reading is tempting, since the arrangement looks like theater nobody defends. But there are concentrated beneficiaries (laboratories, control-oriented researchers, funders), so this is not a piton: the mandate is atrophied while the extraction is live. Declaring the victims prevents mislabeling a genuinely coordinating structure as pure extraction, and declaring the beneficiaries prevents mislabeling it as inert.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This story is one reading of the ai_alignment_commitment kernel. Where exactly do the readings disagree structurally?',
    'Compare this story''s structural elements against the sibling readings: the victim set (this reading spans present marginalized populations and future humanity), the extractiveness referent (this reading assesses the siloed arrangement, not AI deployment as such nor loss of control as such), and the coordination function (this reading treats control and justice as one problem class).',
    'If the disagreement is located only in the victim set, the readings coexist as scope disputes over a shared constraint; if it is located in the extractiveness referent, they are different constraints generated from the same label and the kernel is a family rather than a single commitment.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Locates the sibling-reading disagreement for the integrated reading.').

omega_variable(
    integration_vs_enumeration,
    'Does ''simultaneous attention'' mean genuine methodological integration of control and justice work, or merely running both programs in parallel with separate staff?',
    'Track whether any justice-derived finding has ever blocked or altered a deployment decision, versus being appended after a safety sign-off; compare integrated teams against parallel silos on both control and justice outcomes.',
    'If it is enumeration, the coordination function claimed by this reading is largely rhetorical and the arrangement sits closer to pure extraction; if genuine integration is possible, much of the measured extraction is the cost of a genuinely hard problem.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(integration_vs_enumeration, empirical, 'Whether integration is substantive or merely additive.').

omega_variable(
    future_generations_standing,
    'Can future generations count as victims in the same structural sense as present affected communities, given that no feedback from them can ever enter the procedure?',
    'Examine whether any institution treats future interests as a blocking constraint rather than a rhetorical topos, and whether the directionality derived for the future_generations seat changes any classification outcome when that seat is removed.',
    'If not, this reading''s dual victim set collapses into the present-only victim set of the ethics_justice_reading and the readings converge on the justice axis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(future_generations_standing, conceptual, 'Whether future humanity is a structurally comparable victim seat.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression of justice-oriented alignment work structural (funding lines, release gates, hiring) or internalized (researchers self-censor as ''not technical'')?',
    'Post-removal trajectory: if justice findings still fail to gate releases after funding and org-chart barriers are removed, the suppression is internalized in the field''s professional identity.',
    'If internalized, the effective suppression is higher than the structural measure suggests: the split would reproduce itself even under integrated budgets.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural versus internalized suppression of justice work.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(ai_alignment_commitment__integrated_reading, 0, 12).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(ai_a_tr_t0, ai_alignment_commitment__integrated_reading, theater_ratio, 0, 0.25).
narrative_ontology:measurement_basis(ai_a_tr_t0, observed).
narrative_ontology:measurement(ai_a_tr_t2, ai_alignment_commitment__integrated_reading, theater_ratio, 2, 0.3).
narrative_ontology:measurement_basis(ai_a_tr_t2, observed).
narrative_ontology:measurement(ai_a_tr_t4, ai_alignment_commitment__integrated_reading, theater_ratio, 4, 0.35).
narrative_ontology:measurement_basis(ai_a_tr_t4, observed).
narrative_ontology:measurement(ai_a_tr_t6, ai_alignment_commitment__integrated_reading, theater_ratio, 6, 0.4).
narrative_ontology:measurement_basis(ai_a_tr_t6, observed).
narrative_ontology:measurement(ai_a_tr_t8, ai_alignment_commitment__integrated_reading, theater_ratio, 8, 0.45).
narrative_ontology:measurement_basis(ai_a_tr_t8, observed).
narrative_ontology:measurement(ai_a_tr_t10, ai_alignment_commitment__integrated_reading, theater_ratio, 10, 0.5).
narrative_ontology:measurement_basis(ai_a_tr_t10, observed).
narrative_ontology:measurement(ai_a_tr_t12, ai_alignment_commitment__integrated_reading, theater_ratio, 12, 0.55).
narrative_ontology:measurement_basis(ai_a_tr_t12, observed).

% Extraction over time
narrative_ontology:measurement(ai_a_be_t0, ai_alignment_commitment__integrated_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement_basis(ai_a_be_t0, observed).
narrative_ontology:measurement(ai_a_be_t2, ai_alignment_commitment__integrated_reading, base_extractiveness, 2, 0.4).
narrative_ontology:measurement_basis(ai_a_be_t2, observed).
narrative_ontology:measurement(ai_a_be_t4, ai_alignment_commitment__integrated_reading, base_extractiveness, 4, 0.45).
narrative_ontology:measurement_basis(ai_a_be_t4, observed).
narrative_ontology:measurement(ai_a_be_t6, ai_alignment_commitment__integrated_reading, base_extractiveness, 6, 0.51).
narrative_ontology:measurement_basis(ai_a_be_t6, observed).
narrative_ontology:measurement(ai_a_be_t8, ai_alignment_commitment__integrated_reading, base_extractiveness, 8, 0.55).
narrative_ontology:measurement_basis(ai_a_be_t8, observed).
narrative_ontology:measurement(ai_a_be_t10, ai_alignment_commitment__integrated_reading, base_extractiveness, 10, 0.59).
narrative_ontology:measurement_basis(ai_a_be_t10, observed).
narrative_ontology:measurement(ai_a_be_t12, ai_alignment_commitment__integrated_reading, base_extractiveness, 12, 0.62).
narrative_ontology:measurement_basis(ai_a_be_t12, observed).

% Suppression requirement over time
narrative_ontology:measurement(ai_a_su_t0, ai_alignment_commitment__integrated_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement_basis(ai_a_su_t0, observed).
narrative_ontology:measurement(ai_a_su_t2, ai_alignment_commitment__integrated_reading, suppression_requirement, 2, 0.34).
narrative_ontology:measurement_basis(ai_a_su_t2, observed).
narrative_ontology:measurement(ai_a_su_t4, ai_alignment_commitment__integrated_reading, suppression_requirement, 4, 0.39).
narrative_ontology:measurement_basis(ai_a_su_t4, observed).
narrative_ontology:measurement(ai_a_su_t6, ai_alignment_commitment__integrated_reading, suppression_requirement, 6, 0.44).
narrative_ontology:measurement_basis(ai_a_su_t6, observed).
narrative_ontology:measurement(ai_a_su_t8, ai_alignment_commitment__integrated_reading, suppression_requirement, 8, 0.48).
narrative_ontology:measurement_basis(ai_a_su_t8, observed).
narrative_ontology:measurement(ai_a_su_t10, ai_alignment_commitment__integrated_reading, suppression_requirement, 10, 0.52).
narrative_ontology:measurement_basis(ai_a_su_t10, observed).
narrative_ontology:measurement(ai_a_su_t12, ai_alignment_commitment__integrated_reading, suppression_requirement, 12, 0.55).
narrative_ontology:measurement_basis(ai_a_su_t12, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(ai_alignment_commitment__integrated_reading, resource_allocation).
narrative_ontology:affects_constraint(ai_alignment_commitment__integrated_reading, ai_alignment_commitment__safety_control_reading).
narrative_ontology:affects_constraint(ai_alignment_commitment__integrated_reading, ai_alignment_commitment__ethics_justice_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the ai_alignment_commitment constraint family. The kernel is a single persisting commitment read three ways: safety_control_reading (alignment = preventing catastrophic loss of control), ethics_justice_reading (alignment = preventing reproduction of social bias and present harm), and integrated_reading (this story: alignment requires both, non-exclusively). Each reading has its own epsilon referent and victim set, and they are linked rather than merged because changing the observable used to evaluate one changes its epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(ai_alignment_commitment__integrated_reading, moderate, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
