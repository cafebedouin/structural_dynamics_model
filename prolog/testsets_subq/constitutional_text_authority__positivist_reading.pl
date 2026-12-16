% ============================================================================
% CONSTRAINT STORY: constitutional_text_authority__positivist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-01
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_text_authority__positivist_reading, []).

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
 *   constraint_id: constitutional_text_authority__positivist_reading
 *   human_readable: Source-Based Constitutional Validity (Positivist Reading)
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   This constraint is the positivist reading of constitutional text
 *   authority: a constitutional norm is authoritative because it was enacted
 *   through recognized procedures by recognized institutions, and its moral
 *   content is not a condition of its validity. The law/morality distinction
 *   is maintained: moral argument may inform legislation and even
 *   interpretation, but it neither confers nor removes constitutional
 *   validity. The standing arrangement is the constitutional order's
 *   source-based validity criteria as administered by courts, staffed by the
 *   legal profession, relied on by enacting majorities, and borne by
 *   claimants whose grievances have no textual anchor. The claimed type and
 *   the metrics are authored independently: the reading genuinely coordinates
 *   (law is identifiable without moral consensus) and genuinely concentrates
 *   authority in the institutions that administer the criteria.
 *
 * KEY AGENTS:
 *   - constitutional_court: agenda setter and dual beneficiary (institutional/constrained) â administers the validity criteria and is constituted by them
 *   - legal_profession: beneficiary (organized/constrained) â holds the monopoly on source-based argument
 *   - legislative_majorities: beneficiary (organized/mobile) â enactments receive authority from pedigree rather than merit
 *   - moral_claimants_without_textual_anchor: payer (moderate/constrained) â bear the cost of the moral/legal boundary as unavailable remedies
 *   - historically_disenfranchised_groups: payer (powerless/trapped) â were absent from enacting coalitions; the pedigree criterion ratifies the resulting text
 *   - indigenous_legal_orders: excluded (organized/constrained) â their law is not enacted in the recognized form
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_text_authority__positivist_reading, 0.42).
domain_priors:suppression_score(constitutional_text_authority__positivist_reading, 0.35).
domain_priors:theater_ratio(constitutional_text_authority__positivist_reading, 0.18).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_text_authority__positivist_reading, extractiveness, 0.42).
narrative_ontology:constraint_metric(constitutional_text_authority__positivist_reading, suppression_requirement, 0.35).
narrative_ontology:constraint_metric(constitutional_text_authority__positivist_reading, theater_ratio, 0.18).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_text_authority__positivist_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(constitutional_text_authority__positivist_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_text_authority__positivist_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_text_authority__positivist_reading, "Source-Based Constitutional Validity (Positivist Reading)").
narrative_ontology:topic_domain(constitutional_text_authority__positivist_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(constitutional_text_authority__positivist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_text_authority__positivist_reading, 'fab11a43-94c9-4e36-872c-f3394db35a61').
narrative_ontology:cs_kernel_codification('fab11a43-94c9-4e36-872c-f3394db35a61', formalized).
narrative_ontology:cs_authority_grounding('fab11a43-94c9-4e36-872c-f3394db35a61', practice).
narrative_ontology:cs_interpretation_layer_present('fab11a43-94c9-4e36-872c-f3394db35a61').
narrative_ontology:cs_reading_relation('fab11a43-94c9-4e36-872c-f3394db35a61', constitutional_text_authority__originalist_reading, influences).
narrative_ontology:cs_reading_relation('fab11a43-94c9-4e36-872c-f3394db35a61', constitutional_text_authority__living_constitutionalist_reading, forecloses).
narrative_ontology:cs_axiom('fab11a43-94c9-4e36-872c-f3394db35a61', foundational, social_source_thesis).
narrative_ontology:cs_axiom_status(social_source_thesis, holdable).
narrative_ontology:cs_axiom_grounding('fab11a43-94c9-4e36-872c-f3394db35a61', social_source_thesis, conventional).
narrative_ontology:cs_axiom('fab11a43-94c9-4e36-872c-f3394db35a61', secondary, coordination_under_moral_disagreement).
narrative_ontology:cs_axiom_status(coordination_under_moral_disagreement, holdable).
narrative_ontology:cs_axiom_grounding('fab11a43-94c9-4e36-872c-f3394db35a61', coordination_under_moral_disagreement, instrumental).
narrative_ontology:cs_reference_frame('fab11a43-94c9-4e36-872c-f3394db35a61', enacted_rule_of_recognition).
narrative_ontology:cs_drift_state('fab11a43-94c9-4e36-872c-f3394db35a61', contemporary_rights_jurisprudence, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('fab11a43-94c9-4e36-872c-f3394db35a61', '').
narrative_ontology:cs_kernel_id(constitutional_text_authority__positivist_reading, constitutional_text_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_text_authority__positivist_reading, constitutional_court).
narrative_ontology:constraint_beneficiary(constitutional_text_authority__positivist_reading, legal_profession).
narrative_ontology:constraint_beneficiary(constitutional_text_authority__positivist_reading, legislative_majorities).
narrative_ontology:constraint_victim(constitutional_text_authority__positivist_reading, moral_claimants_without_textual_anchor).
narrative_ontology:constraint_victim(constitutional_text_authority__positivist_reading, historically_disenfranchised_groups).
narrative_ontology:constraint_vindicates(constitutional_text_authority__positivist_reading, law_morality_separation_thesis).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decides which constitutional arguments count: it applies enacted text, ratification procedure, and institutional precedent, and refuses to treat moral merit alone as a ground of validity. Its own authority is constituted by administering those criteria, so each determination entrenches both the criteria and its position as their authoritative interpreter. It can widen or narrow what counts as a source-based argument, but it cannot set the criteria aside without dissolving the basis of its authority.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__positivist_reading, constitutional_court, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_text_authority__positivist_reading, constitutional_court, beneficiary).

% Holds the trained capacity to argue in source-based terms: law faculties, the bar, and specialist appellate practices. The boundary between legal and moral argument is its jurisdiction, and the sharper the boundary the more indispensable its expertise. Individual lawyers can leave practice, but the profession as a seat cannot exit the arrangement it staffs.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__positivist_reading, legal_profession, beneficiary,
    organized, biographical, constrained, national).

% Receive authority for their enactments from the pedigree rule rather than from the moral merit of what they pass, which lets a coalition get binding law without winning a moral argument first. A given majority can lose office and leave the seat; the seat persists across coalitions.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__positivist_reading, legislative_majorities, beneficiary,
    organized, biographical, mobile, national).

% Bring constitutional grievances grounded in dignity, fairness, or historical injustice that have no textual hook. Their claims are converted into text questions or treated as non-justiciable, and they bear the cost as unavailable remedies. They can still legislate or mobilize, but the constitutional route is closed to them by the validity criterion itself.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__positivist_reading, moral_claimants_without_textual_anchor, payer,
    moderate, biographical, constrained, national).

% Were absent from the enacting coalitions that produced the constitutional text, and the pedigree criterion treats that text as authoritative regardless of who was missing when it was ratified. Moral correction is not available as a validity route, so the cost of the exclusion is carried forward across generations. There is no exit from the constitutional order; the only route is to contest what counts as a source.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__positivist_reading, historically_disenfranchised_groups, payer,
    powerless, generational, trapped, national).

% Govern under legal orders that do not derive from formal enactment in the recognized constitutional form. They would argue that source-based validity is not neutral among ways of making law, since the criterion itself encodes a state-centered account of authority. They are outside the conversation because the criteria determine who counts as speaking law at all.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__positivist_reading, indigenous_legal_orders, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_text_authority__positivist_reading, constitutional_court).
narrative_ontology:fixing_cost_class(constitutional_text_authority__positivist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared criterion for identifying authoritative constitutional law in a polity that does not agree on moral fundamentals: officials converge on enacted text and institutional practice, so a dispute about what the law is can be settled without first settling a dispute about the good.
% TRANSFER_FUNCTION: Moves argumentative authority from moral claimants to the institutions that administer source-based criteria: courts, the legal profession, and enacting majorities. Moral claims are converted into text-based claims or dismissed, and the legitimacy of the conversion accrues to the institutions performing it.
% ABSENT_VOICES: Customary and indigenous legal orders whose law is not enacted in the recognized form, and claimants whose grievances have no textual anchor. They would object that the criterion of validity is not neutral among ways of making law. They are outside the conversation because the criteria themselves define who counts as speaking law.
% DISAPPEARANCE_RATIONALE: If the source-based criteria vanished overnight, courts would have no procedure for distinguishing authoritative constitutional argument from moral argument; adjudication would reorganize around whichever moral theory commanded a majority of judges, and the professional and institutional structure built on the law/morality distinction would lose its basis. Enacted law would not vanish, but the way it is identified as authoritative would have to be rebuilt.
% FOUNDING_PROBLEM: How can a constitution be authoritative for people who disagree deeply about morality? A plural polity needs a criterion of legal validity that does not require prior agreement on the good.
% FOUNDING_PROBLEM_CORROBORATION: The persistence of the problem is attested outside the benefiting institutions: natural-law jurists (who argue positivism resolves it badly), comparative constitutional scholars documenting plural legal orders, and constitutional historians tracking the secularization of validity criteria. The court and the legal profession also attest it, but they speak from inside the benefit set.
narrative_ontology:disappearance_verdict(constitutional_text_authority__positivist_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_text_authority__positivist_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_text_authority__positivist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_text_authority__positivist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_text_authority__positivist_reading, 0.42, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_text_authority__positivist_reading_tests).
:- end_tests(constitutional_text_authority__positivist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.42): the criterion does real coordination work, but it also routes authority to the institutions that administer it and closes constitutional remedies for claims without textual anchors. Suppression is lower (0.35) because the arrangement works mostly through recognition rather than coercion: claimants are not prevented from speaking, only from having their claims count as law. Accessibility collapse is 0.35: alternatives (natural law, living constitutionalism, customary orders) remain visible and argued, so the constraint does not close off the space of readings. Resistance is 0.50: legal theory sustains a continuous opposition. Theater ratio is 0.18 and rising across the interval: the source-based criteria are increasingly recited at the start of opinions while moral reasoning does more of the adjudicative work, which is metric substitution rather than mandate death. All three temporal series share a single grid (0, 6, 12, 18, 24, 30) so no metric is sampled at a time point authored only for another.
 *
 * PERSPECTIVAL GAP:
 *   From the court's seat the criteria are the condition of legal order: without them adjudication would be moral argument under another name. From the moral claimant's seat the same criteria turn an injury into a drafting problem. From the customary order's seat they are a definition that rules out non-state law as law. The engine computes these as separate seat classifications from the same structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit at the low-d end: the court (which administers and collects), the legal profession, and enacting majorities collect authority or jurisdictional benefit and are not the constraint's targets. Victims sit at the high-d end: moral claimants and historically disenfranchised groups bear costs they cannot route around, and their exit options (constrained, trapped) push them nearer the full-target end. Indigenous legal orders appear in neither array: they are excluded from the criteria's recognition, and the omega on criterion neutrality carries the open question of whether that exclusion should widen the victim set. The court is dual-positioned (agenda_setter, secondary beneficiary): it is not a pure collector, since its authority depends on continuing to apply criteria it cannot revise without a constitutional rupture.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem is live, so this is not a mandatrophy case: the criterion still performs the identification work it was built for. What the temporal record does show is theater drift (0.06 to 0.18) as the criteria are recited while other reasoning does the work. That is metric substitution, not mandate death, and the classification keeps coordination and extraction separate: the coordination function is real (law is identifiable without moral consensus) and the extraction is real (authority concentrates, claimants pay). Neither is allowed to swallow the other.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is the positivist_reading of the kernel constitutional_text_authority: where does the disagreement with sibling readings sit structurally, and does it change Îµ for the same standing arrangement?',
    'Author each reading as its own constraint against the same referent (the standing arrangement of constitutional authority) and compare their Îµ, beneficiary sets, and exit structures; never average readings into one constraint.',
    'A sibling reading relocates the authority source: originalist_reading to ratification-era public understanding, living_constitutionalist_reading to contemporary moral principle. Each relocation changes the beneficiary set and the directionality of the seats, so the readings are distinct constraints sharing one kernel rather than one constraint with a parameter.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-frame location of the kernel contest for the positivist reading.').

omega_variable(
    positivist_originalist_observational_equivalence,
    'Is strict positivist adjudication observationally distinguishable from originalist text-fidelity, given that both refuse moral content as a ground of validity?',
    'Compare outcomes in cases where the enacted text is determinate but its historical public meaning and its best moral reading diverge; positivism permits moral reasoning at the interpretation stage while keeping it out of validity, whereas originalism constrains interpretation by historical meaning.',
    'If the two are indistinguishable at the level of outcomes, the Îµ difference between the readings sits in justification structure rather than operational consequence, and the kernel contest is partly rhetorical.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(positivist_originalist_observational_equivalence, empirical, 'Whether the positivist and originalist readings are observationally equivalent.').

omega_variable(
    moral_claim_cost_attribution,
    'Is the exclusion of moral content from validity determinations a real cost to claimants, or a division of labor that leaves moral claims fully available in the political process?',
    'Track outcomes for claims without textual anchors across jurisdictions, comparing those whose validity criteria include moral principles against those that exclude them; ask whether claimants obtain remedies by legislation as readily.',
    'If moral claims fare no better where moral criteria are admissible, the cost attributed to the law/morality distinction is overstated and the constraint is closer to pure coordination. If they fare substantially better, the exclusion is genuinely asymmetric and the tangled reading is confirmed.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(moral_claim_cost_attribution, empirical, 'Whether the moral/legal boundary imposes a measurable cost on non-textual claimants.').

omega_variable(
    criterion_neutrality_among_legal_orders,
    'Is source-based validity neutral among ways of making law, or does it encode a state-centered account that rules out customary and treaty-based orders by definition?',
    'Compare recognition outcomes for customary and indigenous legal orders in constitutional systems that recognize non-enacted sources against those that recognize only formal enactment.',
    'If recognition depends entirely on the criterion, the excluded seat is a genuine victim rather than a bystander and the victim set should be widened; if customary orders find routes in through text and treaty, the cost is smaller than the excluded seat''s own account suggests.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(criterion_neutrality_among_legal_orders, conceptual, 'Whether the validity criterion is neutral among legal orders.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_text_authority__positivist_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_text_authority__positivist_reading, theater_ratio, 0, 0.06).
narrative_ontology:measurement(cons_tr_t6, constitutional_text_authority__positivist_reading, theater_ratio, 6, 0.09).
narrative_ontology:measurement(cons_tr_t12, constitutional_text_authority__positivist_reading, theater_ratio, 12, 0.12).
narrative_ontology:measurement(cons_tr_t18, constitutional_text_authority__positivist_reading, theater_ratio, 18, 0.14).
narrative_ontology:measurement(cons_tr_t24, constitutional_text_authority__positivist_reading, theater_ratio, 24, 0.16).
narrative_ontology:measurement(cons_tr_t30, constitutional_text_authority__positivist_reading, theater_ratio, 30, 0.18).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_text_authority__positivist_reading, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(cons_be_t6, constitutional_text_authority__positivist_reading, base_extractiveness, 6, 0.34).
narrative_ontology:measurement(cons_be_t12, constitutional_text_authority__positivist_reading, base_extractiveness, 12, 0.37).
narrative_ontology:measurement(cons_be_t18, constitutional_text_authority__positivist_reading, base_extractiveness, 18, 0.39).
narrative_ontology:measurement(cons_be_t24, constitutional_text_authority__positivist_reading, base_extractiveness, 24, 0.41).
narrative_ontology:measurement(cons_be_t30, constitutional_text_authority__positivist_reading, base_extractiveness, 30, 0.42).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_text_authority__positivist_reading, suppression_requirement, 0, 0.29).
narrative_ontology:measurement(cons_su_t6, constitutional_text_authority__positivist_reading, suppression_requirement, 6, 0.31).
narrative_ontology:measurement(cons_su_t12, constitutional_text_authority__positivist_reading, suppression_requirement, 12, 0.32).
narrative_ontology:measurement(cons_su_t18, constitutional_text_authority__positivist_reading, suppression_requirement, 18, 0.33).
narrative_ontology:measurement(cons_su_t24, constitutional_text_authority__positivist_reading, suppression_requirement, 24, 0.34).
narrative_ontology:measurement(cons_su_t30, constitutional_text_authority__positivist_reading, suppression_requirement, 30, 0.35).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_text_authority__positivist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_text_authority__positivist_reading, constitutional_text_authority__originalist_reading).
narrative_ontology:affects_constraint(constitutional_text_authority__positivist_reading, constitutional_text_authority__living_constitutionalist_reading).

% DUAL FORMULATION NOTE:
% Constraint family constitutional_text_authority: the positivist, originalist, and living-constitutionalist readings are separate constraints over one kernel. Each authors its own Îµ against the same standing arrangement and they must not be averaged into a single constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
