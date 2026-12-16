% ============================================================================
% CONSTRAINT STORY: constitutional_text_authority__originalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_constitutional_text_authority__originalist_reading, []).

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
 *   constraint_id: constitutional_text_authority__originalist_reading
 *   human_readable: Originalist Constitutional Interpretation: Ratification-Era Public Meaning as Authoritative
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   The constitutional text is treated as a fixed instruction whose content
 *   was settled by the public understanding at ratification, so that judges
 *   are bound by historical evidence rather than by contemporary values. This
 *   story is the originalist reading of the constitutional_text_authority
 *   kernel: one specific reading, authored as a single constraint with a
 *   single extractiveness value. The arrangement solves a real problem (a
 *   public criterion for constitutional argument and a check on judicial
 *   will) and imposes real, asymmetric costs (claims depending on
 *   post-ratification developments become non-cognizable, and the 'public'
 *   whose understanding is authoritative excluded most of those governed by
 *   it). The claimed type and the metrics are authored independently: the
 *   claim is tangled rope; the metrics are what the record shows.
 *
 * KEY AGENTS:
 *   - originalist_jurists: agenda-setter seat (institutional/constrained) - administers the method and holds the interpretive authority
 *   - originalist_legal_academy: beneficiary (moderate/mobile) - supplies the historical evidence the method consumes
 *   - originalist_policy_coalitions: beneficiary (organized/constrained) - advances policy goals when constitutional protection is unavailable
 *   - unenumerated_rights_claimants: payer (moderate/constrained) - brings claims that fixed meaning does not recognize
 *   - living_constitutionalist_jurists: payer (institutional/constrained) - holds authority but has its method subordinated
 *   - historically_excluded_populations: payer and excluded (powerless/trapped) - measured against a public that excluded them
 *   - legal_historians: observer (analytical/analytical) - produces the record whose interpretation gates outcomes
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(constitutional_text_authority__originalist_reading, 0.58).
domain_priors:suppression_score(constitutional_text_authority__originalist_reading, 0.45).
domain_priors:theater_ratio(constitutional_text_authority__originalist_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(constitutional_text_authority__originalist_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(constitutional_text_authority__originalist_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(constitutional_text_authority__originalist_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(constitutional_text_authority__originalist_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(constitutional_text_authority__originalist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(constitutional_text_authority__originalist_reading, tangled_rope).
narrative_ontology:human_readable(constitutional_text_authority__originalist_reading, "Originalist Constitutional Interpretation: Ratification-Era Public Meaning as Authoritative").
narrative_ontology:topic_domain(constitutional_text_authority__originalist_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(constitutional_text_authority__originalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(constitutional_text_authority__originalist_reading, '79e5b2e3-175e-46e6-ae5b-696e22e3961a').
narrative_ontology:cs_kernel_codification('79e5b2e3-175e-46e6-ae5b-696e22e3961a', fixed_text).
narrative_ontology:cs_authority_grounding('79e5b2e3-175e-46e6-ae5b-696e22e3961a', lineage).
narrative_ontology:cs_interpretation_layer_present('79e5b2e3-175e-46e6-ae5b-696e22e3961a').
narrative_ontology:cs_reading_relation('79e5b2e3-175e-46e6-ae5b-696e22e3961a', constitutional_text_authority__living_constitutionalist_reading, forecloses).
narrative_ontology:cs_reading_relation('79e5b2e3-175e-46e6-ae5b-696e22e3961a', constitutional_text_authority__positivist_reading, coexists_with).
narrative_ontology:cs_axiom('79e5b2e3-175e-46e6-ae5b-696e22e3961a', foundational, ratification_public_meaning_fixes_constitutional_content).
narrative_ontology:cs_axiom_status(ratification_public_meaning_fixes_constitutional_content, holdable).
narrative_ontology:cs_axiom_grounding('79e5b2e3-175e-46e6-ae5b-696e22e3961a', ratification_public_meaning_fixes_constitutional_content, conventional).
narrative_ontology:cs_axiom('79e5b2e3-175e-46e6-ae5b-696e22e3961a', secondary, judicial_discretion_is_bounded_by_historical_evidence).
narrative_ontology:cs_axiom_status(judicial_discretion_is_bounded_by_historical_evidence, holdable).
narrative_ontology:cs_axiom_grounding('79e5b2e3-175e-46e6-ae5b-696e22e3961a', judicial_discretion_is_bounded_by_historical_evidence, instrumental).
narrative_ontology:cs_reference_frame('79e5b2e3-175e-46e6-ae5b-696e22e3961a', ratification_settled_public_meaning).
narrative_ontology:cs_drift_state('79e5b2e3-175e-46e6-ae5b-696e22e3961a', contemporary_doctrinal_practice, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('79e5b2e3-175e-46e6-ae5b-696e22e3961a', '').
narrative_ontology:cs_kernel_id(constitutional_text_authority__originalist_reading, constitutional_text_authority).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(constitutional_text_authority__originalist_reading, originalist_jurists).
narrative_ontology:constraint_beneficiary(constitutional_text_authority__originalist_reading, originalist_legal_academy).
narrative_ontology:constraint_beneficiary(constitutional_text_authority__originalist_reading, originalist_policy_coalitions).
narrative_ontology:constraint_victim(constitutional_text_authority__originalist_reading, unenumerated_rights_claimants).
narrative_ontology:constraint_victim(constitutional_text_authority__originalist_reading, living_constitutionalist_jurists).
narrative_ontology:constraint_victim(constitutional_text_authority__originalist_reading, historically_excluded_populations).
narrative_ontology:constraint_vindicates(constitutional_text_authority__originalist_reading, written_constitution_supremacy).
narrative_ontology:constraint_vindicates(constitutional_text_authority__originalist_reading, textual_fidelity_in_adjudication).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Hear constitutional cases and decide which historical materials count as evidence of ratification-era understanding, then issue opinions binding the parties and lower courts. Their professional authority rests on the claim that they are discovering settled meaning rather than choosing it; the method both limits their discretion and supplies the legitimacy that lets them decide against a current democratic majority. Leaving means leaving the bench or abandoning the method, which would cost them standing in the community that appointed them.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__originalist_reading, originalist_jurists, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(constitutional_text_authority__originalist_reading, originalist_jurists, beneficiary).

% Produces the historical scholarship, doctrinal tests, and briefs the method consumes. Careers, tenure, and influence depend on supplying evidence judges find usable; scholars can move to other frameworks or institutions at relatively low cost, but their standing inside the movement depends on their findings being adopted.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__originalist_reading, originalist_legal_academy, beneficiary,
    moderate, biographical, mobile, national).

% Advocacy organizations and aligned electoral networks whose policy goals advance when constitutional protection is unavailable. They litigate, mobilize, and campaign for judges who read the text as frozen. They do not administer the method; they benefit from favorable rulings on firearms, campaign finance, administrative authority, and abortion, and their agenda is invested in this interpretive route rather than in legislative compromise.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__originalist_reading, originalist_policy_coalitions, beneficiary,
    organized, generational, constrained, national).

% Bring claims for protection with no explicit textual anchor: bodily autonomy, privacy, family formation, voting access, safety from state neglect. Under fixed meaning their claims are answered by asking what a ratification-era public would have understood, which usually yields no protection. They can turn to legislatures, state constitutions, or ordinary politics, but those routes are slower and more exposed to current majorities.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__originalist_reading, unenumerated_rights_claimants, payer,
    moderate, biographical, constrained, national).

% Also hold judicial or academic authority, but their judgments about evolving meaning are subordinated, cited as dissents, and reversed. They bear the cost of the method's delegitimation of their approach while remaining inside the same institution and bound by its rulings. Exit looks like retirement, continued dissent, or quietly adopting the prevailing method's vocabulary to preserve influence.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__originalist_reading, living_constitutionalist_jurists, payer,
    institutional, generational, constrained, national).

% Were not part of the ratifying public whose understanding is now authoritative: women, enslaved and formerly enslaved people, Native nations, the propertyless. Their descendants' claims are measured against a public meaning formed without them. They bear the cost of exclusions frozen into the authoritative record and have no route out, since the amendment path requires supermajorities they do not command.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__originalist_reading, historically_excluded_populations, payer,
    powerless, generational, trapped, national).
narrative_ontology:stakeholder_secondary_role(constitutional_text_authority__originalist_reading, historically_excluded_populations, excluded).

% Study what ratification-era actors actually thought and wrote. Their findings are the raw material of the method: when historians disagree about the record, that disagreement determines whether a claim is even cognizable. They neither collect the extraction nor bear its cost, but their conclusions are used selectively by all sides.
narrative_ontology:constraint_stakeholder(constitutional_text_authority__originalist_reading, legal_historians, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(constitutional_text_authority__originalist_reading, originalist_jurists).
narrative_ontology:fixing_cost_class(constitutional_text_authority__originalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Settles the rule of recognition for constitutional argument: a shared, public criterion (the enacted text's ratification-era public meaning) by which judges, litigants, and legislatures can agree on what counts as a constitutional claim, so disputes are argued in evidence rather than in competing moral visions, and a judge deciding against a current majority can claim an authority that is not personal.
% TRANSFER_FUNCTION: Moves interpretive authority from sitting judges' contemporary judgment to historical evidence and the ratification-era polity's understanding; in consequence, expected constitutional protection is transferred away from claimants whose claims rest on post-ratification developments and toward litigants whose claims track the enacted text as originally understood.
% ABSENT_VOICES: The ratifying public was restricted: women, enslaved people, Native nations, and the propertyless had no voice in ratification, yet their understanding is folded into 'the public understanding'. Future generations governed by the settled meaning are also absent. Their objection is that the authoritative public is not the governed public; they appear in the stakeholder set as payer/excluded rather than as participants in the conversation.
% DISAPPEARANCE_RATIONALE: If the fixed-meaning constraint vanished overnight, large bodies of unenumerated-rights doctrine would become directly contestable in both directions, the historical-evidence industry would lose its adjudicative gate, and the practical necessity of Article V would collapse into ordinary legislation. Courts, litigants, scholars, and the coalitions invested in the method would all have to reorganize; the constitutional order would not continue unchanged.
% FOUNDING_PROBLEM: Judicial review is countermajoritarian: judges who invalidate democratic enactments need an authority that is not their own moral judgment. A written constitution's ratification-era public meaning supplies that authority and simultaneously constrains judges of the opposite political disposition.
% FOUNDING_PROBLEM_CORROBORATION: Originalist scholars and judges attest the problem is live and that originalism answers it. Corroboration from outside the benefiting set is split: legal historians attest that the historical record rarely determines outcomes the way the method claims, and living-constitutionalist scholars attest the legitimacy problem is better solved elsewhere. No one outside the benefiting parties attests that the method currently constrains as it claims to.
narrative_ontology:disappearance_verdict(constitutional_text_authority__originalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(constitutional_text_authority__originalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(constitutional_text_authority__originalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(constitutional_text_authority__originalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(constitutional_text_authority__originalist_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(constitutional_text_authority__originalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(constitutional_text_authority__originalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(constitutional_text_authority__originalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.58: the method does more than legitimate preferred outcomes (it has constrained judges against their own coalition's preferences), but the asymmetric component is large, since entire families of claims lose cognizability. Suppression 0.45: there is no physical coercion; the gate is doctrinal cognizability plus the practical closure of Article V, while alternatives (state constitutions, statutes, political routes, surviving non-originalist precedent) remain available, which keeps the figure moderate rather than high. Theater 0.42: historical evidence is genuinely used, but the selection of historical level (ratification, Reconstruction, tradition) and the ritual invocation of history in opinions are performative relative to the claimed determinacy. Accessibility collapse 0.40: alternatives remain reachable. Resistance 0.60: dissenting judges, historians, and claimant groups contest the method continuously. All three measurement series share a single time grid (0, 10, 20, 30, 40, 50) so that every metric is authored at every examined point; the rising suppression series tracks the build-out of the appointment and litigation infrastructure that enforces the method, not any change in the underlying text.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the constraint is a discipline that rescues judicial review's legitimacy: it is what makes a decision against a current majority something other than will. From the claimant seat the same structure is an unaccountable freeze: the claim is decided by what a long-dead public thought. From the excluded seat it is an authority built on the record of their exclusion. From the academy it is a research program with careers attached. The engine computes these seats from the structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (originalist jurists, the originalist academy, aligned policy coalitions) sit near the beneficiary end: the constraint subsidizes their authority, careers, and outcomes. Payers (claimants, living-constitutionalist jurists, historically excluded populations) sit near the target end: they bear the costs and their exit options are constrained or trapped. Historically excluded populations sit nearest the full-target end: powerless, trapped, and measured against a public that excluded them. No directionality overrides are authored, because the beneficiary/victim declarations plus exit options already produce these positions.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem (countermajoritarian legitimacy) is contested rather than dead: originalists attest it is live and that the method answers it; historians and living-constitutionalists attest that the method's historical claims often fail and that the problem is better answered elsewhere. The separation of claim and metrics prevents mislabeling in either direction: if historical determinacy proves low, the coordination function is partly cover and the constraint moves toward the pure-extraction end; if Article V proves a live exit, it moves toward pure coordination. The receipt surface records that the interpretive authority accrues to the jurists who wield it, and that the cost of removal is prohibitive for any actor outside the Court.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading of the constitutional_text_authority kernel; which reading is authoritative, and is the choice among the originalist, living-constitutionalist, and positivist readings resolvable by evidence internal to the kernel itself?',
    'Compare the three readings'' structural outputs side by side: same text, different authority referent (ratification-era public meaning versus contemporary values versus formal enactment). The kernel text alone does not select among them; only an external commitment about what makes a constitution legitimate does.',
    'If no internal resolution exists, each reading''s classification is reading-indexed rather than kernel-indexed: this story''s extraction, beneficiaries, and victims describe what the originalist reading does, not what the constitutional text does. The sibling readings'' stories would classify differently from the same kernel.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Kernel-level under-determination among the three readings of constitutional_text_authority.').

omega_variable(
    historical_record_determinacy,
    'Is ratification-era public understanding recoverable with enough determinacy to actually constrain judicial outcomes, or does the evidentiary record support several consistent histories?',
    'Systematically code originalist opinions against the historical sources they cite: measure how often different historical levels (ratification, Reconstruction, post-ratification tradition) would have supported different outcomes, and how the level was selected.',
    'If the record is indeterminate, the discretion-constraining function is largely performative and the theater ratio is understated; if determinate, the measured extraction is the price of a real coordination function.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(historical_record_determinacy, empirical, 'Whether historical evidence actually gates outcomes or merely legitimates them.').

omega_variable(
    ratifying_public_boundary,
    'Whose understanding counts as ''the public understanding'' at ratification, given that women, enslaved people, the propertyless, and Native nations were excluded from the ratifying polity?',
    'Specify the counterfactual: whether the method reconstructs the understanding of enfranchised participants only, or an idealized public meaning any competent speaker would have grasped. Test against cases where the two diverge (slavery, coverture, dispossession).',
    'If the enfranchised-only reading is adopted, the excluded populations'' extraction is structural and permanent short of amendment; if idealized public meaning is adopted, the extraction is contingent on the record and could fall.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ratifying_public_boundary, conceptual, 'The boundary of the authoritative public whose understanding fixes meaning.').

omega_variable(
    coordination_extraction_ratio,
    'How much of the measured extraction is the cost of the coordination function (determinacy, public legibility, legitimacy for judicial review) and how much is return captured by outcome-aligned coalitions?',
    'Compare outcomes where historical evidence is clear but application diverges from it, and outcomes where the method constrains against the appointing coalition''s preferences.',
    'A high captured share would support the pure-extraction reading; a high coordination share supports the tangled reading. The current classification is a bet on the latter.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(coordination_extraction_ratio, empirical, 'The balance between the method''s coordination and its extractive components.').

omega_variable(
    article_v_exit_feasibility,
    'Is Article V a live exit for claimants whose constitutional protection is unavailable under frozen meaning?',
    'Count the success rate of proposed amendments over the interval and compare it with the size of the claimant class whose protections depend on amendment.',
    'If Article V is effectively closed, the exit is nominal, suppression is higher than the measured 0.45, and the payers sit nearer the trapped end than the schema records.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(article_v_exit_feasibility, empirical, 'Whether the sanctioned amendment route is a real exit or a formal one.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(constitutional_text_authority__originalist_reading, 0, 50).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(cons_tr_t0, constitutional_text_authority__originalist_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(cons_tr_t10, constitutional_text_authority__originalist_reading, theater_ratio, 10, 0.24).
narrative_ontology:measurement(cons_tr_t20, constitutional_text_authority__originalist_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(cons_tr_t30, constitutional_text_authority__originalist_reading, theater_ratio, 30, 0.35).
narrative_ontology:measurement(cons_tr_t40, constitutional_text_authority__originalist_reading, theater_ratio, 40, 0.39).
narrative_ontology:measurement(cons_tr_t50, constitutional_text_authority__originalist_reading, theater_ratio, 50, 0.42).

% Extraction over time
narrative_ontology:measurement(cons_be_t0, constitutional_text_authority__originalist_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(cons_be_t10, constitutional_text_authority__originalist_reading, base_extractiveness, 10, 0.4).
narrative_ontology:measurement(cons_be_t20, constitutional_text_authority__originalist_reading, base_extractiveness, 20, 0.46).
narrative_ontology:measurement(cons_be_t30, constitutional_text_authority__originalist_reading, base_extractiveness, 30, 0.51).
narrative_ontology:measurement(cons_be_t40, constitutional_text_authority__originalist_reading, base_extractiveness, 40, 0.55).
narrative_ontology:measurement(cons_be_t50, constitutional_text_authority__originalist_reading, base_extractiveness, 50, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(cons_su_t0, constitutional_text_authority__originalist_reading, suppression_requirement, 0, 0.28).
narrative_ontology:measurement(cons_su_t10, constitutional_text_authority__originalist_reading, suppression_requirement, 10, 0.32).
narrative_ontology:measurement(cons_su_t20, constitutional_text_authority__originalist_reading, suppression_requirement, 20, 0.36).
narrative_ontology:measurement(cons_su_t30, constitutional_text_authority__originalist_reading, suppression_requirement, 30, 0.4).
narrative_ontology:measurement(cons_su_t40, constitutional_text_authority__originalist_reading, suppression_requirement, 40, 0.43).
narrative_ontology:measurement(cons_su_t50, constitutional_text_authority__originalist_reading, suppression_requirement, 50, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(constitutional_text_authority__originalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(constitutional_text_authority__originalist_reading, constitutional_text_authority__living_constitutionalist_reading).
narrative_ontology:affects_constraint(constitutional_text_authority__originalist_reading, constitutional_text_authority__positivist_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the constitutional_text_authority kernel: the same constitutional text read under three authority referents. This story (originalist reading) treats ratification-era public meaning as fixed and authoritative. The living-constitutionalist reading treats meaning as evolving with social attitudes, and the positivist reading locates validity in formal enactment and institutional sources, holding the law/morality distinction. The readings share a kernel but not a structural profile: their extraction, victim sets, and beneficiary sets differ, which is why they are separate constraints linked by this edge rather than one constraint with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
