% ============================================================================
% CONSTRAINT STORY: magna_carta_1215__universal_rights_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_magna_carta_1215__universal_rights_reading, []).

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
 *   constraint_id: magna_carta_1215__universal_rights_reading
 *   human_readable: Magna Carta Clause 39 as Universal Due Process Precedent
 *   domain: constitutional_law/legal_history/political_theory
 *
 * SUMMARY:
 *   Magna Carta's Clause 39 -- no free man seized or imprisoned except by
 *   lawful judgment of his equals or by the law of the land -- is among the
 *   most cited sentences in the constitutional canon. This story is the
 *   universal_rights_reading of that kernel: 'free man' is read as every
 *   person, and the clause is taken to emit a due process constraint binding
 *   all state power over individuals, not merely the feudal contracting
 *   parties. Under this reading the protected set is expansive and the victim
 *   set is defined by those the promise fails in practice. The constraint is
 *   neither pure coordination nor pure extraction: it operates a genuine
 *   shared standard for lawful coercion while the costs of making it real
 *   fall on the most powerless, and the interpretive authority it generates
 *   accrues to a concentrated legal class.
 *
 * KEY AGENTS:
 *   - constitutional_courts: interpretive agenda setter and beneficiary (institutional/constrained) -- administer the standard and accrue authority from it
 *   - executive_detention_authority: administrative target (institutional/constrained) -- bound by the clause and controller of the detention machinery
 *   - persons_subject_to_state_coercion: primary beneficiary (organized/constrained) -- protected in principle, must litigate for it
 *   - legal_interpretive_class: concentrated beneficiary (organized/mobile) -- converts the charter's authority into standing and rents
 *   - indigent_accused: primary target (powerless/trapped) -- bears the extraction through the criminal process
 *   - immigration_detainees: primary target and excluded voice (powerless/trapped) -- bears the extraction without standing or counsel
 *   - human_rights_treaty_bodies: analytical observer (institutional/analytical) -- sees the gap between promise and practice from outside
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(magna_carta_1215__universal_rights_reading, 0.58).
domain_priors:suppression_score(magna_carta_1215__universal_rights_reading, 0.55).
domain_priors:theater_ratio(magna_carta_1215__universal_rights_reading, 0.5).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(magna_carta_1215__universal_rights_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(magna_carta_1215__universal_rights_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(magna_carta_1215__universal_rights_reading, theater_ratio, 0.5).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(magna_carta_1215__universal_rights_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(magna_carta_1215__universal_rights_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(magna_carta_1215__universal_rights_reading, tangled_rope).
narrative_ontology:human_readable(magna_carta_1215__universal_rights_reading, "Magna Carta Clause 39 as Universal Due Process Precedent").
narrative_ontology:topic_domain(magna_carta_1215__universal_rights_reading, "constitutional_law/legal_history/political_theory").

domain_priors:requires_active_enforcement(magna_carta_1215__universal_rights_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(magna_carta_1215__universal_rights_reading, 'fa9ffc30-82d2-46a5-bb9b-625aefad971a').
narrative_ontology:cs_kernel_codification('fa9ffc30-82d2-46a5-bb9b-625aefad971a', fixed_text).
narrative_ontology:cs_authority_grounding('fa9ffc30-82d2-46a5-bb9b-625aefad971a', lineage).
narrative_ontology:cs_interpretation_layer_present('fa9ffc30-82d2-46a5-bb9b-625aefad971a').
narrative_ontology:cs_reading_relation('fa9ffc30-82d2-46a5-bb9b-625aefad971a', magna_carta_1215__baronial_privilege_reading, forecloses).
narrative_ontology:cs_reading_relation('fa9ffc30-82d2-46a5-bb9b-625aefad971a', magna_carta_1215__living_document_reading, coexists_with).
narrative_ontology:cs_axiom('fa9ffc30-82d2-46a5-bb9b-625aefad971a', foundational, protected_scope_keyed_to_personhood_not_tenure).
narrative_ontology:cs_axiom_status(protected_scope_keyed_to_personhood_not_tenure, holdable).
narrative_ontology:cs_axiom_grounding('fa9ffc30-82d2-46a5-bb9b-625aefad971a', protected_scope_keyed_to_personhood_not_tenure, deontological).
narrative_ontology:cs_axiom('fa9ffc30-82d2-46a5-bb9b-625aefad971a', foundational, clause_39_binds_all_sovereign_power).
narrative_ontology:cs_axiom_status(clause_39_binds_all_sovereign_power, holdable).
narrative_ontology:cs_axiom_grounding('fa9ffc30-82d2-46a5-bb9b-625aefad971a', clause_39_binds_all_sovereign_power, deontological).
narrative_ontology:cs_axiom('fa9ffc30-82d2-46a5-bb9b-625aefad971a', secondary, transhistorical_precedent_grounds_present_authority).
narrative_ontology:cs_axiom_status(transhistorical_precedent_grounds_present_authority, holdable).
narrative_ontology:cs_axiom_grounding('fa9ffc30-82d2-46a5-bb9b-625aefad971a', transhistorical_precedent_grounds_present_authority, conventional).
narrative_ontology:cs_reference_frame('fa9ffc30-82d2-46a5-bb9b-625aefad971a', universal_personhood_due_process).
narrative_ontology:cs_drift_state('fa9ffc30-82d2-46a5-bb9b-625aefad971a', contemporary_security_detention_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('fa9ffc30-82d2-46a5-bb9b-625aefad971a', '').
narrative_ontology:cs_kernel_id(magna_carta_1215__universal_rights_reading, magna_carta_1215).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(magna_carta_1215__universal_rights_reading, persons_subject_to_state_coercion).
narrative_ontology:constraint_beneficiary(magna_carta_1215__universal_rights_reading, legal_interpretive_class).
narrative_ontology:constraint_victim(magna_carta_1215__universal_rights_reading, indigent_accused).
narrative_ontology:constraint_victim(magna_carta_1215__universal_rights_reading, immigration_detainees).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(magna_carta_1215__universal_rights_reading, constitutional_courts).
narrative_ontology:constraint_vindicates(magna_carta_1215__universal_rights_reading, due_process_as_pre_statutory_right).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Adjudicate what Clause 39 guarantees: whether a detention is 'by the law of the land,' whether noncitizens are persons, whether security detention is reviewable at all. Each invocation converts the 1215 text into operative case law, and the institutional standing of the interpretive class they head grows with it. Their exit is constrained: they sit inside the state they bind and cannot decline the cases that reach them.
narrative_ontology:constraint_stakeholder(magna_carta_1215__universal_rights_reading, constitutional_courts, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_1215__universal_rights_reading, constitutional_courts, beneficiary).

% Administers custody: immigration detention, pretrial detention, security detention. It is the party the clause binds, and it also controls much of the machinery deciding whether the bond is real. It resists extension through jurisdiction-stripping, plenary-power doctrines, and non-derogable exceptions, and it gains legitimacy when its detentions are pronounced lawful -- a gain it would enjoy from statutes and constitutions without the charter. Exit is constrained: it is the state.
narrative_ontology:constraint_stakeholder(magna_carta_1215__universal_rights_reading, executive_detention_authority, agenda_setter,
    institutional, generational, constrained, national).

% Every person the reading protects. They receive a standing legal claim against arbitrary seizure and punishment, and they pay for it by being required to assert that claim through the institutions that coerce them. There is no exit from state coercion; the protection is only ever claimed from inside it.
narrative_ontology:constraint_stakeholder(magna_carta_1215__universal_rights_reading, persons_subject_to_state_coercion, beneficiary,
    organized, biographical, constrained, global).

% Judges, advocates, professors, and rights litigators who hold and transmit the charter's meaning. They accrue professional standing, fees, and authority over what the text means, and they move freely between institutions and jurisdictions. They bear almost none of the costs the arrangement imposes on those it processes.
narrative_ontology:constraint_stakeholder(magna_carta_1215__universal_rights_reading, legal_interpretive_class, beneficiary,
    organized, biographical, mobile, global).

% Charged and unable to afford counsel, they receive the form of due process without its substance: plea pressure, pretrial custody, and the burden of proving their process deficient. The universal promise reaches them only through the institutions processing them. Exit is trapped -- they cannot leave the process, and resistance is converted into motions.
narrative_ontology:constraint_stakeholder(magna_carta_1215__universal_rights_reading, indigent_accused, payer,
    powerless, biographical, trapped, national).

% Held in civil custody without criminal-process protections. The universal reading says they are persons and free men; plenary-power doctrine has repeatedly limited what process they are owed. They bear the extraction in its starkest form and are absent from the interpretive conversation: usually no counsel, no citizenship, no voice in what the charter means.
narrative_ontology:constraint_stakeholder(magna_carta_1215__universal_rights_reading, immigration_detainees, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_1215__universal_rights_reading, immigration_detainees, excluded).

% Monitor compliance from outside the state: they read the charter's descendants against the ICCPR, receive reports and individual communications, and document the distance between the universal promise and detention practice. They have no enforcement power and no stake in the outcome.
narrative_ontology:constraint_stakeholder(magna_carta_1215__universal_rights_reading, human_rights_treaty_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(magna_carta_1215__universal_rights_reading, legal_interpretive_class).
narrative_ontology:fixing_cost_class(magna_carta_1215__universal_rights_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one shared standard for distinguishing lawful from arbitrary coercion, so courts, legislatures, police, and detainees coordinate on what counts as legitimate detention and punishment without renegotiating the criterion case by case. It also coordinates rights claims across legal systems by supplying a common ancestral text later instruments cite.
% TRANSFER_FUNCTION: Moves legitimacy: from the coercive apparatus to the charter and back, as detentions are certified lawful 'by the law of the land.' Moves cost: the burden of establishing rights falls on persons subject to coercion, who must litigate. Moves professional standing: interpretive authority over the text flows to the legal class that administers it.
% ABSENT_VOICES: Persons held under plenary-power or sovereign-exception doctrines -- immigration detainees, noncitizens without effective habeas, security detainees, and the uncounselled accused. They would object that 'all persons' has narrowed in practice to 'all persons with standing and counsel.' They are absent because they lack standing, counsel, or citizenship in the jurisdiction whose courts construe the charter.
% DISAPPEARANCE_RATIONALE: Clause 39's operative content survives in habeas statutes, the Fifth and Fourteenth Amendments, the UDHR, the ICCPR, and the ECHR, so most concrete outcomes would not change. But the transhistorical precedent -- the citation genealogy letting courts treat due process as pre-statutory -- would be lost, and the interpretive class administering it would reorganize around other texts. Functional dependence is thin; genealogical and legitimating dependence is real, and the parties dispute which of those matters.
% FOUNDING_PROBLEM: Unconstrained sovereign power to seize, imprison, dispossess, or punish a person without legal judgment or an accountable process.
% FOUNDING_PROBLEM_CORROBORATION: The executive attests the problem is live whenever it invokes emergency or security exceptions to justify detention. Outside the benefiting parties, the immigration bar, human rights treaty bodies, detainee litigation records, and academic legal historians -- who document that the 1215 text's protected set was far narrower than this reading's -- all attest that arbitrary detention persists. The legal interpretive class benefits from the problem's persistence and cannot be its sole witness.
narrative_ontology:disappearance_verdict(magna_carta_1215__universal_rights_reading, world_rearranges).
narrative_ontology:founding_problem_status(magna_carta_1215__universal_rights_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(magna_carta_1215__universal_rights_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(magna_carta_1215__universal_rights_reading, 'none', 1).
narrative_ontology:epsilon_provenance(magna_carta_1215__universal_rights_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(magna_carta_1215__universal_rights_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(magna_carta_1215__universal_rights_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(magna_carta_1215__universal_rights_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is 0.58 and suppression 0.55: the arrangement is protective enough that a pure-extraction classification would be false, but the burden of making the protection real falls on those least able to carry it, and legal process channels resistance into litigation. Theater is 0.50 at interval end -- rights rhetoric is at least as developed as the protection delivered to uncounselled detainees. Accessibility collapse is 0.55: alternatives to legal process are largely foreclosed while authorized alternatives (treaty bodies, comparative courts, legislation) remain open. Resistance is 0.50: states resist through sovereign-exception claims, detainees and advocates resist from below, courts defend the arrangement. The temporal series share one grid (1215, 1354, 1628, 1679, 1868, 1948, 2008, 2025) so every metric is authored at every examined point: extraction falls as the protected set widens and rises again with the security-detention regime, theater rises as rights rhetoric outruns delivered protection, and suppression tracks enforcement capacity from feudal compulsion through habeas and back toward administrative detention.
 *
 * PERSPECTIVAL GAP:
 *   From the constitutional courts' seat the arrangement is a working coordination standard that disciplines sovereign power and that they administer in good faith. From the immigration detainee's seat the same text is a promise issued by the institutions holding them: 'all persons' narrows to 'all persons with standing and counsel,' and the process received is the extraction itself. From the legal class's seat it is a career, a source of authority, and an institution worth preserving. The engine computes these divergences from structural data; the story does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The persons the reading protects are beneficiaries: the constraint subsidizes them with a standing claim against coercion, though with constrained exit since the claim must be pursued inside the institutions that detain them. The legal interpretive class and the courts are beneficiaries with arbitrage-grade mobility -- they carry the charter's authority across jurisdictions and never become its targets. Indigent accused and immigration detainees are targets: powerless, trapped, bearing costs, with no voice in the charter's meaning. The executive detention authority is target and administrator at once: the standard binds it, and it controls much of the machinery determining whether the bond is real. No directionality override is declared: the beneficiary/victim declarations plus exit options already separate these seats, and an override keyed to a power atom would collapse the two institutional actors (courts and detention authority) whose structural positions differ.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem -- arbitrary sovereign coercion -- is live, so the arrangement is not mandatrophic in the narrow sense. But a mandatrophic drift is visible in the interpretive layer: the charter's authority is sustained partly by the transhistorical narrative rather than present function, since its operative content survives in later instruments. The classification prevents two mislabels. It prevents 'rope' because the coordination benefit is unequally distributed and selectively enforced. It prevents 'snare' because the coordination is not merely cover: lawful-process findings do constrain the state and do reach most people. Whether the theater term reflects drifted authority or functioning tradition is routed to the omega functional_vs_symbolic_dependence rather than settled by assertion.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_selection,
    'Which reading of the Magna Carta kernel is authoritative: the universal reading adopted here, the baronial reading, or the living-document reading?',
    'No empirical resolution exists; the question is settled by which interpretive community''s practice is treated as authoritative. Comparative legal history and the citation record can show which reading courts have actually operated under at a given time.',
    'If the baronial reading were authoritative, the protected set collapses to the feudal contracting parties and effective extraction on everyone else rises sharply. If the living-document reading were authoritative, the original scope becomes irrelevant and extraction relocates to the interpretive institution''s own authority.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_selection, conceptual, 'This story is one reading of kernel magna_carta_1215; sibling readings would change the protected set and the locus of extraction.').

omega_variable(
    free_men_extension_question,
    'Did ''liber homo'' in 1215 extend to all persons, or only to free tenants?',
    'Legal-historical scholarship on 1215 feudal status categories (villeins, unfree tenants) and on the charter''s surviving clauses.',
    'If the original term excluded the unfree majority, the universal reading is an extension rather than an exposition of the text, and the constraint''s authority migrates from the text to the interpretive tradition that extended it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(free_men_extension_question, empirical, 'Whether the universal reading''s expansion of ''free men'' is textual or interpretive.').

omega_variable(
    functional_vs_symbolic_dependence,
    'Does the charter do independent legal work, or is it entirely displaced by later codification and cited only for ornament?',
    'Compare reasoning in jurisdictions where Chapter 29 remains on the statute book (England and Wales) against those where it is only a historical antecedent; check whether any holding turns on the 1215 text rather than later instruments.',
    'If purely symbolic, the arrangement is closer to theatrical maintenance and the extraction is authority without function; if functional, the coordination benefit is real and the extraction is genuinely hybrid.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(functional_vs_symbolic_dependence, empirical, 'Whether the transhistorical precedent does real work or is inert citation.').

omega_variable(
    universal_scope_enforcement_selectivity,
    'Does the ''all persons'' scope actually govern the most powerless detainees, or is it nominal for those without standing or counsel?',
    'Habeas outcomes for noncitizens in immigration and security custody, plus counsel-appointment data, across jurisdictions claiming the universal reading.',
    'If the scope is nominal for the powerless, effective extraction is higher than the base metric suggests and the coordination story is partly cover for a narrower protective class.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(universal_scope_enforcement_selectivity, empirical, 'Whether universal scope is real or nominal for the least powerful detainees.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(magna_carta_1215__universal_rights_reading, 1215, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(magn_tr_t1215, magna_carta_1215__universal_rights_reading, theater_ratio, 1215, 0.32).
narrative_ontology:measurement(magn_tr_t1354, magna_carta_1215__universal_rights_reading, theater_ratio, 1354, 0.38).
narrative_ontology:measurement(magn_tr_t1628, magna_carta_1215__universal_rights_reading, theater_ratio, 1628, 0.42).
narrative_ontology:measurement(magn_tr_t1679, magna_carta_1215__universal_rights_reading, theater_ratio, 1679, 0.34).
narrative_ontology:measurement(magn_tr_t1868, magna_carta_1215__universal_rights_reading, theater_ratio, 1868, 0.44).
narrative_ontology:measurement(magn_tr_t1948, magna_carta_1215__universal_rights_reading, theater_ratio, 1948, 0.52).
narrative_ontology:measurement(magn_tr_t2008, magna_carta_1215__universal_rights_reading, theater_ratio, 2008, 0.48).
narrative_ontology:measurement(magn_tr_t2025, magna_carta_1215__universal_rights_reading, theater_ratio, 2025, 0.5).

% Extraction over time
narrative_ontology:measurement(magn_be_t1215, magna_carta_1215__universal_rights_reading, base_extractiveness, 1215, 0.62).
narrative_ontology:measurement(magn_be_t1354, magna_carta_1215__universal_rights_reading, base_extractiveness, 1354, 0.64).
narrative_ontology:measurement(magn_be_t1628, magna_carta_1215__universal_rights_reading, base_extractiveness, 1628, 0.58).
narrative_ontology:measurement(magn_be_t1679, magna_carta_1215__universal_rights_reading, base_extractiveness, 1679, 0.55).
narrative_ontology:measurement(magn_be_t1868, magna_carta_1215__universal_rights_reading, base_extractiveness, 1868, 0.54).
narrative_ontology:measurement(magn_be_t1948, magna_carta_1215__universal_rights_reading, base_extractiveness, 1948, 0.52).
narrative_ontology:measurement(magn_be_t2008, magna_carta_1215__universal_rights_reading, base_extractiveness, 2008, 0.56).
narrative_ontology:measurement(magn_be_t2025, magna_carta_1215__universal_rights_reading, base_extractiveness, 2025, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(magn_su_t1215, magna_carta_1215__universal_rights_reading, suppression_requirement, 1215, 0.62).
narrative_ontology:measurement(magn_su_t1354, magna_carta_1215__universal_rights_reading, suppression_requirement, 1354, 0.66).
narrative_ontology:measurement(magn_su_t1628, magna_carta_1215__universal_rights_reading, suppression_requirement, 1628, 0.56).
narrative_ontology:measurement(magn_su_t1679, magna_carta_1215__universal_rights_reading, suppression_requirement, 1679, 0.48).
narrative_ontology:measurement(magn_su_t1868, magna_carta_1215__universal_rights_reading, suppression_requirement, 1868, 0.54).
narrative_ontology:measurement(magn_su_t1948, magna_carta_1215__universal_rights_reading, suppression_requirement, 1948, 0.44).
narrative_ontology:measurement(magn_su_t2008, magna_carta_1215__universal_rights_reading, suppression_requirement, 2008, 0.54).
narrative_ontology:measurement(magn_su_t2025, magna_carta_1215__universal_rights_reading, suppression_requirement, 2025, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(magna_carta_1215__universal_rights_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(magna_carta_1215__universal_rights_reading, magna_carta_1215__baronial_privilege_reading).
narrative_ontology:affects_constraint(magna_carta_1215__universal_rights_reading, magna_carta_1215__living_document_reading).

% DUAL FORMULATION NOTE:
% The single 1215 text decomposes into three readings with structurally different extractiveness: the baronial reading (protected set = contracting parties; heavy extraction on the unfree majority), the universal reading (protected set = all persons; genuine coordination plus hybrid extraction through selective enforcement), and the living-document reading (original meaning superseded; extraction located in the interpretive institution's authority). They share a kernel and differ in what they assign to it, so they are separate linked stories rather than one story with a perspective parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
