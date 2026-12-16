% ============================================================================
% CONSTRAINT STORY: common_article_3_scope__expansive_human_rights_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_common_article_3_scope__expansive_human_rights_reading, []).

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
 *   constraint_id: common_article_3_scope__expansive_human_rights_reading
 *   human_readable: Common Article 3 as a Classification-Independent Humanitarian Floor (Expansive Human Rights Reading)
 *   domain: legal/international-humanitarian-law
 *
 * SUMMARY:
 *   Common Article 3 of the 1949 Geneva Conventions is the one article that
 *   reaches armed conflict not of an international character, and its scope
 *   is a contested kernel. This story is one reading of that kernel: the
 *   expansive human rights reading, on which the article's minimum standards
 *   of humane treatment apply to any organized armed violence as a floor
 *   regardless of classification, with the floor's content read through human
 *   rights law and interpreted by human rights bodies. The reading's
 *   structural delta is broad application: every detainee and affected
 *   population enters the protective field, and state security operations
 *   become exposed to external monitoring and prosecution. Sibling readings
 *   disagree: states hold that classification thresholds gate the article,
 *   and the ICRC tradition holds that scope follows evolving state practice
 *   and opinio juris. The metrics below describe how the constraint has
 *   actually operated across 1949-2026, not how the reading describes itself;
 *   the temporal grid uses calendar years on one shared grid.
 *
 * KEY AGENTS:
 *   - persons_deprived_of_liberty: beneficiary (powerless, trapped) - brought into the protective field regardless of classification
 *   - affected_civilian_populations: beneficiary (powerless, trapped) - populations under organized armed violence whose protection no longer depends on the label
 *   - state_security_establishments: payer (institutional, constrained) - carry treatment obligations, monitoring and criminal exposure
 *   - armed_group_commanders: payer and excluded from interpretation (organized, constrained) - bound by the article, with no seat where its scope is decided
 *   - human_rights_treaty_bodies: agenda_setter (institutional, constrained) - the reading's principal interpretive authority
 *   - regional_human_rights_courts: agenda_setter (institutional, arbitrage) - binding adjudication through several doctrinal routes
 *   - icrc_legal_division: observer (institutional, analytical) - customary custodian working through confidentiality and consent
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(common_article_3_scope__expansive_human_rights_reading, 0.55).
domain_priors:suppression_score(common_article_3_scope__expansive_human_rights_reading, 0.45).
domain_priors:theater_ratio(common_article_3_scope__expansive_human_rights_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(common_article_3_scope__expansive_human_rights_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(common_article_3_scope__expansive_human_rights_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(common_article_3_scope__expansive_human_rights_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(common_article_3_scope__expansive_human_rights_reading, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(common_article_3_scope__expansive_human_rights_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(common_article_3_scope__expansive_human_rights_reading, tangled_rope).
narrative_ontology:human_readable(common_article_3_scope__expansive_human_rights_reading, "Common Article 3 as a Classification-Independent Humanitarian Floor (Expansive Human Rights Reading)").
narrative_ontology:topic_domain(common_article_3_scope__expansive_human_rights_reading, "legal/international-humanitarian-law").

domain_priors:requires_active_enforcement(common_article_3_scope__expansive_human_rights_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(common_article_3_scope__expansive_human_rights_reading, 'e3ed21c8-abf0-4712-abad-8e67c802cdef').
narrative_ontology:cs_kernel_codification('e3ed21c8-abf0-4712-abad-8e67c802cdef', fixed_text).
narrative_ontology:cs_authority_grounding('e3ed21c8-abf0-4712-abad-8e67c802cdef', distributed).
narrative_ontology:cs_reading_relation('e3ed21c8-abf0-4712-abad-8e67c802cdef', common_article_3_scope__state_centric_reading, coexists_with).
narrative_ontology:cs_reading_relation('e3ed21c8-abf0-4712-abad-8e67c802cdef', common_article_3_scope__icrc_customary_reading, influences).
narrative_ontology:cs_axiom('e3ed21c8-abf0-4712-abad-8e67c802cdef', foundational, classification_independent_humanitarian_floor).
narrative_ontology:cs_axiom_status(classification_independent_humanitarian_floor, holdable).
narrative_ontology:cs_axiom_grounding('e3ed21c8-abf0-4712-abad-8e67c802cdef', classification_independent_humanitarian_floor, deontological).
narrative_ontology:cs_axiom('e3ed21c8-abf0-4712-abad-8e67c802cdef', secondary, human_rights_interpretation_authoritative_for_scope).
narrative_ontology:cs_axiom_status(human_rights_interpretation_authoritative_for_scope, holdable).
narrative_ontology:cs_axiom_grounding('e3ed21c8-abf0-4712-abad-8e67c802cdef', human_rights_interpretation_authoritative_for_scope, conventional).
narrative_ontology:cs_reference_frame('e3ed21c8-abf0-4712-abad-8e67c802cdef', universal_humane_treatment_floor).
narrative_ontology:cs_drift_state('e3ed21c8-abf0-4712-abad-8e67c802cdef', contemporary_fragmented_armed_conflict, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('e3ed21c8-abf0-4712-abad-8e67c802cdef', '').
narrative_ontology:cs_kernel_id(common_article_3_scope__expansive_human_rights_reading, common_article_3_scope).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(common_article_3_scope__expansive_human_rights_reading, persons_deprived_of_liberty).
narrative_ontology:constraint_beneficiary(common_article_3_scope__expansive_human_rights_reading, affected_civilian_populations).
narrative_ontology:constraint_victim(common_article_3_scope__expansive_human_rights_reading, state_security_establishments).
narrative_ontology:constraint_victim(common_article_3_scope__expansive_human_rights_reading, armed_group_commanders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Are held in detention or internment by states or armed groups in settings that may or may not be classified as armed conflict. Under this reading the minimum standards of humane treatment, judicial guarantees and prohibition of ill-treatment reach them whatever label is attached to the violence. Their protection is mediated by institutions they cannot choose or leave: they supply testimony, wait on review processes, and remain in custody while the legal characterization of their situation is argued.
narrative_ontology:constraint_stakeholder(common_article_3_scope__expansive_human_rights_reading, persons_deprived_of_liberty, beneficiary,
    powerless, immediate, trapped, universal).

% Live where organized armed violence occurs, whether it is called civil war, insurgency, counterterrorism or internal disturbance. The reading keeps them inside the same protective field regardless of classification. What actually reaches them is protection on paper, humanitarian access that depends on negotiation, and criminal-law remedies after the fact. Their exit is displacement, which is itself a cost.
narrative_ontology:constraint_stakeholder(common_article_3_scope__expansive_human_rights_reading, affected_civilian_populations, beneficiary,
    powerless, biographical, trapped, universal).

% Detain, use force and administer the operations the reading covers. They carry the obligations: treatment standards, reporting to treaty bodies, consent to monitoring, and the possibility that their personnel face prosecution. They argue in the same fora that classification thresholds delimit the legal regime, and they cannot leave the treaty short of denunciation. Their costs are operational freedom and legal exposure.
narrative_ontology:constraint_stakeholder(common_article_3_scope__expansive_human_rights_reading, state_security_establishments, payer,
    institutional, generational, constrained, national).

% Are bound by the same floor, which addresses 'each Party' to a conflict. They hold detainees and conduct operations in non-international settings. In principle they face the same criminal exposure as state personnel, but they have no seat in the bodies where the article's scope is interpreted; they appear there only through the conduct they are accused of. Their exit is defeat or dissolution, not legal argument.
narrative_ontology:constraint_stakeholder(common_article_3_scope__expansive_human_rights_reading, armed_group_commanders, payer,
    organized, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(common_article_3_scope__expansive_human_rights_reading, armed_group_commanders, excluded).

% Receive state reports and individual communications and issue general comments that read the article through human rights instruments. They are this reading's principal interpretive authority. Their reach depends on state cooperation: reporting, optional protocols and recognition of competence. They accumulate jurisprudence and institutional standing as the scope expands.
narrative_ontology:constraint_stakeholder(common_article_3_scope__expansive_human_rights_reading, human_rights_treaty_bodies, agenda_setter,
    institutional, generational, constrained, universal).

% Adjudicate the same conduct through human rights instruments (life, torture, liberty and security) and can reach the article's content by several doctrinal routes: extraterritorial jurisdiction, derogation regimes, or concurrent application. Their binding judgments give the reading its strongest enforcement edge, and their choice of route decides whether the classification question is confronted or bypassed.
narrative_ontology:constraint_stakeholder(common_article_3_scope__expansive_human_rights_reading, regional_human_rights_courts, agenda_setter,
    institutional, generational, arbitrage, continental).

% Is the customary custodian of the article and works through confidential dialogue, detention visits and interpretive publications. It tracks state practice closely and is cautious about readings that outrun what parties will accept, since access depends on consent. It neither enforces the reading nor is bound by it, and its own doctrinal positions compete with it.
narrative_ontology:constraint_stakeholder(common_article_3_scope__expansive_human_rights_reading, icrc_legal_division, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(common_article_3_scope__expansive_human_rights_reading, diffuse).
narrative_ontology:fixing_cost_class(common_article_3_scope__expansive_human_rights_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a single, classification-independent floor of humane treatment in organized armed violence so that parties, detainers, humanitarians and courts share one minimum vocabulary: limits on violence, rules for detention and judicial guarantees, and the basis for reciprocal treatment, humanitarian access and later accountability. The problem is genuine: without a floor that attaches regardless of label, each party has an incentive to deny that any law applies, and protection becomes hostage to classification disputes.
% TRANSFER_FUNCTION: Moves operational freedom and legal risk from the parties that detain and use force (states and armed groups) toward the protected population, and secondarily moves interpretive authority toward the human rights bodies and courts that fix the article's content. States deliver compliance, reporting and monitoring access and receive legitimacy plus the prospect of reciprocal treatment; interpretive institutions convert the same transfer into jurisdiction, jurisprudence and standing.
% ABSENT_VOICES: Non-state armed groups are bound as 'each Party' but have no seat in the bodies that fix scope; they appear only through the conduct they are accused of. Populations under unclassified violence that states treat as law enforcement or counterterrorism are present only through intermediaries. Family members of detainees, who bear the practical consequences of detention and of classification disputes, are not represented at all. They would object to the classification gate and to the gap between treaty-body findings and remedies.
% DISAPPEARANCE_RATIONALE: If the classification-independent floor vanished overnight, detention in non-international and unclassified violence would fall back to classification-dependent regimes and domestic law; visiting mandates, treaty-body competence and criminal liability for internal violence would lose their common legal basis; states' monitoring exposure would drop sharply and the protected population would lose its only universal baseline. Treaty-body jurisprudence, humanitarian access agreements and prosecution strategies would all have to reorganize.
% FOUNDING_PROBLEM: Organized violence between a state and non-state groups (civil war, insurgency, internal disturbance) left people outside the protective field of the 1949 Conventions, which were keyed to interstate war and to defined categories of conflict. Common article 3 was the minimum floor for that residue: humane treatment, judicial guarantees and prohibition of ill-treatment where the conflict was internal or unclassified.
% FOUNDING_PROBLEM_CORROBORATION: The ICRC, which sits outside the beneficiary set of the interpretive bodies, attests the problem in its commentaries and scope-of-application work; the ICJ attested it in Nicaragua (1986); UN treaty bodies and regional courts attest it continuously from their own seats. State security establishments contest the reading's answer rather than the problem's existence, arguing that the residue is covered by human rights law and domestic criminal law and that the floor is unnecessary where no armed conflict exists. No party to the dispute attests that the founding problem is dead.
narrative_ontology:disappearance_verdict(common_article_3_scope__expansive_human_rights_reading, world_rearranges).
narrative_ontology:founding_problem_status(common_article_3_scope__expansive_human_rights_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(common_article_3_scope__expansive_human_rights_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(common_article_3_scope__expansive_human_rights_reading, 'none', 1).
narrative_ontology:epsilon_provenance(common_article_3_scope__expansive_human_rights_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(common_article_3_scope__expansive_human_rights_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(common_article_3_scope__expansive_human_rights_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(common_article_3_scope__expansive_human_rights_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.55 at 2026 because the reading imposes real obligations on the parties it governs (treatment standards, judicial guarantees, monitoring access, individual criminal exposure) while enforcement stays uneven; the series rises from 0.20 in 1949 as the interpretive and criminal machinery expanded, sharply after 1995. Suppression is moderate (0.45): the machinery can report, shame and occasionally prosecute, but cannot compel, since states keep non-cooperation, reservations and denunciation. Theater is 0.40 because a large share of activity is reporting, general comments and jurisprudence that no remedy follows. Accessibility collapse is low (0.35) because the state-centric reading, domestic law, human rights law alone and reservations all remain live alternatives. Resistance is high (0.70) because the reading is contested by the states whose conduct it governs, and the ICRC tradition disputes its source of authority.
 *
 * PERSPECTIVAL GAP:
 *   From the state security establishment's seat the constraint is externally imposed legal risk that turns operational decisions into potential criminal exposure, and the classification question looks like a jurisdictional boundary it has a right to insist on. From the treaty body's seat the same structure is a protection project whose progress is measured in general comments and individual communications. From the detainee's seat it is at once the only available language of protection and a process that consumes testimony, time and hope while custody continues. The engine computes these per-seat divergences from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   In the DR sense the victims of this constraint are the parties whose freedom it constrains: state security establishments and armed group commanders, who bear obligations, monitoring and liability with no exit short of denunciation or defeat, so their directionality sits near the target end. The ordinary-language victims of the violence, detainees and affected populations, are the beneficiary class here: the constraint subsidizes their protection, so their directionality sits near the beneficiary end even though they are trapped. That inversion is what the reading produces: the more expansive the protective field, the more the cost lands on the parties who detain and use force. Treaty bodies and regional courts administer the reading without appearing in either array; their directionality follows from their constrained or arbitrage exit rather than from beneficiary or victim declarations, so no override is authored.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two opposite mislabelings. Reading only the rhetoric (a minimum floor for humanity), one would call the constraint a rope and miss the asymmetric institutional gains and the costs imposed on states. Reading only institutional growth and thin remedies, one would call it a snare and miss the genuine coordination function: the article is the only universal vocabulary in which access, reciprocal treatment and prosecution of internal violence can be demanded. It is not a piton, because there are concentrated maintainers (the interpretive bodies) and concentrated resisters (states), which the vestigial-institution profile lacks; omega 4 keeps the piton hypothesis open on the enforcement side. The R5 mismatch test does not fire: the founding problem is live and the disappearance verdict is world_rearranges.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_under_determination,
    'This story is one reading of the kernel common_article_3_scope. What would the sibling readings change structurally, and where exactly is the disagreement located?',
    'Generate the sibling readings as separate constraints (state_centric_reading, icrc_customary_reading) and compare their beneficiary/victim declarations and extractiveness. The disagreement sits at two joints: whether conflict classification gates the article''s application, and whether scope authority lies in treaty text read through human rights law, in state consent, or in customary practice.',
    'If the state-centric reading is structurally correct, this reading''s broad beneficiary set overstates the protected population and its extraction from states is inflated. If the customary reading is correct, this reading''s authority source (treaty-body interpretation) is displaced by practice-based evidence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_under_determination, conceptual, 'One reading of a contested kernel; sibling readings would shift the scope gate and the authority source.').

omega_variable(
    classification_gate_effect,
    'Does removing the classification gate actually change protection outcomes for detainees, or does it mainly change legal vocabulary while domestic law and human rights law supply equivalent safeguards?',
    'Compare outcomes in unclassified detention settings where the expansive reading was invoked against settings where the state-centric reading governed, measuring release rates, conditions and access to counsel rather than legal labels.',
    'If outcomes are unchanged, the reading''s extractiveness is largely symbolic and its theater ratio is higher than authored. If outcomes differ, the coordination function is confirmed and the extraction from states is functional rather than expressive.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(classification_gate_effect, empirical, 'Whether the classification-independent floor changes outcomes or only legal vocabulary.').

omega_variable(
    victim_set_boundary,
    'Is the proper payer of this constraint the state security establishment, or the detained and affected population, who bear the costs of a protective apparatus that promises more than it delivers?',
    'Track where the arrangement''s costs actually fall: monitoring processes consume detainee testimony and time, remedies are rare, and the institutional authority of interpreters grows. If costs fall on the protected population while authority accrues to interpreters, the directionality declarations are inverted.',
    'Inverting the payer set would reclassify the constraint from a tangled rope (coordination with asymmetric cost on states) toward a snare (extraction from the protected, legitimated by the coordination story).',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(victim_set_boundary, conceptual, 'Whether the DR payer set is the constrained state or the protected population.').

omega_variable(
    enforcement_function_or_theater,
    'Is the monitoring and prosecution machinery around common article 3 functional, or largely performative maintenance?',
    'Count referrals against convictions for common article 3 violations and measure the gap between treaty-body findings and state remedies; a wide gap supports the theater reading.',
    'A high theater ratio with low remediation would push the constraint toward piton-like maintenance and lower the coordination component of the classification.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_function_or_theater, empirical, 'Whether enforcement machinery is functional or performative.').

omega_variable(
    organized_armed_violence_threshold,
    'What counts as organized armed violence once classification is dropped? The reading replaces the armed-conflict threshold with a vaguer one, and a vague threshold can expand or contract the protective field.',
    'Compare the cases treaty bodies and courts have accepted (gang violence, police sieges, prison riots, counterterrorism raids) and test whether the operative criterion is organization of the group, intensity of violence, or state custody.',
    'A very low threshold makes the reading coextensive with human rights law and renders the IHL-specific content redundant; a high threshold reproduces the state-centric reading under another name.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(organized_armed_violence_threshold, conceptual, 'The threshold criterion that replaces conflict classification.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(common_article_3_scope__expansive_human_rights_reading, 1949, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(comm_tr_t1949, common_article_3_scope__expansive_human_rights_reading, theater_ratio, 1949, 0.1).
narrative_ontology:measurement(comm_tr_t1967, common_article_3_scope__expansive_human_rights_reading, theater_ratio, 1967, 0.15).
narrative_ontology:measurement(comm_tr_t1986, common_article_3_scope__expansive_human_rights_reading, theater_ratio, 1986, 0.2).
narrative_ontology:measurement(comm_tr_t1995, common_article_3_scope__expansive_human_rights_reading, theater_ratio, 1995, 0.26).
narrative_ontology:measurement(comm_tr_t2005, common_article_3_scope__expansive_human_rights_reading, theater_ratio, 2005, 0.32).
narrative_ontology:measurement(comm_tr_t2015, common_article_3_scope__expansive_human_rights_reading, theater_ratio, 2015, 0.36).
narrative_ontology:measurement(comm_tr_t2026, common_article_3_scope__expansive_human_rights_reading, theater_ratio, 2026, 0.4).

% Extraction over time
narrative_ontology:measurement(comm_be_t1949, common_article_3_scope__expansive_human_rights_reading, base_extractiveness, 1949, 0.2).
narrative_ontology:measurement(comm_be_t1967, common_article_3_scope__expansive_human_rights_reading, base_extractiveness, 1967, 0.24).
narrative_ontology:measurement(comm_be_t1986, common_article_3_scope__expansive_human_rights_reading, base_extractiveness, 1986, 0.3).
narrative_ontology:measurement(comm_be_t1995, common_article_3_scope__expansive_human_rights_reading, base_extractiveness, 1995, 0.38).
narrative_ontology:measurement(comm_be_t2005, common_article_3_scope__expansive_human_rights_reading, base_extractiveness, 2005, 0.45).
narrative_ontology:measurement(comm_be_t2015, common_article_3_scope__expansive_human_rights_reading, base_extractiveness, 2015, 0.5).
narrative_ontology:measurement(comm_be_t2026, common_article_3_scope__expansive_human_rights_reading, base_extractiveness, 2026, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(comm_su_t1949, common_article_3_scope__expansive_human_rights_reading, suppression_requirement, 1949, 0.1).
narrative_ontology:measurement(comm_su_t1967, common_article_3_scope__expansive_human_rights_reading, suppression_requirement, 1967, 0.14).
narrative_ontology:measurement(comm_su_t1986, common_article_3_scope__expansive_human_rights_reading, suppression_requirement, 1986, 0.2).
narrative_ontology:measurement(comm_su_t1995, common_article_3_scope__expansive_human_rights_reading, suppression_requirement, 1995, 0.34).
narrative_ontology:measurement(comm_su_t2005, common_article_3_scope__expansive_human_rights_reading, suppression_requirement, 2005, 0.4).
narrative_ontology:measurement(comm_su_t2015, common_article_3_scope__expansive_human_rights_reading, suppression_requirement, 2015, 0.43).
narrative_ontology:measurement(comm_su_t2026, common_article_3_scope__expansive_human_rights_reading, suppression_requirement, 2026, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(common_article_3_scope__expansive_human_rights_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(common_article_3_scope__expansive_human_rights_reading, common_article_3_scope__state_centric_reading).
narrative_ontology:affects_constraint(common_article_3_scope__expansive_human_rights_reading, common_article_3_scope__icrc_customary_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the common_article_3_scope kernel: the expansive human rights reading (this story), the state-centric reading, and the ICRC customary reading. Each is authored separately because their extractiveness and beneficiary/victim partitions differ structurally: the expansive reading maximizes the protected population and the exposure of state security operations; the state-centric reading narrows both to classified armed conflict; the customary reading makes both contingent on evolving practice. They share a referent (the article's operation) but not an epsilon.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
