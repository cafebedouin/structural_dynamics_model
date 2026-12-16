% ============================================================================
% CONSTRAINT STORY: magna_carta_clause_39__liberal_due_process_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_magna_carta_clause_39__liberal_due_process_reading, []).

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
 *   constraint_id: magna_carta_clause_39__liberal_due_process_reading
 *   human_readable: Magna Carta Clause 39 as Universal Due Process Guarantee (Liberal Reading)
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   Clause 39 of Magna Carta provides that no free man shall be seized,
 *   imprisoned, disseised, outlawed, or exiled, nor force used against him,
 *   except by the lawful judgment of his equals or by the law of the land.
 *   The liberal due process reading takes the clause to establish that
 *   persons hold rights against arbitrary state power, that 'law of the land'
 *   means due process of law, and that the protection runs to persons rather
 *   than to a status class. This story treats that reading as a constraint:
 *   an arrangement in which the sovereign's coercive acts must pass through a
 *   process administered by courts and lawyers. The arrangement genuinely
 *   coordinates: a public, prospective standard for lawful coercion benefits
 *   everyone subject to it. It also distributes costs asymmetrically: the
 *   process is mediated by wealth, administered by the state it restrains,
 *   and was for centuries denied to persons outside the 'free man' class.
 *   Both facts are real at once, which is why the authored claim is a hybrid
 *   rather than either a pure coordination mechanism or pure extraction.
 *
 * KEY AGENTS:
 *   - royal_executive: Named target and administrator (institutional/constrained) â the prerogative the clause restrains, and the machinery that carries out detention and prosecution
 *   - common_law_courts: Agenda setter and interpreter (institutional/constrained) â decides what process is due and holds jurisdiction over the Crown
 *   - legal_profession: Beneficiary (organized/mobile) â the interpretive monopoly through which the clause's protection is accessed
 *   - propertied_freeholders: Beneficiary (powerful/constrained) â the class the clause first protected and the class whose consent confirmed it
 *   - criminal_defendants: Payer (powerless/constrained) â bears the process's costs and is disposed of by it
 *   - indigent_defendants: Payer (powerless/trapped) â formally equal access, substantively mediated by wealth
 *   - unfree_persons_and_enslaved_people: Payer and excluded (powerless/trapped) â outside the 'free man' class that the clause addressed
 *   - noncitizens_and_insular_subjects: Excluded (powerless/constrained) â the universality question is decided without them
 *   - legal_historians: Analytical observer (analytical/analytical) â supplies the evidence each reading cites
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(magna_carta_clause_39__liberal_due_process_reading, 0.58).
domain_priors:suppression_score(magna_carta_clause_39__liberal_due_process_reading, 0.72).
domain_priors:theater_ratio(magna_carta_clause_39__liberal_due_process_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(magna_carta_clause_39__liberal_due_process_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(magna_carta_clause_39__liberal_due_process_reading, suppression_requirement, 0.72).
narrative_ontology:constraint_metric(magna_carta_clause_39__liberal_due_process_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(magna_carta_clause_39__liberal_due_process_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(magna_carta_clause_39__liberal_due_process_reading, resistance, 0.62).

% --- Constraint claim ---
narrative_ontology:constraint_claim(magna_carta_clause_39__liberal_due_process_reading, tangled_rope).
narrative_ontology:human_readable(magna_carta_clause_39__liberal_due_process_reading, "Magna Carta Clause 39 as Universal Due Process Guarantee (Liberal Reading)").
narrative_ontology:topic_domain(magna_carta_clause_39__liberal_due_process_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(magna_carta_clause_39__liberal_due_process_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(magna_carta_clause_39__liberal_due_process_reading, '17a7b6fb-06da-4dca-a7b2-5d72626684b5').
narrative_ontology:cs_kernel_codification('17a7b6fb-06da-4dca-a7b2-5d72626684b5', fixed_text).
narrative_ontology:cs_authority_grounding('17a7b6fb-06da-4dca-a7b2-5d72626684b5', lineage).
narrative_ontology:cs_interpretation_layer_present('17a7b6fb-06da-4dca-a7b2-5d72626684b5').
narrative_ontology:cs_reading_relation('17a7b6fb-06da-4dca-a7b2-5d72626684b5', magna_carta_clause_39__feudal_prerogative_reading, coexists_with).
narrative_ontology:cs_reading_relation('17a7b6fb-06da-4dca-a7b2-5d72626684b5', magna_carta_clause_39__originalist_limitation_reading, influences).
narrative_ontology:cs_axiom('17a7b6fb-06da-4dca-a7b2-5d72626684b5', foundational, protection_attaches_to_personhood_not_to_tenure).
narrative_ontology:cs_axiom_status(protection_attaches_to_personhood_not_to_tenure, holdable).
narrative_ontology:cs_axiom_grounding('17a7b6fb-06da-4dca-a7b2-5d72626684b5', protection_attaches_to_personhood_not_to_tenure, deontological).
narrative_ontology:cs_axiom('17a7b6fb-06da-4dca-a7b2-5d72626684b5', foundational, law_of_the_land_binds_the_sovereign_itself).
narrative_ontology:cs_axiom_status(law_of_the_land_binds_the_sovereign_itself, holdable).
narrative_ontology:cs_axiom_grounding('17a7b6fb-06da-4dca-a7b2-5d72626684b5', law_of_the_land_binds_the_sovereign_itself, conventional).
narrative_ontology:cs_axiom('17a7b6fb-06da-4dca-a7b2-5d72626684b5', secondary, contract_liberty_is_a_due_process_liberty).
narrative_ontology:cs_axiom_status(contract_liberty_is_a_due_process_liberty, overridden).
narrative_ontology:cs_axiom_grounding('17a7b6fb-06da-4dca-a7b2-5d72626684b5', contract_liberty_is_a_due_process_liberty, deontological).
narrative_ontology:cs_reference_frame('17a7b6fb-06da-4dca-a7b2-5d72626684b5', law_of_the_land_as_universal_restraint_on_sovereign_power).
narrative_ontology:cs_drift_state('17a7b6fb-06da-4dca-a7b2-5d72626684b5', contemporary_security_and_carceral_state, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('17a7b6fb-06da-4dca-a7b2-5d72626684b5', '').
narrative_ontology:cs_kernel_id(magna_carta_clause_39__liberal_due_process_reading, magna_carta_clause_39).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(magna_carta_clause_39__liberal_due_process_reading, legal_profession).
narrative_ontology:constraint_beneficiary(magna_carta_clause_39__liberal_due_process_reading, propertied_freeholders).
narrative_ontology:constraint_victim(magna_carta_clause_39__liberal_due_process_reading, criminal_defendants).
narrative_ontology:constraint_victim(magna_carta_clause_39__liberal_due_process_reading, indigent_defendants).
narrative_ontology:constraint_victim(magna_carta_clause_39__liberal_due_process_reading, unfree_persons_and_enslaved_people).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(magna_carta_clause_39__liberal_due_process_reading, royal_executive).
narrative_ontology:constraint_vindicates(magna_carta_clause_39__liberal_due_process_reading, law_of_the_land_doctrine).
narrative_ontology:constraint_vindicates(magna_carta_clause_39__liberal_due_process_reading, due_process_of_law).
narrative_ontology:constraint_vindicates(magna_carta_clause_39__liberal_due_process_reading, judicial_review).
narrative_ontology:constraint_vindicates(magna_carta_clause_39__liberal_due_process_reading, habeas_corpus).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The Crown issues the law, commands the prisons, and is the party the clause names when it forbids force against a person except by lawful judgment. John repudiated the charter within months of sealing it and obtained a papal annulment in 1215; later kings confirmed it repeatedly, often in exchange for taxation. Its prerogative is bound by the clause in form, yet it administers the detention, prosecution, and border machinery that the courts review under it.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__liberal_due_process_reading, royal_executive, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_clause_39__liberal_due_process_reading, royal_executive, payer).

% Hear the claims, issue the writs, and decide what 'law of the land' means. Edward Coke's reading of Chapter 29 in the Second Institute made the courts the clause's authoritative interpreters, and their jurisdiction over the Crown grew with that reading. They also run the criminal process whose costs fall on the people appearing before them.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__liberal_due_process_reading, common_law_courts, agenda_setter,
    institutional, generational, constrained, national).

% Supplies the advocates, clerks, judges, and scholars who turn the clause's words into doctrines. Access to the clause's protection runs through this profession: counsel, filing fees, and argument. Its standing, revenue, and interpretive authority grew with every expansion of the guarantee, and its members can carry their skills to other forums.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__liberal_due_process_reading, legal_profession, beneficiary,
    organized, biographical, mobile, national).

% The barons and knights who forced the charter on John, and later the parliamentary and propertied classes who invoked it against the Stuarts. 'Free man' in 1215 was a class term that covered them; their persons and possessions were what the clause protected first, and their security was the political price of its confirmation.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__liberal_due_process_reading, propertied_freeholders, beneficiary,
    powerful, generational, constrained, national).

% Persons charged with crimes stand inside the process the clause guarantees: notice, hearing, counsel if they can obtain it, and a court that decides what process is due. They bear the process's costs in bail, delay, plea pressure, and sentence, and it is their liberty the system disposes of.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__liberal_due_process_reading, criminal_defendants, payer,
    powerless, immediate, constrained, national).

% Formally equal to everyone else before the clause, but without money for counsel, experts, or bail. They meet the process with appointed counsel late or not at all, and with a plea as the rational course. The promise is universal in the text and mediated by wealth in operation, and there is no exit from the process they can buy.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__liberal_due_process_reading, indigent_defendants, payer,
    powerless, biographical, trapped, national).

% Villeins, enslaved people, and married women under coverture were not 'free men' and stood outside the clause's protection for centuries; in the American union the due process clause coexisted with slavery, and Dred Scott held that African Americans were not persons the clause protected. They bear the order's costs while being outside its remedy.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__liberal_due_process_reading, unfree_persons_and_enslaved_people, payer,
    powerless, generational, trapped, national).
narrative_ontology:stakeholder_secondary_role(magna_carta_clause_39__liberal_due_process_reading, unfree_persons_and_enslaved_people, excluded).

% Persons outside the polity's territory or membership: colonial subjects in the Insular Cases, noncitizens in immigration detention without bond hearings, and detainees held offshore. Courts have repeatedly held that the clause's reach depends on status and geography. They would contest the scope of the universal reading but are not seated where the scope is decided.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__liberal_due_process_reading, noncitizens_and_insular_subjects, excluded,
    powerless, biographical, constrained, global).

% Read the 1215 text, the reissues, the Coke manuscripts, and the case law, and dispute what the clause meant and means. They neither collect from the clause nor bear its costs, but their accounts supply the evidence each reading of it cites.
narrative_ontology:constraint_stakeholder(magna_carta_clause_39__liberal_due_process_reading, legal_historians, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(magna_carta_clause_39__liberal_due_process_reading, legal_profession).
narrative_ontology:fixing_cost_class(magna_carta_clause_39__liberal_due_process_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a public, prospective standard for lawful coercion: a person may be seized, imprisoned, or deprived only through judgment or law, so disputes over liberty are answered by a known procedure rather than by force. It lets subjects plan, lets the sovereign's acts be tested, and gives courts a shared criterion for adjudicating detention and dispossession.
% TRANSFER_FUNCTION: Moves authority from the sovereign's personal will to the courts and the 'law of the land'; and moves the costs of that authority onto the persons processed by it (defendants, detainees, the poor, the unfree), while conferring interpretive authority, jurisdiction, and legitimacy on the courts and the legal profession.
% ABSENT_VOICES: Those outside the 'free man' class: villeins, enslaved people, married women under coverture, colonial subjects, and noncitizens held offshore or in immigration detention. They would argue that the clause's universality has been formal and status-dependent; they are absent from the interpretive record for centuries and appear only through later litigation and dissent.
% DISAPPEARANCE_RATIONALE: If the due process guarantee vanished overnight, habeas corpus, judicial review of executive detention, and the constitutional limits on the administrative state would lose their principal textual anchor and much of their doctrinal support. Detention and prosecution would reorganize around whatever statutory authority the executive retained, the courts' jurisdiction over the executive would contract sharply, and the profession's mediating role in state coercion would shrink. The coordination function would have to be rebuilt from other materials.
% FOUNDING_PROBLEM: The 1215 problem: royal seizure, imprisonment, disseisin, outlawry, and exaction without judgment against tenants, in a system where the king's will was the operative procedure. Clause 39 promised that no free man would be deprived except by the lawful judgment of his equals or by the law of the land.
% FOUNDING_PROBLEM_CORROBORATION: The Crown's own conduct corroborates the original problem: John repudiated the charter within months and obtained a papal annulment, and later kings confirmed it in exchange for taxation. Edward Coke's Second Institute, the 1628 Petition of Right, and the 1689 Bill of Rights attest the extended reading from outside the Crown's seat, while historians of the charter attest the narrow feudal reading. No source outside the benefiting parties attests that the founding problem is fully dead: contemporary habeas litigation and the offshore-detention cases attest it is live, while the courts' repeated refusal of relief to noncitizens attests the opposite.
narrative_ontology:disappearance_verdict(magna_carta_clause_39__liberal_due_process_reading, world_rearranges).
narrative_ontology:founding_problem_status(magna_carta_clause_39__liberal_due_process_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(magna_carta_clause_39__liberal_due_process_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(magna_carta_clause_39__liberal_due_process_reading, 'none', 1).
narrative_ontology:epsilon_provenance(magna_carta_clause_39__liberal_due_process_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(magna_carta_clause_39__liberal_due_process_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(magna_carta_clause_39__liberal_due_process_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(magna_carta_clause_39__liberal_due_process_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58 at the endpoint because the arrangement that administers the clause imposes real, unevenly distributed costs: the process is the mechanism by which the state disposes of liberty, and access to it is mediated by counsel, money, and status. Suppression is higher (0.72) because the arrangement is backed by the coercive apparatus it restrains: courts, prisons, and police are the enforcement of the 'law of the land', so the constraint's enforcement capacity and the state's are largely the same capacity. Theater ratio (0.42) reflects the share of activity that is performative: the forms of process that produce no protective function, the periodic confirmation of the charter as ritual, and notice without meaningful hearing. It is substantial but not dominant, because habeas and judicial review of detention do real work. Accessibility collapse (0.55) is middling: alternatives to the legal order exist (other jurisdictions, political remedies, flight), but they are costly or closed to most. Resistance (0.62) is substantial and comes from several directions: the Crown's prerogative claims, executives in wartime and emergency, the persons the order excludes, and defendants contesting the process itself. The measurement series runs on one shared time grid (0, 75, 401, 474, 653, 810) so every metric is authored at every examined point and the final values match the base properties.
 *
 * PERSPECTIVAL GAP:
 *   The seats compute differently. From the courts' and the profession's position, the clause is the coordinating framework they maintain, and their position sits near the beneficiary end: they collect jurisdiction, interpretive authority, and revenue. From the defendants' position, the same framework is the machinery that processes them, and their position sits near the target end: they bear the costs and their exit is constrained or closed. The Crown's position is the most double-sided: it is the named target of the clause and the administrator of the process, so its structural relationship depends on which face is measured. The derivation cannot separate those faces, because the Crown and the courts share a power atom and constrained exit; no directionality override is authored, since an override keyed to 'institutional' would apply to both equally and would therefore distinguish nothing.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the legal profession (interpretive monopoly, revenue, professional standing) and propertied freeholders (the class whose persons and possessions the clause first secured). Targets: criminal defendants and indigent defendants, who bear the process's costs with constrained or trapped exit, and unfree persons, who bear the costs of an order that denied them its remedy. The Crown and the courts appear in neither array: they administer the arrangement, and the Crown is what it restrains. Exit options modulate the derivation: the indigent defendant is trapped (no purchased exit from the process), the ordinary defendant is constrained (some mobility through counsel and plea), the profession is mobile (its skills transfer across forums and jurisdictions), and the historians are analytical (their position is observational, not transactional).
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem, baronial grievance against arbitrary royal disseisin and imprisonment, is largely dead for the class it addressed: no baronial class now faces royal disseisin, and the specific 1215 abuses have no modern analogue. Yet the arrangement is not inert. It has been repurposed onto a live successor problem, arbitrary administrative and executive power over persons, and its institutions retain real function in habeas and judicial review of detention. The status is contested rather than dead because parties disagree whether the successor function is genuine or a legitimating story for the carceral and administrative state. Holding that disagreement open is what prevents mislabeling in either direction: as pure coordination (the clause does constrain power, but its administration distributes costs unequally and its enforcement is the state's own coercion) or as pure extraction (the costs are real, but the constraint on arbitrary power is also real and is the reason the arrangement survives).
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_discrimination,
    'Which reading of Clause 39 does the evidence support: universal due process (this reading), narrow feudal procedure, or the documented-1215-abuses limitation?',
    'Diplomatic and legal history of the 1215 text and its reissues, comparison of the clause''s language with contemporary usage of ''law of the land'', and the record of the seventeenth-century reception (Coke''s Second Institute) and subsequent case law.',
    'If a sibling reading is correct, the victim set shrinks to a narrow class, the extraction against the sovereign drops, and this constraint would classify very differently: the universal claim is what makes the whole-polity victim set and the high cost to arbitrary authority structural rather than rhetorical.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_discrimination, conceptual, 'This constraint is one reading of the magna_carta_clause_39 kernel; sibling readings disagree about the victim set and the scope of the constraint.').

omega_variable(
    universality_formal_or_substantive,
    'Is the clause''s universality formal (equal procedure) or substantive (equal access to the procedure''s protection)?',
    'Comparative analysis of outcomes across jurisdictions: timing of appointed counsel, bail regimes, plea rates, and the treatment of noncitizens, controlling for the formal text.',
    'If universality is formal only, the costs borne by indigent defendants and unfree persons are structural to the arrangement rather than incidental to its administration, and the extractiveness figure is a floor rather than a midpoint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(universality_formal_or_substantive, empirical, 'Whether the clause''s universal promise is delivered as equal access or only as equal form.').

omega_variable(
    coordination_extraction_boundary,
    'Is the arrangement''s extracting component separable from its coordinating component?',
    'Natural experiments across procedural regimes: inquisitorial versus adversarial systems, public defender versus appointed counsel, bail abolition, and variation in habeas scope, observing whether the constraint on arbitrary detention holds while the cost burden falls.',
    'If separable, the extractive residue can be reduced without losing the protection against arbitrary power; if inseparable, part of the measured extractiveness is the price of the coordination itself and the classification leans toward rope.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, conceptual, 'Whether the due process arrangement''s coordination and extraction are structurally separable.').

omega_variable(
    cs_kernel_framing,
    'Is the kernel the fixed 1215 text, or the interpretive tradition layered above it?',
    'Comparison of the two framings'' fit: on the text framing, authority grounds in lineage and drift migrates into interpretation; on the practice framing, the common law''s own standard is the kernel and the text is one exhibit within it.',
    'The framing changes the declared codification (fixed_text versus implicit) and the reading of drift: codification collapse versus practice drift. This story declares fixed_text with a lineage authority and an active interpretation layer, because the clause''s authority has consistently been claimed through continuity with the 1215 text even while the operative meaning moved.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cs_kernel_framing, conceptual, 'Framing under-determination for the commitment-system classification of this constraint.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(magna_carta_clause_39__liberal_due_process_reading, 0, 810).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(magn_tr_t0, magna_carta_clause_39__liberal_due_process_reading, theater_ratio, 0, 0.1).
narrative_ontology:measurement(magn_tr_t75, magna_carta_clause_39__liberal_due_process_reading, theater_ratio, 75, 0.18).
narrative_ontology:measurement(magn_tr_t401, magna_carta_clause_39__liberal_due_process_reading, theater_ratio, 401, 0.3).
narrative_ontology:measurement(magn_tr_t474, magna_carta_clause_39__liberal_due_process_reading, theater_ratio, 474, 0.24).
narrative_ontology:measurement(magn_tr_t653, magna_carta_clause_39__liberal_due_process_reading, theater_ratio, 653, 0.34).
narrative_ontology:measurement(magn_tr_t810, magna_carta_clause_39__liberal_due_process_reading, theater_ratio, 810, 0.42).

% Extraction over time
narrative_ontology:measurement(magn_be_t0, magna_carta_clause_39__liberal_due_process_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(magn_be_t75, magna_carta_clause_39__liberal_due_process_reading, base_extractiveness, 75, 0.38).
narrative_ontology:measurement(magn_be_t401, magna_carta_clause_39__liberal_due_process_reading, base_extractiveness, 401, 0.52).
narrative_ontology:measurement(magn_be_t474, magna_carta_clause_39__liberal_due_process_reading, base_extractiveness, 474, 0.44).
narrative_ontology:measurement(magn_be_t653, magna_carta_clause_39__liberal_due_process_reading, base_extractiveness, 653, 0.55).
narrative_ontology:measurement(magn_be_t810, magna_carta_clause_39__liberal_due_process_reading, base_extractiveness, 810, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(magn_su_t0, magna_carta_clause_39__liberal_due_process_reading, suppression_requirement, 0, 0.78).
narrative_ontology:measurement(magn_su_t75, magna_carta_clause_39__liberal_due_process_reading, suppression_requirement, 75, 0.72).
narrative_ontology:measurement(magn_su_t401, magna_carta_clause_39__liberal_due_process_reading, suppression_requirement, 401, 0.85).
narrative_ontology:measurement(magn_su_t474, magna_carta_clause_39__liberal_due_process_reading, suppression_requirement, 474, 0.62).
narrative_ontology:measurement(magn_su_t653, magna_carta_clause_39__liberal_due_process_reading, suppression_requirement, 653, 0.66).
narrative_ontology:measurement(magn_su_t810, magna_carta_clause_39__liberal_due_process_reading, suppression_requirement, 810, 0.72).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(magna_carta_clause_39__liberal_due_process_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(magna_carta_clause_39__liberal_due_process_reading, magna_carta_clause_39__feudal_prerogative_reading).
narrative_ontology:affects_constraint(magna_carta_clause_39__liberal_due_process_reading, magna_carta_clause_39__originalist_limitation_reading).

% DUAL FORMULATION NOTE:
% Constraint family magna_carta_clause_39: three readings of one kernel. The liberal reading is the operative legal baseline (incorporation, judicial review, habeas); the feudal and originalist readings are the historical-critical alternatives. They share the kernel and differ in extractiveness, victim set, and scope, so they are authored as separate stories linked here rather than as one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
