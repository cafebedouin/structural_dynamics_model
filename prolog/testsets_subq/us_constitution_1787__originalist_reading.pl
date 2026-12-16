% ============================================================================
% CONSTRAINT STORY: us_constitution_1787__originalist_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-05
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_us_constitution_1787__originalist_reading, []).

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
 *   constraint_id: us_constitution_1787__originalist_reading
 *   human_readable: Ratification-Fixed Constitutional Meaning (Originalist Reading)
 *   domain: legal/constitutional
 *
 * SUMMARY:
 *   The United States Constitution is a kernel: one persisting commitment
 *   that different parties read differently. This story instantiates only the
 *   originalist reading, in which constitutional meaning is fixed at
 *   ratification and the framers' intent binds interpretation. The constraint
 *   is a genuine coordination device: a public, ratified, written standard
 *   lets legislatures, courts, states, and citizens settle what the rules are
 *   without renegotiating them each generation, and it disciplines judges by
 *   demanding publicly checkable justification. It is also asymmetric. Its
 *   application requires deep historical inquiry, which constitutes a
 *   credentialed archive class; its boundary excludes claims whose categories
 *   did not exist in 1787; and it binds populations that never consented to
 *   the settlement it fixes. A sister reading (living_reading) would relocate
 *   the authority boundary to contemporary consensus; another
 *   (positivist_reading) would keep the text and drop the intent criterion.
 *
 * KEY AGENTS:
 *   - originalist_interpretive_coalition: Agenda setter (institutional/constrained) - administers the constraint and the standards of historical proof
 *   - credentialed_historical_archive_experts: Beneficiary (organized/mobile) - authority and resources constituted by the constraint's epistemic demands
 *   - settled_commercial_and_propertied_interests: Beneficiary (organized/mobile) - collects predictability from fixed meaning
 *   - modern_social_rights_claimants: Payer (powerless/constrained) - claims fall outside the ratification boundary
 *   - non_ratifying_populations_1787: Payer (powerless/trapped) - bound by a settlement they had no voice in
 *   - living_constitutionalist_jurists: Excluded (institutional/constrained) - premises inadmissible in the operative forum
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(us_constitution_1787__originalist_reading, 0.58).
domain_priors:suppression_score(us_constitution_1787__originalist_reading, 0.62).
domain_priors:theater_ratio(us_constitution_1787__originalist_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(us_constitution_1787__originalist_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(us_constitution_1787__originalist_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(us_constitution_1787__originalist_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(us_constitution_1787__originalist_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(us_constitution_1787__originalist_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(us_constitution_1787__originalist_reading, tangled_rope).
narrative_ontology:human_readable(us_constitution_1787__originalist_reading, "Ratification-Fixed Constitutional Meaning (Originalist Reading)").
narrative_ontology:topic_domain(us_constitution_1787__originalist_reading, "legal/constitutional").

domain_priors:requires_active_enforcement(us_constitution_1787__originalist_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(us_constitution_1787__originalist_reading, '8255f4dc-1df6-4694-8d24-b161e44d072c').
narrative_ontology:cs_kernel_codification('8255f4dc-1df6-4694-8d24-b161e44d072c', fixed_text).
narrative_ontology:cs_authority_grounding('8255f4dc-1df6-4694-8d24-b161e44d072c', lineage).
narrative_ontology:cs_interpretation_layer_present('8255f4dc-1df6-4694-8d24-b161e44d072c').
narrative_ontology:cs_reading_relation('8255f4dc-1df6-4694-8d24-b161e44d072c', us_constitution_1787__living_reading, coexists_with).
narrative_ontology:cs_reading_relation('8255f4dc-1df6-4694-8d24-b161e44d072c', us_constitution_1787__positivist_reading, influences).
narrative_ontology:cs_axiom('8255f4dc-1df6-4694-8d24-b161e44d072c', foundational, ratification_fixes_constitutional_meaning).
narrative_ontology:cs_axiom_status(ratification_fixes_constitutional_meaning, holdable).
narrative_ontology:cs_axiom_grounding('8255f4dc-1df6-4694-8d24-b161e44d072c', ratification_fixes_constitutional_meaning, conventional).
narrative_ontology:cs_axiom('8255f4dc-1df6-4694-8d24-b161e44d072c', foundational, framers_intent_authoritative_for_interpretation).
narrative_ontology:cs_axiom_status(framers_intent_authoritative_for_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('8255f4dc-1df6-4694-8d24-b161e44d072c', framers_intent_authoritative_for_interpretation, deontological).
narrative_ontology:cs_axiom('8255f4dc-1df6-4694-8d24-b161e44d072c', secondary, framers_specific_expectations_bind_outcomes).
narrative_ontology:cs_axiom_status(framers_specific_expectations_bind_outcomes, overridden).
narrative_ontology:cs_axiom_grounding('8255f4dc-1df6-4694-8d24-b161e44d072c', framers_specific_expectations_bind_outcomes, conventional).
narrative_ontology:cs_reference_frame('8255f4dc-1df6-4694-8d24-b161e44d072c', ratified_intent_fixed_meaning).
narrative_ontology:cs_drift_state('8255f4dc-1df6-4694-8d24-b161e44d072c', contemporary, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('8255f4dc-1df6-4694-8d24-b161e44d072c', '').
narrative_ontology:cs_kernel_id(us_constitution_1787__originalist_reading, us_constitution_1787).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(us_constitution_1787__originalist_reading, credentialed_historical_archive_experts).
narrative_ontology:constraint_beneficiary(us_constitution_1787__originalist_reading, settled_commercial_and_propertied_interests).
narrative_ontology:constraint_victim(us_constitution_1787__originalist_reading, modern_social_rights_claimants).
narrative_ontology:constraint_victim(us_constitution_1787__originalist_reading, non_ratifying_populations_1787).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the constraint: selects which historical materials count as authoritative evidence, writes opinions that fix meaning to ratification-era sources, and vets judicial appointments on methodological fidelity. It does not own the text, but it controls the operative reading of it and the standards of proof for historical claims. Its members cannot abandon the method without giving up professional identity and coalition standing, though individual judges modulate how strictly they apply it.
narrative_ontology:constraint_stakeholder(us_constitution_1787__originalist_reading, originalist_interpretive_coalition, agenda_setter,
    institutional, generational, constrained, national).

% Historians, legal scholars, and archivists whose expertise becomes load-bearing once meaning is fixed at ratification. They collect authority, funding, and access from being the gatekeepers of what the founding record shows. They do not run the constraint, but its epistemic demands constitute their market, and they can move between institutions and interpretive camps.
narrative_ontology:constraint_stakeholder(us_constitution_1787__originalist_reading, credentialed_historical_archive_experts, beneficiary,
    organized, generational, mobile, national).

% Firms, creditors, and property holders who benefit from a meaning fixed at ratification: contract, property, and jurisdictional rules do not shift with changing judicial sympathy. They collect the predictability without performing the historical work, and they can relocate, reallocate, or re-contract if stability declines.
narrative_ontology:constraint_stakeholder(us_constitution_1787__originalist_reading, settled_commercial_and_propertied_interests, beneficiary,
    organized, biographical, mobile, national).

% People seeking constitutional protection for injuries (labor rights, welfare entitlements, privacy, equality claims) that lack a ratified-era textual anchor. The forum answers that the meaning was settled before their category existed. They bear the cost of that boundary; their alternatives are legislative relief, state constitutions, or waiting for a different interpretive majority.
narrative_ontology:constraint_stakeholder(us_constitution_1787__originalist_reading, modern_social_rights_claimants, payer,
    powerless, biographical, constrained, national).

% Enslaved people, women, and the propertyless, bound by a settlement they had no voice in ratifying, and their descendants who inherit its fixed categories. The constraint's authority rests on ratification, but they were not ratifiers. Exit is unavailable in practice: the meaning is fixed at a moment that preceded their standing, and amendment requires consent from the structure that excluded them.
narrative_ontology:constraint_stakeholder(us_constitution_1787__originalist_reading, non_ratifying_populations_1787, payer,
    powerless, generational, trapped, national).

% Judges, professors, and advocates holding that constitutional meaning evolves with the polity. In the forum the constraint constitutes, their premises are formally inadmissible: arguments from contemporary values or moral progress do not count as constitutional reasons. They remain loud in the academy and the public sphere but cannot convert their position into an operative legal argument without translation into ratified-era terms.
narrative_ontology:constraint_stakeholder(us_constitution_1787__originalist_reading, living_constitutionalist_jurists, excluded,
    institutional, biographical, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(us_constitution_1787__originalist_reading, originalist_interpretive_coalition).
narrative_ontology:fixing_cost_class(us_constitution_1787__originalist_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Supplies a public, durable, written standard that settles what the fundamental rules are without renegotiation each generation; lets legislatures, courts, states, and citizens coordinate expectations across time; and disciplines judges by requiring justification from sources anyone can in principle inspect.
% TRANSFER_FUNCTION: Moves interpretive authority from the contemporary political majority and the living polity to the recorded commitments of the ratifying coalition and to the credentialed experts who reconstruct them, and correspondingly moves constitutional protection away from claims lacking a ratified-era anchor.
% ABSENT_VOICES: The populations bound but not represented at ratification (enslaved people, women, the propertyless) and contemporary claimants whose injuries were not constitutional categories in 1787. Both would object that the settlement's authority rests on a consent they never gave; both are structurally outside the interpretive forum even when physically present in the polity.
% DISAPPEARANCE_RATIONALE: Large bodies of doctrine, federalism boundaries, property and contract arrangements, and the courts' own legitimacy rest on the text's authority as ratified law. If ratification-fixed meaning vanished overnight as the operative standard, the settling function would migrate to contemporary majorities and to judicial updating, and the resulting renegotiation would touch every institution that relies on the current settlement.
% FOUNDING_PROBLEM: Colonial and Confederation experience: arbitrary executive and parliamentary power without a knowable fundamental law, and a weak center that could not settle obligations among states. The remedy was a ratified, written, public charter that fixed the rules and grounded them in consent.
% FOUNDING_PROBLEM_CORROBORATION: The originalist coalition attests the problem is live, citing discretionary judicial lawmaking as a return of arbitrary power. Outside the benefiting parties, legal historians document the founding-era concerns (state legislative supremacy, debt relief, charter politics) and living constitutionalists corroborate that the settling problem was real but attest it is now better solved by adaptive interpretation. No party outside the originalist coalition attests that ratification-fixed meaning is the remedy currently required.
narrative_ontology:disappearance_verdict(us_constitution_1787__originalist_reading, world_rearranges).
narrative_ontology:founding_problem_status(us_constitution_1787__originalist_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(us_constitution_1787__originalist_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(us_constitution_1787__originalist_reading, 'none', 1).
narrative_ontology:epsilon_provenance(us_constitution_1787__originalist_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(us_constitution_1787__originalist_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(us_constitution_1787__originalist_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(us_constitution_1787__originalist_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is 0.58: substantial but not total, because the constraint returns real coordination (settled rules, disciplined justification) while concentrating authority in the archive-reconstructing class and foreclosing claims outside the ratification boundary. Suppression is 0.62: Article V's supermajority requirements plus judicial supremacy make the arrangement hard to alter, and the constraint forecloses whole classes of argument rather than merely defeating them on the merits. Theater is 0.46: a growing share of originalist activity is historical display whose evidentiary standards are not those of professional historiography, and the record is routinely selected to support conclusions reached otherwise. Accessibility collapse is 0.55: once the premise that law is ratified meaning is accepted, living-constitutionalist argument loses its legal footing, though it survives as a theory of legitimacy and in state institutions. Resistance is 0.60: two centuries of precedent, an academy invested in other methods, and the claimants whose injuries fall outside the boundary actively resist. The claim (tangled rope) and the metrics are authored independently - the engine, not the claim, decides. The temporal series run on one shared grid (1787, 1868, 1937, 1973, 2010, 2026) so every tracked metric has a value at every examined point; base_extractiveness dips in the rights-expansion era and rises again as the boundary tightens, while theater and suppression requirements rise with the historical-display turn.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the constraint is a discipline that restores fidelity: coordination against judicial discretion, with historical work appearing as evidence-gathering rather than gatekeeping. From the payer seats the same structure presents as a wall: the forum's answer is that the meaning was settled before their category existed, and the historical inquiry that decides their case is conducted by experts whose standards the coalition controls. From the archive experts' seat it is both a market and a source of authority. The engine computes these seat differences from power, exit, and role data; this narrative does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The interpretive coalition sets and administers the constraint (agenda_setter, institutional power, constrained exit) and sits nearer the target end than a pure beneficiary because it is bound by the record it invokes: its members must justify outcomes in terms the historical evidence permits. Archive experts and settled commercial interests are beneficiaries without administrative role, near the beneficiary end. Modern rights claimants and the non-ratifying populations are targets: they bear the costs and have constrained or trapped exits. Living constitutionalist jurists are excluded from the operative forum and are recorded at institutional power to show that the exclusion is a structural fact about the forum, not about their general standing.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is rope (coordination with real returns) or snare (extraction wearing a coordination story). For coordination: the text is public, the method is auditable in principle, and unconstrained judicial updating has its own extraction profile. For extraction: the archive class is credentialed and self-recruiting, the boundary tracks 1787 categories, and the populations bound by the settlement were excluded from it. Tangled rope is the honest middle: the asymmetry is located in who controls the historical record, not in the text. If the archive were genuinely open and amendment genuinely usable, the same structure would grade as rope; if historical method were shown to have no constraining power at all, it would grade as snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the kernel us_constitution_1787 (the originalist reading). Where exactly do the sibling readings diverge structurally?',
    'Compare the sibling constraint files: the living reading relocates the authority boundary to contemporary consensus, which changes the victim set; the positivist reading keeps the text but drops the intent criterion, which changes the beneficiary set.',
    'If the disagreement is located in the authority boundary rather than in the text''s meaning, the three stories are not rival assessments of one constraint but three constraints with different epsilon values, and cross-reading comparisons of their metrics are comparisons of different objects.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the us_constitution_1787 kernel; sibling readings change what counts as constitutional reason.').

omega_variable(
    intent_vs_public_meaning_determinacy,
    'Is framers'' intent determinate enough to constrain interpretation, or does the historical record underdetermine so that interpreter discretion survives under a different name?',
    'Measure disagreement rates among self-identified originalist judges given identical historical records, and compare outcomes with public-meaning originalists on the same materials.',
    'If underdetermined, the extraction surface (archive gatekeeping plus selective citation) is larger than the coordination account claims, moving the classification further toward extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intent_vs_public_meaning_determinacy, empirical, 'Whether fixed intent actually constrains or merely relabels discretion.').

omega_variable(
    archive_authority_capture,
    'Do the epistemic demands on historical evidence concentrate authority in a credentialed class, or do they function as an open public check any citizen can audit?',
    'Track who actually produces the historical evidence admitted in litigation, whether amicus historians shift outcomes, and whether non-credentialed historical arguments ever prevail.',
    'Concentrated authority supports the beneficiary reading of the archive experts; open audit supports the coordination reading and would lower the extraction component.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(archive_authority_capture, empirical, 'Whether historical expertise is a gate or a public check.').

omega_variable(
    ratification_consent_boundary,
    'Does the ratification of 1787 bind those excluded from ratifying, and does that inherited obligation count as legitimate authority or as ongoing extraction?',
    'Normative analysis of consent-based authority under exclusion, combined with the actual amendment record and the supermajority structure of Article V.',
    'If the exclusion is dispositive, the victim set includes the whole non-ratifying polity and the extraction measure rises; if inherited legitimacy holds, they are ordinary governed persons and the victim set narrows to claimants with unratified-era injuries.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(ratification_consent_boundary, preference, 'Whether a settlement binds people who had no voice in it.').

omega_variable(
    pre_ratification_practice_legitimation,
    'If meaning is fixed at ratification, does the fixed meaning incorporate pre-1787 common-law practice, and what does that legitimate by default?',
    'Historical analysis of which common-law rules the ratifiers presupposed, plus comparison with the living reading''s treatment of the same materials.',
    'If the fixed meaning embeds pre-1787 practice, the constraint set is narrower than the text alone suggests and the victim set (non-ratifying populations) is confirmed rather than incidental.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(pre_ratification_practice_legitimation, conceptual, 'Whether ratification freezes inherited practice along with the text.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(us_constitution_1787__originalist_reading, 1787, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(us_c_tr_t1787, us_constitution_1787__originalist_reading, theater_ratio, 1787, 0.15).
narrative_ontology:measurement(us_c_tr_t1868, us_constitution_1787__originalist_reading, theater_ratio, 1868, 0.22).
narrative_ontology:measurement(us_c_tr_t1937, us_constitution_1787__originalist_reading, theater_ratio, 1937, 0.28).
narrative_ontology:measurement(us_c_tr_t1973, us_constitution_1787__originalist_reading, theater_ratio, 1973, 0.33).
narrative_ontology:measurement(us_c_tr_t2010, us_constitution_1787__originalist_reading, theater_ratio, 2010, 0.4).
narrative_ontology:measurement(us_c_tr_t2026, us_constitution_1787__originalist_reading, theater_ratio, 2026, 0.46).

% Extraction over time
narrative_ontology:measurement(us_c_be_t1787, us_constitution_1787__originalist_reading, base_extractiveness, 1787, 0.66).
narrative_ontology:measurement(us_c_be_t1868, us_constitution_1787__originalist_reading, base_extractiveness, 1868, 0.52).
narrative_ontology:measurement(us_c_be_t1937, us_constitution_1787__originalist_reading, base_extractiveness, 1937, 0.45).
narrative_ontology:measurement(us_c_be_t1973, us_constitution_1787__originalist_reading, base_extractiveness, 1973, 0.44).
narrative_ontology:measurement(us_c_be_t2010, us_constitution_1787__originalist_reading, base_extractiveness, 2010, 0.51).
narrative_ontology:measurement(us_c_be_t2026, us_constitution_1787__originalist_reading, base_extractiveness, 2026, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(us_c_su_t1787, us_constitution_1787__originalist_reading, suppression_requirement, 1787, 0.7).
narrative_ontology:measurement(us_c_su_t1868, us_constitution_1787__originalist_reading, suppression_requirement, 1868, 0.62).
narrative_ontology:measurement(us_c_su_t1937, us_constitution_1787__originalist_reading, suppression_requirement, 1937, 0.5).
narrative_ontology:measurement(us_c_su_t1973, us_constitution_1787__originalist_reading, suppression_requirement, 1973, 0.45).
narrative_ontology:measurement(us_c_su_t2010, us_constitution_1787__originalist_reading, suppression_requirement, 2010, 0.55).
narrative_ontology:measurement(us_c_su_t2026, us_constitution_1787__originalist_reading, suppression_requirement, 2026, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(us_constitution_1787__originalist_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(us_constitution_1787__originalist_reading, us_constitution_1787__living_reading).
narrative_ontology:affects_constraint(us_constitution_1787__originalist_reading, us_constitution_1787__positivist_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the us_constitution_1787 kernel: three readings of one persisting commitment. This file is the originalist reading (meaning fixed at ratification, intent binding). The living reading relocates the authority boundary to the contemporary polity; the positivist reading keeps the text and drops the intent criterion. They share a referent but not an epsilon: each reading assesses the same standing constitutional order by its own lights, so the three stories must be compared as readings, never averaged into one constraint.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
