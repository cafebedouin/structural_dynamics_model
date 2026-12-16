% ============================================================================
% CONSTRAINT STORY: naskh_principle__classical_abrogation
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-15
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_naskh_principle__classical_abrogation, []).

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
 *   constraint_id: naskh_principle__classical_abrogation
 *   human_readable: Classical Quranic Abrogation (Naskh) Supersession Principle
 *   domain: religious/legal/hermeneutic
 *
 * SUMMARY:
 *   Classical Islamic legal hermeneutics holds that where two Quranic verses
 *   address the same legal or theological matter with incompatible rulings,
 *   the later-revealed verse lifts the ruling of the earlier one (naskh). The
 *   doctrine presupposes that revelation order is establishable from
 *   occasion-of-revelation reports and Companion testimony, that the trained
 *   class can determine it, and that the mushaf preserves the abrogated verse
 *   for recitation and merit after its legal force is gone. This story
 *   instantiates ONE reading of the naskh kernel: classical supersession
 *   (siblings: contextual harmonization and progressive restriction).
 *   Structurally it is hybrid: it solves a real coordination problem, since
 *   incompatible rulings on wine, inheritance, waiting periods and the sword
 *   verse cannot all be practiced at once, and it concentrates adjudicative
 *   authority in a way that benefits the juristic class and the state
 *   adopting its code while costing lay and devotional readers their
 *   interpretive access. The claim/metric gap is authored deliberately: the
 *   claimed type and the metrics are independent facts, and the engine
 *   computes the seats.
 *
 * KEY AGENTS:
 *   - classical_mufassirun_jurists: primary agenda setter (institutional/constrained) - determine the nasikh/mansukh canon and collect the authority
 *   - state_legal_authority: beneficiary (institutional/mobile) - adopts the resolved code as enforceable law
 *   - chronology_report_transmitters: beneficiary and evidence supplier (moderate/constrained) - provide the revelation-order reports
 *   - quran_reciters_and_lay_believers: primary target (powerless/constrained) - receive rulings they cannot audit
 *   - sufi_contemplative_readers: target (organized/constrained) - keep abrogated verses spiritually operative under juristic discipline
 *   - quranist_textualist_movements: excluded (organized/constrained) - deny supersession and are kept out of the institutions
 *   - modern_academic_quran_scholars: analytical observer (analytical/analytical) - reclassify the canon from outside the tradition's authority
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(naskh_principle__classical_abrogation, 0.55).
domain_priors:suppression_score(naskh_principle__classical_abrogation, 0.6).
domain_priors:theater_ratio(naskh_principle__classical_abrogation, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(naskh_principle__classical_abrogation, extractiveness, 0.55).
narrative_ontology:constraint_metric(naskh_principle__classical_abrogation, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(naskh_principle__classical_abrogation, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(naskh_principle__classical_abrogation, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(naskh_principle__classical_abrogation, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(naskh_principle__classical_abrogation, tangled_rope).
narrative_ontology:human_readable(naskh_principle__classical_abrogation, "Classical Quranic Abrogation (Naskh) Supersession Principle").
narrative_ontology:topic_domain(naskh_principle__classical_abrogation, "religious/legal/hermeneutic").

domain_priors:requires_active_enforcement(naskh_principle__classical_abrogation).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(naskh_principle__classical_abrogation, 'b464039f-2be5-4a86-81d7-525883b39476').
narrative_ontology:cs_kernel_codification('b464039f-2be5-4a86-81d7-525883b39476', formalized).
narrative_ontology:cs_authority_grounding('b464039f-2be5-4a86-81d7-525883b39476', lineage).
narrative_ontology:cs_interpretation_layer_present('b464039f-2be5-4a86-81d7-525883b39476').
narrative_ontology:cs_reading_relation('b464039f-2be5-4a86-81d7-525883b39476', naskh_principle__contextual_harmonization, coexists_with).
narrative_ontology:cs_reading_relation('b464039f-2be5-4a86-81d7-525883b39476', naskh_principle__progressive_restriction, influences).
narrative_ontology:cs_axiom('b464039f-2be5-4a86-81d7-525883b39476', foundational, later_revelation_lifts_earlier_ruling).
narrative_ontology:cs_axiom_status(later_revelation_lifts_earlier_ruling, holdable).
narrative_ontology:cs_axiom_grounding('b464039f-2be5-4a86-81d7-525883b39476', later_revelation_lifts_earlier_ruling, theological).
narrative_ontology:cs_axiom('b464039f-2be5-4a86-81d7-525883b39476', foundational, revelation_order_determines_ruling_order).
narrative_ontology:cs_axiom_status(revelation_order_determines_ruling_order, holdable).
narrative_ontology:cs_axiom_grounding('b464039f-2be5-4a86-81d7-525883b39476', revelation_order_determines_ruling_order, empirically_contingent).
narrative_ontology:cs_axiom('b464039f-2be5-4a86-81d7-525883b39476', secondary, abrogated_verse_retains_recitation_and_merit).
narrative_ontology:cs_axiom_status(abrogated_verse_retains_recitation_and_merit, holdable).
narrative_ontology:cs_axiom_grounding('b464039f-2be5-4a86-81d7-525883b39476', abrogated_verse_retains_recitation_and_merit, theological).
narrative_ontology:cs_reference_frame('b464039f-2be5-4a86-81d7-525883b39476', classical_supersession_hierarchy).
narrative_ontology:cs_drift_state('b464039f-2be5-4a86-81d7-525883b39476', contemporary_source_critical_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('b464039f-2be5-4a86-81d7-525883b39476', '').
narrative_ontology:cs_kernel_id(naskh_principle__classical_abrogation, naskh_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(naskh_principle__classical_abrogation, classical_mufassirun_jurists).
narrative_ontology:constraint_beneficiary(naskh_principle__classical_abrogation, state_legal_authority).
narrative_ontology:constraint_beneficiary(naskh_principle__classical_abrogation, chronology_report_transmitters).
narrative_ontology:constraint_victim(naskh_principle__classical_abrogation, quran_reciters_and_lay_believers).
narrative_ontology:constraint_victim(naskh_principle__classical_abrogation, sufi_contemplative_readers).
narrative_ontology:constraint_vindicates(naskh_principle__classical_abrogation, quranic_internal_coherence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Determine which verses are nasikh and which mansukh from occasion-of-revelation reports, Companion testimony, and consensus; codify the canon in tafsir and usul al-fiqh manuals; teach and transmit it. The authority to say what a verse still legally means flows to them, and the discipline's categories are the shape of their professional life. Leaving the framework means abandoning the vocabulary in which their competence is defined.
narrative_ontology:constraint_stakeholder(naskh_principle__classical_abrogation, classical_mufassirun_jurists, agenda_setter,
    institutional, generational, constrained, continental).

% Adopts the jurists' resolved code as enforceable law in courts, marriage, inheritance and penalties, and receives a single authoritative reading that legitimates its ordinances. It can select among competing juristic determinations, so it has more room to move than the jurists do, though it depends on their class to administer whatever code it picks.
narrative_ontology:constraint_stakeholder(naskh_principle__classical_abrogation, state_legal_authority, beneficiary,
    institutional, generational, mobile, national).

% Transmit and evaluate the reports that fix revelation order ('this verse came before that one'). Their chains and assessments are the evidentiary base of every supersession claim, so demand for their material rises with the doctrine's authority. They also carry the burden of dating claims that frequently conflict with each other.
narrative_ontology:constraint_stakeholder(naskh_principle__classical_abrogation, chronology_report_transmitters, beneficiary,
    moderate, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(naskh_principle__classical_abrogation, chronology_report_transmitters, agenda_setter).

% Recite liturgically verses that may no longer carry legal force, and receive rulings whose derivation they are not equipped to audit. What the text means for them is settled by a class they cannot check. Leaving the interpretive community is possible but costs family, standing and identity.
narrative_ontology:constraint_stakeholder(naskh_principle__classical_abrogation, quran_reciters_and_lay_believers, payer,
    powerless, biographical, constrained, global).

% Treat the whole text, including verses declared legally abrogated, as spiritually operative, reading them as divine address rather than as legal command. They are tolerated but formally subordinate: the jurists concede that the abrogated verse retains merit while denying it regulative force, and the sufis' wider claims are disciplined by the same authority.
narrative_ontology:constraint_stakeholder(naskh_principle__classical_abrogation, sufi_contemplative_readers, payer,
    organized, biographical, constrained, regional).

% Hold that the Quran alone is legally authoritative and that no verse loses force to another. They were historically barred from teaching posts and at times prosecuted, and remain outside the institutions that produce the abrogation canon. If seated, they would contest each supersession claim individually.
narrative_ontology:constraint_stakeholder(naskh_principle__classical_abrogation, quranist_textualist_movements, excluded,
    organized, biographical, constrained, global).

% Reconstruct chronology from style, vocabulary and manuscript evidence rather than from occasion-of-revelation reports, and reclassify many classical abrogation identifications as specification or as unsupported. They bear little of the doctrine's cost and cannot directly alter its institutional authority.
narrative_ontology:constraint_stakeholder(naskh_principle__classical_abrogation, modern_academic_quran_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(naskh_principle__classical_abrogation, classical_mufassirun_jurists).
narrative_ontology:fixing_cost_class(naskh_principle__classical_abrogation, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a determinate method for cases where two verses on the same matter prescribe incompatible rulings, so that a single operative law can be practiced, and defends the text's internal consistency against the charge of self-contradiction.
% TRANSFER_FUNCTION: Moves interpretive authority, and the legal effect of particular verses, from the text and its ordinary reader to a class trained in chronology, occasion-of-revelation reports and legal classification; the earlier verse's ruling is transferred to the later one while its recitation stays in the mushaf.
% ABSENT_VOICES: Quranist textualists, harmonizing theologians who prefer specification over supersession, and contemplative readers who keep the abrogated verses spiritually operative would all contest the hierarchy; they sit outside the institutions that fix the canon, though their writings exist and circulate.
% DISAPPEARANCE_RATIONALE: Without a supersession rule, incompatible rulings on wine, inheritance shares, waiting periods and the sword verse would have to be settled by specification, by preferring one verse, or by practicing them in separate domains. The resulting legal systems would differ from classical fiqh, and the professional class that adjudicates the hierarchy would lose its central function.
% FOUNDING_PROBLEM: A twenty-three-year revelation produced changing rulings on the same subjects, while the community needed one practiceable law and faced polemic that the scripture contradicts itself.
% FOUNDING_PROBLEM_CORROBORATION: Classical tafsir and usul literature (al-Shafi'i's Risala, al-Nahhas, al-Suyuti) attests the problem from inside the tradition, and modern source-critical scholarship attests independently that chronology is real and that many classical identifications are not. No source outside the beneficiary set attests that chronological supersession is the best solution to the problem rather than one solution among several.
narrative_ontology:disappearance_verdict(naskh_principle__classical_abrogation, world_rearranges).
narrative_ontology:founding_problem_status(naskh_principle__classical_abrogation, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(naskh_principle__classical_abrogation, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(naskh_principle__classical_abrogation, 'none', 1).
narrative_ontology:epsilon_provenance(naskh_principle__classical_abrogation, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(naskh_principle__classical_abrogation_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(naskh_principle__classical_abrogation, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(naskh_principle__classical_abrogation_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.55) is substantial because the constraint removes legal force from verses and transfers adjudication to an interpretive class, and because the canon's instability, classical counts running from well over a hundred (al-Nahhas) down to roughly two dozen (al-Suyuti) and lower in modern works, shows the output is set by interpreters rather than by the text. Suppression (0.60) is institutional rather than physical: harmonizing, quranist and Sufi alternatives were excluded from teaching and adjudication while the abrogated verses stayed in the mushaf and remained recited. Theater ratio (0.40) reflects the large share of canonical pairs that classical reductions and modern source-criticism reclassify as specification or as unsupported. Accessibility collapse (0.60): once the chronology principle is internalized, plain-sense readings of the earlier verse are hard to recover, though contextual alternatives remain publicly available. Resistance (0.50): the doctrine has faced continuous internal criticism. Temporal series are on one shared Hijri-century grid (0-1400): extraction and enforcement capacity rise with institutional codification and state adoption, theater peaks in the scholastic expansion era, and both modestly decline under modern pluralization.
 *
 * PERSPECTIVAL GAP:
 *   Seat divergence is structural. From the mujtahid's seat the arrangement is coordination: the text is made coherent and practice becomes possible, and the hierarchy is a service he maintains. From the lay reciter's seat the same arrangement is an authority over what the text says, unverifiable from where she stands. From the state's seat it is a legitimating technology that settles disputes without the state having to adjudicate them. From the quranist's seat it is exclusion: the rule that decides the text's meaning is guarded by institutions that do not admit him. The engine computes these divergences from declared power and exit; the story does not classify the seats.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries sit toward the low-d end. The jurist-exegetes adjudicate and are the seat the gains accrue to; the state gains a determinate law without bearing the interpretive cost; the chronology transmitters see demand for their material rise with the doctrine's authority. Victims sit toward the high-d end. Lay reciters and believers receive the ruling and cannot audit it, and their exit is constrained by community and identity; contemplative Sufi readers are tolerated but disciplined, with constrained exit as well. Quranist movements are excluded rather than coordinated: their absence is authored as role=excluded and stays commentary-grade, never a classification override.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate question is whether the constraint still serves the problem it was built for. The founding problem is contested in status: jurists hold it live, while quranist and modern critics hold that the classical method is no longer the best available solution and that most of the canon was never supersession. Reading this as coordination without extraction would mislabel the authority concentration; reading it as pure extraction would erase the genuine legal problem solved. The hybrid claim preserves both, and the omega on the naskh/takhsis boundary records the remaining uncertainty rather than resolving it by fiat.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This story is the classical_abrogation reading of kernel naskh_principle. What would the sibling readings change structurally, and where is the disagreement located?',
    'Cross-reading comparison within the constraint family: the three readings share the kernel verses but differ on what the earlier verse becomes. Under contextual_harmonization it remains valid but contextually specified; under progressive_restriction it remains a pedagogical stage in a movement toward restriction; under this reading its ruling is lifted while its recitation remains.',
    'If a sibling reading is adopted, the victim set relocates: the juristic class loses its adjudicative monopoly (classical), or extraction shifts from lay readers to the gatekeepers (contextual), or the theological cost is reassessed as pedagogy rather than incoherence (progressive). The extractiveness authored here is indexed to this reading, not to the kernel.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer-axis record: one reading of the naskh_principle kernel among three.').

omega_variable(
    naskh_versus_takhsis_boundary,
    'Are classical abrogation verdicts genuine chronological supersession, or contextual specification (takhsis) and qualification misclassified under the abrogation label?',
    'Case-by-case source-critical review of each nasikh/mansukh pair: does the later verse actually negate the earlier ruling, or does it add a condition, exception or audience restriction that leaves the earlier verse operative in its own scope? Compare with the occasion-of-revelation reports and with the tradition''s own reductions of the canon.',
    'If most cases are specification, the doctrine''s genuine coordination output is small and the bulk of its measured extraction is authority concentration rather than legal resolution, moving the constraint from hybrid coordination/extraction toward pure extraction.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(naskh_versus_takhsis_boundary, conceptual, 'Whether the abrogation canon is supersession or relabeled specification.').

omega_variable(
    chronology_report_reliability,
    'How reliable is the occasion-of-revelation chronology on which every supersession claim depends?',
    'Isnad criticism of the dating reports plus independent stylistic and vocabulary-based dating; where sources disagree about a verse''s date, the supersession direction is indeterminate.',
    'If unreliable, the hierarchy is underdetermined by evidence and settled by juristic preference or consensus, which strengthens the extraction reading; if reliable, the coordination function is correspondingly stronger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(chronology_report_reliability, empirical, 'Reliability of the revelation-order reports grounding supersession.').

omega_variable(
    primary_cost_bearer,
    'Is the primary cost-bearer the lay believer whose reading is pre-empted, the interpretive community whose readings are displaced, or the theological coherence of the text?',
    'Comparative measure of foreclosed alternatives per seat: how much lay exegesis is pre-empted versus how much organized dissent was institutionally excluded, and which agents themselves report the cost.',
    'Determines whether the victim set should weight powerless lay agents or organized excluded interpreters, which changes the directionality profile and the seat-level classification.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(primary_cost_bearer, conceptual, 'Which seat carries the constraint''s primary cost.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(naskh_principle__classical_abrogation, 0, 1400).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nask_tr_t0, naskh_principle__classical_abrogation, theater_ratio, 0, 0.12).
narrative_ontology:measurement(nask_tr_t200, naskh_principle__classical_abrogation, theater_ratio, 200, 0.2).
narrative_ontology:measurement(nask_tr_t400, naskh_principle__classical_abrogation, theater_ratio, 400, 0.3).
narrative_ontology:measurement(nask_tr_t600, naskh_principle__classical_abrogation, theater_ratio, 600, 0.38).
narrative_ontology:measurement(nask_tr_t800, naskh_principle__classical_abrogation, theater_ratio, 800, 0.45).
narrative_ontology:measurement(nask_tr_t1000, naskh_principle__classical_abrogation, theater_ratio, 1000, 0.5).
narrative_ontology:measurement(nask_tr_t1200, naskh_principle__classical_abrogation, theater_ratio, 1200, 0.46).
narrative_ontology:measurement(nask_tr_t1400, naskh_principle__classical_abrogation, theater_ratio, 1400, 0.4).

% Extraction over time
narrative_ontology:measurement(nask_be_t0, naskh_principle__classical_abrogation, base_extractiveness, 0, 0.3).
narrative_ontology:measurement(nask_be_t200, naskh_principle__classical_abrogation, base_extractiveness, 200, 0.36).
narrative_ontology:measurement(nask_be_t400, naskh_principle__classical_abrogation, base_extractiveness, 400, 0.42).
narrative_ontology:measurement(nask_be_t600, naskh_principle__classical_abrogation, base_extractiveness, 600, 0.46).
narrative_ontology:measurement(nask_be_t800, naskh_principle__classical_abrogation, base_extractiveness, 800, 0.5).
narrative_ontology:measurement(nask_be_t1000, naskh_principle__classical_abrogation, base_extractiveness, 1000, 0.53).
narrative_ontology:measurement(nask_be_t1200, naskh_principle__classical_abrogation, base_extractiveness, 1200, 0.55).
narrative_ontology:measurement(nask_be_t1400, naskh_principle__classical_abrogation, base_extractiveness, 1400, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(nask_su_t0, naskh_principle__classical_abrogation, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(nask_su_t200, naskh_principle__classical_abrogation, suppression_requirement, 200, 0.42).
narrative_ontology:measurement(nask_su_t400, naskh_principle__classical_abrogation, suppression_requirement, 400, 0.52).
narrative_ontology:measurement(nask_su_t600, naskh_principle__classical_abrogation, suppression_requirement, 600, 0.62).
narrative_ontology:measurement(nask_su_t800, naskh_principle__classical_abrogation, suppression_requirement, 800, 0.68).
narrative_ontology:measurement(nask_su_t1000, naskh_principle__classical_abrogation, suppression_requirement, 1000, 0.7).
narrative_ontology:measurement(nask_su_t1200, naskh_principle__classical_abrogation, suppression_requirement, 1200, 0.62).
narrative_ontology:measurement(nask_su_t1400, naskh_principle__classical_abrogation, suppression_requirement, 1400, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(naskh_principle__classical_abrogation, enforcement_mechanism).
narrative_ontology:affects_constraint(naskh_principle__classical_abrogation, naskh_principle__contextual_harmonization).
narrative_ontology:affects_constraint(naskh_principle__classical_abrogation, naskh_principle__progressive_restriction).

% DUAL FORMULATION NOTE:
% The naskh_principle kernel is decomposed into three linked readings per the epsilon-invariance principle: classical_abrogation (earlier ruling lifted), contextual_harmonization (earlier verse valid in its context), progressive_restriction (earlier ruling retained as a pedagogical stage). The same verse pair can be labelled 'abrogated' under one reading and 'specified' under another, which is precisely the observable-dependence the decomposition exists to expose: each reading authors its own extractiveness, its own beneficiary/victim structure and its own drift.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
