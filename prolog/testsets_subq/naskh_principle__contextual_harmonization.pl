% ============================================================================
% CONSTRAINT STORY: naskh_principle__contextual_harmonization
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_naskh_principle__contextual_harmonization, []).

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
 *   constraint_id: naskh_principle__contextual_harmonization
 *   human_readable: Contextual Harmonization of the Quranic Corpus
 *   domain: religious/legal/hermeneutics
 *
 * SUMMARY:
 *   This story instantiates the contextual_harmonization reading of the
 *   naskh_principle kernel. The constraint it describes is the standing
 *   interpretive arrangement in which the Quranic corpus is treated as a
 *   single fixed text whose statements remain operative within the revelatory
 *   and situational contexts that address them, so apparent conflict between
 *   statements is resolved by specifying which context governs rather than by
 *   declaring an earlier statement superseded. Assessed by the reading's own
 *   lights, the arrangement is a genuine coordination achievement: nothing in
 *   the received text is discarded, and heterogeneous circumstances can be
 *   guided by one corpus. It is also an authority transfer: someone must
 *   decide which context a verse governs, and that decision concentrates
 *   discretion in the exegetical and legal-theoretical class while deferring
 *   closure on courts, muftis, and ordinary believers. The metrics are
 *   authored independently of the claim, as judgmental estimates; the
 *   interval 1900 to 2025 is an abstract index over the modern institutional
 *   history of the method, not a set of measured observations.
 *
 * KEY AGENTS:
 *   - contextualist_mufassirun: agenda setter and beneficiary (organized/mobile) - administer context specification and accrue interpretive authority
 *   - usul_al_fiqh_theorists: beneficiary (organized/mobile) - gain doctrinal discretion from the retained validity of every verse
 *   - muftis_and_qadis: payer (institutional/constrained) - must close questions the principle keeps open
 *   - lay_believers_seeking_rulings: payer (powerless/constrained) - receive conditional answers they cannot audit
 *   - closure_authority_jurists: payer (powerful/constrained) - standing rests on definitive rulings that specification reopens
 *   - women_subject_to_derived_family_law: excluded (powerless/constrained) - governed by specifications they do not make
 *   - secular_quranic_studies_scholars: analytical observer (analytical/analytical) - can see the structure without holding authority in it
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(naskh_principle__contextual_harmonization, 0.48).
domain_priors:suppression_score(naskh_principle__contextual_harmonization, 0.4).
domain_priors:theater_ratio(naskh_principle__contextual_harmonization, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(naskh_principle__contextual_harmonization, extractiveness, 0.48).
narrative_ontology:constraint_metric(naskh_principle__contextual_harmonization, suppression_requirement, 0.4).
narrative_ontology:constraint_metric(naskh_principle__contextual_harmonization, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(naskh_principle__contextual_harmonization, accessibility_collapse, 0.35).
narrative_ontology:constraint_metric(naskh_principle__contextual_harmonization, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(naskh_principle__contextual_harmonization, tangled_rope).
narrative_ontology:human_readable(naskh_principle__contextual_harmonization, "Contextual Harmonization of the Quranic Corpus").
narrative_ontology:topic_domain(naskh_principle__contextual_harmonization, "religious/legal/hermeneutics").

domain_priors:requires_active_enforcement(naskh_principle__contextual_harmonization).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(naskh_principle__contextual_harmonization, 'b75395fd-8d85-4cc1-8651-58fb88e53888').
narrative_ontology:cs_kernel_codification('b75395fd-8d85-4cc1-8651-58fb88e53888', fixed_text).
narrative_ontology:cs_authority_grounding('b75395fd-8d85-4cc1-8651-58fb88e53888', practice).
narrative_ontology:cs_interpretation_layer_present('b75395fd-8d85-4cc1-8651-58fb88e53888').
narrative_ontology:cs_reading_relation('b75395fd-8d85-4cc1-8651-58fb88e53888', naskh_principle__classical_abrogation, influences).
narrative_ontology:cs_reading_relation('b75395fd-8d85-4cc1-8651-58fb88e53888', naskh_principle__progressive_restriction, coexists_with).
narrative_ontology:cs_axiom('b75395fd-8d85-4cc1-8651-58fb88e53888', foundational, context_specification_governs_apparent_conflict).
narrative_ontology:cs_axiom_status(context_specification_governs_apparent_conflict, holdable).
narrative_ontology:cs_axiom_grounding('b75395fd-8d85-4cc1-8651-58fb88e53888', context_specification_governs_apparent_conflict, theological).
narrative_ontology:cs_axiom('b75395fd-8d85-4cc1-8651-58fb88e53888', secondary, all_verses_retain_contextual_legal_potential).
narrative_ontology:cs_axiom_status(all_verses_retain_contextual_legal_potential, holdable).
narrative_ontology:cs_axiom_grounding('b75395fd-8d85-4cc1-8651-58fb88e53888', all_verses_retain_contextual_legal_potential, instrumental).
narrative_ontology:cs_reference_frame('b75395fd-8d85-4cc1-8651-58fb88e53888', context_indexed_unity_frame).
narrative_ontology:cs_drift_state('b75395fd-8d85-4cc1-8651-58fb88e53888', contemporary_statutory_fiqh, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('b75395fd-8d85-4cc1-8651-58fb88e53888', '').
narrative_ontology:cs_kernel_id(naskh_principle__contextual_harmonization, naskh_principle).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(naskh_principle__contextual_harmonization, contextualist_mufassirun).
narrative_ontology:constraint_beneficiary(naskh_principle__contextual_harmonization, usul_al_fiqh_theorists).
narrative_ontology:constraint_victim(naskh_principle__contextual_harmonization, muftis_and_qadis).
narrative_ontology:constraint_victim(naskh_principle__contextual_harmonization, lay_believers_seeking_rulings).
narrative_ontology:constraint_victim(naskh_principle__contextual_harmonization, closure_authority_jurists).
narrative_ontology:constraint_vindicates(naskh_principle__contextual_harmonization, quranic_internal_coherence_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exegetes who hold that each verse addresses a specific revelatory situation, and who do the work of matching verses to contexts. Their standing comes from being the ones able to say which circumstance a verse governs, so each new question routes through them. Their skills carry to other interpretive frameworks, so their position is mobile, but their authority inside this one depends on the method being accepted.
narrative_ontology:constraint_stakeholder(naskh_principle__contextual_harmonization, contextualist_mufassirun, agenda_setter,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(naskh_principle__contextual_harmonization, contextualist_mufassirun, beneficiary).

% Legal theorists who systematize the rules of interpretation: when a general statement is specified by a particular one, when a context limits an imperative, how the devices are ranked. They collect the doctrinal discretion the principle creates, since every retained verse is material for a legal argument. They are organized transnationally and can move between schools and jurisdictions.
narrative_ontology:constraint_stakeholder(naskh_principle__contextual_harmonization, usul_al_fiqh_theorists, beneficiary,
    organized, generational, mobile, global).
narrative_ontology:stakeholder_secondary_role(naskh_principle__contextual_harmonization, usul_al_fiqh_theorists, agenda_setter).

% Officials who must give an answer or decide a case. They inherit a corpus in which any verse may be re-specified, so a questioner who wants one ruling receives a conditional one, and a judge who rules is exposed to the objection that the wrong context was chosen. Their exit is constrained: they are appointed to decide, not to defer, and they cannot leave the text they administer.
narrative_ontology:constraint_stakeholder(naskh_principle__contextual_harmonization, muftis_and_qadis, payer,
    institutional, biographical, constrained, national).

% Ordinary believers who ask what they are obliged to do and receive answers that depend on circumstances they cannot always identify, from specialists they cannot easily audit. They bear the practical cost of an unresolved question and have little ability to demand a different method; their exit is limited to choosing a different mufti.
narrative_ontology:constraint_stakeholder(naskh_principle__contextual_harmonization, lay_believers_seeking_rulings, payer,
    powerless, biographical, constrained, global).

% Jurists whose standing rests on being able to end a question definitively: to declare a matter settled and binding. When verses stay live in context, every settlement is provisional and reopenable, so their determinations are treated as one reading among others. They cannot exit into a different method without surrendering the standing that the method gave them.
narrative_ontology:constraint_stakeholder(naskh_principle__contextual_harmonization, closure_authority_jurists, payer,
    powerful, generational, constrained, global).

% Women whose marriage, divorce, maintenance, and custody are governed by rulings derived from verses whose contexts are specified by others. They live with the output of the specification process and have almost no seat in it. The rulings reach them through state law and local courts, which is why their scope is national rather than global.
narrative_ontology:constraint_stakeholder(naskh_principle__contextual_harmonization, women_subject_to_derived_family_law, excluded,
    powerless, biographical, constrained, national).

% Academics in religious studies departments who study the corpus historically and philologically without doctrinal commitment. They can see the full structure of the specification process, compare it with other legal hermeneutics, and document its effects, but they exercise no authority inside it.
narrative_ontology:constraint_stakeholder(naskh_principle__contextual_harmonization, secular_quranic_studies_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(naskh_principle__contextual_harmonization, contextualist_mufassirun).
narrative_ontology:fixing_cost_class(naskh_principle__contextual_harmonization, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Reconciles apparently conflicting statements in one authoritative fixed text without declaring any part of it inoperative, by assigning each statement to the revelatory and situational context that addresses it, so a single corpus can guide conduct across heterogeneous circumstances.
% TRANSFER_FUNCTION: Moves interpretive authority from those who can date revelation to those who can reconstruct context, and shifts the cost of unresolved questions from the scholarly class to the officials and laypeople who must act on them.
% ABSENT_VOICES: Women governed by verse-derived family law and lay believers without exegetical training would object to which contexts are recognized and to who gets to name them, but neither sits among the specifying exegetes.
% DISAPPEARANCE_RATIONALE: If the principle vanished overnight, jurists would return to supersession or to unrestricted discretion, the cohort of context-specifying exegetes would lose its distinctive authority, courts would gain closure but lose the coherence justification for the corpus, and the harmonization literature would become methodologically orphaned. Ordinary conduct would not change at once, but the institutions that produce rulings would reorganize around a different resolution device within a generation.
% FOUNDING_PROBLEM: How a single fixed revealed text can govern heterogeneous and changing circumstances without declaring parts of itself inoperative or contradictory.
% FOUNDING_PROBLEM_CORROBORATION: Attested outside the beneficiary set by historians of Islamic legal theory, who document that contextual specification already operated within classical usul al-fiqh alongside other resolution devices, and by adjudicating courts, which must decide which verse governs a concrete circumstance.
narrative_ontology:disappearance_verdict(naskh_principle__contextual_harmonization, world_rearranges).
narrative_ontology:founding_problem_status(naskh_principle__contextual_harmonization, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(naskh_principle__contextual_harmonization, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(naskh_principle__contextual_harmonization, 'none', 1).
narrative_ontology:epsilon_provenance(naskh_principle__contextual_harmonization, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(naskh_principle__contextual_harmonization_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(naskh_principle__contextual_harmonization, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(naskh_principle__contextual_harmonization_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Scores are structural judgments, not tuned targets. Extractiveness 0.48: the arrangement's extraction is interpretive authority and deferred closure rather than material transfer, so it is moderate rather than high, but it is real because the specification decision is made by seats that do not bear its consequences. Suppression 0.40: exclusion operates through credentialing, curricula, and the interpretive closure of alternatives rather than through force; it is a raw structural property and is not scaled by scope. Theater 0.35: most harmonization work is functional, since it does resolve apparent conflicts, with a residual apologetic layer that presents contested specification choices as neutral philology. Accessibility collapse 0.35: competing resolution devices remain available and widely understood, so alternatives do not disappear once the principle is understood. Resistance 0.55: closure-oriented jurists and lay demand for determinate answers actively resist the deferral. The temporal series share one grid (1900, 1925, 1950, 1975, 2000, 2012, 2025): extraction rises with the method's institutional spread, theater declines as it matures past its apologetic phase, and suppression rises with twentieth-century centralization of fatwa issuance and accreditation. The drift state records practice_drift because institutional practice has moved while the authority structure presents the shift as continuity: specification is acknowledged as a classical device, but its rise to the governing device is not acknowledged.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a service: nothing is discarded and every question can be answered by identifying a context. From the payer seats the same arrangement is a deferral: the answer arrives as a condition, and the power to name the condition sits elsewhere. From the closure-authority seat it is a direct transfer of standing. The engine computes this divergence from the authored structural data; the claimed type does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   The specification-holding seats (contextualist_mufassirun, usul_al_fiqh_theorists) are the beneficiaries: the constraint subsidizes them with discretion and institutional standing, and their exit is mobile because their skills transfer to other interpretive frameworks. The seats that must act on a specified text (muftis_and_qadis, lay_believers_seeking_rulings, closure_authority_jurists) are the targets: they bear the cost of non-closure and cannot exit the text that governs them, so their directionality sits toward the target end. women_subject_to_derived_family_law are excluded from the specifying conversation while being governed by its output, which is the maximal target position with no beneficiary offset.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading presents itself as pure coordination, and its extraction is easy to miss because no one is deprived of a verse. The extraction is instead the transfer of specification authority and the deferral of closure. Reading it as pure extraction, a clerical power grab, would erase the genuine coordination service: without some principle of reconciliation the corpus cannot be applied coherently. The hybrid claim keeps both facts: the same institution that maintains the text's usability also collects the authority that usability requires someone to hold. The R5 mismatch check is informative here: the founding problem is live rather than dead, so the arrangement's persistence is not a zombie signature.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the disagreement between this reading and its sibling readings of the naskh kernel located structurally?',
    'Author the sibling readings as separate stories (classical_abrogation, progressive_restriction) and compare their beneficiary and victim sets and their extractiveness against this one.',
    'If the siblings share this reading''s extraction profile, the kernel-level arrangement rather than the reading is doing the work and the readings are not distinct constraints; if their beneficiary sets differ as expected (chronology-credentialed jurists under abrogation; pedagogically oriented reformers under progressive restriction), the decomposition is validated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This story is the contextual_harmonization reading of naskh_principle; a sibling reading would relocate the disagreement at which verses count as context-bounded versus superseded, and therefore at who holds the authority to specify contexts.').

omega_variable(
    indeterminacy_incidence,
    'Is the deferred-closure cost of contextual specification borne principally by lay consultees or by adjudicating jurists?',
    'Empirical study of fatwa and court records: how often contextualist answers leave the questioner without a determinate ruling, and how often courts override a specification.',
    'If the cost concentrates on lay consultees, the constraint is more extractive than the base metric suggests for the powerless seat and the specialist beneficiary set widens; if it concentrates on jurists, the extraction is intra-elite and the lay seat is closer to symmetric.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(indeterminacy_incidence, empirical, 'Who actually pays for unresolved specification.').

omega_variable(
    harmonization_determinacy_tradeoff,
    'Does retaining every verse as context-valid increase or decrease the practical determinacy of legal outcomes?',
    'Compare jurisdictions or schools where contextual specification is dominant against those where supersession is dominant, on appellate reversal rates and litigant-visible outcome variance.',
    'If determinacy is net higher under specification (more verses yield finer context-matching), the arrangement sits nearer pure coordination; if lower (any verse can be re-contextualized), the extraction from payer seats is understated by the base metric.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(harmonization_determinacy_tradeoff, conceptual, 'Whether coherence-preservation helps or hurts outcome predictability.').

omega_variable(
    interpretive_authority_concentration,
    'Is the authority to specify contexts genuinely distributed across the scholarly community, or concentrated in state-credentialed institutions?',
    'Map fatwa licensing, seminary accreditation, and publication access across jurisdictions, and trace who is permitted to issue binding specification.',
    'Concentration would push the institutional seats toward the beneficiary end and make the arrangement read as more extractive; genuine distribution would support the coordination reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_authority_concentration, empirical, 'Whether specification power is plural or centralized.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(naskh_principle__contextual_harmonization, 1900, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(nask_tr_t1900, naskh_principle__contextual_harmonization, theater_ratio, 1900, 0.5).
narrative_ontology:measurement(nask_tr_t1925, naskh_principle__contextual_harmonization, theater_ratio, 1925, 0.48).
narrative_ontology:measurement(nask_tr_t1950, naskh_principle__contextual_harmonization, theater_ratio, 1950, 0.44).
narrative_ontology:measurement(nask_tr_t1975, naskh_principle__contextual_harmonization, theater_ratio, 1975, 0.4).
narrative_ontology:measurement(nask_tr_t2000, naskh_principle__contextual_harmonization, theater_ratio, 2000, 0.37).
narrative_ontology:measurement(nask_tr_t2012, naskh_principle__contextual_harmonization, theater_ratio, 2012, 0.36).
narrative_ontology:measurement(nask_tr_t2025, naskh_principle__contextual_harmonization, theater_ratio, 2025, 0.35).

% Extraction over time
narrative_ontology:measurement(nask_be_t1900, naskh_principle__contextual_harmonization, base_extractiveness, 1900, 0.28).
narrative_ontology:measurement(nask_be_t1925, naskh_principle__contextual_harmonization, base_extractiveness, 1925, 0.32).
narrative_ontology:measurement(nask_be_t1950, naskh_principle__contextual_harmonization, base_extractiveness, 1950, 0.36).
narrative_ontology:measurement(nask_be_t1975, naskh_principle__contextual_harmonization, base_extractiveness, 1975, 0.4).
narrative_ontology:measurement(nask_be_t2000, naskh_principle__contextual_harmonization, base_extractiveness, 2000, 0.44).
narrative_ontology:measurement(nask_be_t2012, naskh_principle__contextual_harmonization, base_extractiveness, 2012, 0.46).
narrative_ontology:measurement(nask_be_t2025, naskh_principle__contextual_harmonization, base_extractiveness, 2025, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(nask_su_t1900, naskh_principle__contextual_harmonization, suppression_requirement, 1900, 0.26).
narrative_ontology:measurement(nask_su_t1925, naskh_principle__contextual_harmonization, suppression_requirement, 1925, 0.28).
narrative_ontology:measurement(nask_su_t1950, naskh_principle__contextual_harmonization, suppression_requirement, 1950, 0.32).
narrative_ontology:measurement(nask_su_t1975, naskh_principle__contextual_harmonization, suppression_requirement, 1975, 0.35).
narrative_ontology:measurement(nask_su_t2000, naskh_principle__contextual_harmonization, suppression_requirement, 2000, 0.38).
narrative_ontology:measurement(nask_su_t2012, naskh_principle__contextual_harmonization, suppression_requirement, 2012, 0.39).
narrative_ontology:measurement(nask_su_t2025, naskh_principle__contextual_harmonization, suppression_requirement, 2025, 0.4).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(naskh_principle__contextual_harmonization, information_standard).
narrative_ontology:affects_constraint(naskh_principle__contextual_harmonization, naskh_principle__classical_abrogation).
narrative_ontology:affects_constraint(naskh_principle__contextual_harmonization, naskh_principle__progressive_restriction).

% DUAL FORMULATION NOTE:
% The naskh_principle kernel is decomposed into three readings. Each is a separate constraint with its own extractiveness, beneficiary set, and stakeholders; they are linked rather than merged because the same fixed text supports structurally different authority arrangements depending on which reading governs.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
