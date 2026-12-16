% ============================================================================
% CONSTRAINT STORY: correct_latin__continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_correct_latin__continuity_reading, []).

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
 *   constraint_id: correct_latin__continuity_reading
 *   human_readable: Classical-Normative Standard of Correct Latin
 *   domain: linguistic/historical-philological
 *
 * SUMMARY:
 *   This constraint is the standing arrangement for adjudicating correct
 *   Latin, and this story is one reading of it: the continuity reading, which
 *   holds that correct Latin is what continuous living practice transmits,
 *   and that medieval Latin is legitimate evolved Classical Latin rather than
 *   corruption. The arrangement under contest is the Classical-normative
 *   standard consolidated in the humanist reforms and carried through
 *   print-era pedagogy, critical editions, and academic and ecclesiastical
 *   credentialing. Read through continuity, that arrangement solves a real
 *   coordination problem, a shared learned medium across a millennium of
 *   vernacular divergence, while extracting from exactly the people who kept
 *   the medium alive: medieval authors, monastic scribes, and every learner
 *   required to imitate a reconstructed norm. The reading's structural delta
 *   is that medieval forms enter the legitimate usage set, no rupture is
 *   posited between the Classical and medieval periods, and reform is
 *   internal adjustment rather than external reconstruction. The claim and
 *   the metrics are authored independently: the arrangement is claimed as
 *   tangled rope, a genuine coordination function with asymmetric extraction,
 *   while the metrics describe substantially extractive and actively enforced
 *   operation. The engine measures that divergence; it is not reconciled
 *   here.
 *
 * KEY AGENTS:
 *   - humanist_philologists: agenda setter (powerful/constrained) - administer the Classical standard and hold the reconstructive authority
 *   - classical_latin_pedagogical_institutions: beneficiary (institutional/constrained) - collect the credential value the standard produces
 *   - medieval_latin_authors: payer (moderate/identity_locked) - produced the corpus in the continuous medium and were later classified as barbarous
 *   - monastic_scribal_communities: payer (powerless/constrained) - performed the transmission their usage is blamed for
 *   - latin_learners: payer (powerless/constrained) - bear the cost of conformity to a reconstructed norm
 *   - living_latin_practitioners: excluded (moderate/constrained) - would argue for a usage-based criterion but hold no seat in standard setting
 *   - historical_linguists: analytical observer (analytical/analytical) - document continuity without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(correct_latin__continuity_reading, 0.62).
domain_priors:suppression_score(correct_latin__continuity_reading, 0.7).
domain_priors:theater_ratio(correct_latin__continuity_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(correct_latin__continuity_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(correct_latin__continuity_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(correct_latin__continuity_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(correct_latin__continuity_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(correct_latin__continuity_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(correct_latin__continuity_reading, tangled_rope).
narrative_ontology:human_readable(correct_latin__continuity_reading, "Classical-Normative Standard of Correct Latin").
narrative_ontology:topic_domain(correct_latin__continuity_reading, "linguistic/historical-philological").

domain_priors:requires_active_enforcement(correct_latin__continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(correct_latin__continuity_reading, 'def01af1-7769-488b-a47d-cb04b4231696').
narrative_ontology:cs_kernel_codification('def01af1-7769-488b-a47d-cb04b4231696', implicit).
narrative_ontology:cs_authority_grounding('def01af1-7769-488b-a47d-cb04b4231696', practice).
narrative_ontology:cs_interpretation_layer_present('def01af1-7769-488b-a47d-cb04b4231696').
narrative_ontology:cs_reading_relation('def01af1-7769-488b-a47d-cb04b4231696', correct_latin__discontinuity_reading, forecloses).
narrative_ontology:cs_reading_relation('def01af1-7769-488b-a47d-cb04b4231696', correct_latin__hybrid_reading, influences).
narrative_ontology:cs_axiom('def01af1-7769-488b-a47d-cb04b4231696', foundational, no_rupture_between_classical_and_medieval_latin).
narrative_ontology:cs_axiom_status(no_rupture_between_classical_and_medieval_latin, holdable).
narrative_ontology:cs_axiom_grounding('def01af1-7769-488b-a47d-cb04b4231696', no_rupture_between_classical_and_medieval_latin, empirically_contingent).
narrative_ontology:cs_axiom('def01af1-7769-488b-a47d-cb04b4231696', foundational, practice_transmission_defines_latinitas).
narrative_ontology:cs_axiom_status(practice_transmission_defines_latinitas, holdable).
narrative_ontology:cs_axiom_grounding('def01af1-7769-488b-a47d-cb04b4231696', practice_transmission_defines_latinitas, conventional).
narrative_ontology:cs_reference_frame('def01af1-7769-488b-a47d-cb04b4231696', continuous_practice_transmission).
narrative_ontology:cs_drift_state('def01af1-7769-488b-a47d-cb04b4231696', post_humanist_codification, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('def01af1-7769-488b-a47d-cb04b4231696', '').
narrative_ontology:cs_kernel_id(correct_latin__continuity_reading, correct_latin).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(correct_latin__continuity_reading, humanist_philologists).
narrative_ontology:constraint_beneficiary(correct_latin__continuity_reading, classical_latin_pedagogical_institutions).
narrative_ontology:constraint_victim(correct_latin__continuity_reading, medieval_latin_authors).
narrative_ontology:constraint_victim(correct_latin__continuity_reading, monastic_scribal_communities).
narrative_ontology:constraint_victim(correct_latin__continuity_reading, latin_learners).
narrative_ontology:constraint_vindicates(correct_latin__continuity_reading, classical_textual_authority).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Collate manuscripts, emend texts, and write the grammars and lexica that define what counts as correct Latin. Their authority rests on the claim that the Classical corpus is the recoverable standard and that later usage is deviation. They sit inside universities and printing houses that distribute the standard, and leaving that position would mean giving up the professional identity the standard underwrites.
narrative_ontology:constraint_stakeholder(correct_latin__continuity_reading, humanist_philologists, agenda_setter,
    powerful, generational, constrained, continental).

% Schools, seminaries, and university departments whose credential is proficiency in imitating Classical prose. They collect the prestige and the enrollment that flow from the standard, and they would have to rebuild curricula if the legitimate usage set were widened to include medieval forms. Reform inside them is slow and is generally framed as adding material rather than changing the criterion.
narrative_ontology:constraint_stakeholder(correct_latin__continuity_reading, classical_latin_pedagogical_institutions, beneficiary,
    institutional, generational, constrained, national).

% Wrote philosophy, theology, law, chronicles, and poetry in the only learned written medium available to them, in a Latin that evolved continuously from late antique usage. Their works were later catalogued as barbarous, and their competence is still the object of a verdict they never had standing to answer. They could not have left the medium without ceasing to be members of the learned class it defined.
narrative_ontology:constraint_stakeholder(correct_latin__continuity_reading, medieval_latin_authors, payer,
    moderate, generational, identity_locked, continental).

% Copied, corrected, glossed, and transmitted the texts on which the whole tradition rests, including the Classical texts themselves. Their own Latin usage is the transmission channel, and it is precisely what the standard classifies as corruption. They had little voice in how the standard was later set and bore the labor without collecting the authority.
narrative_ontology:constraint_stakeholder(correct_latin__continuity_reading, monastic_scribal_communities, payer,
    powerless, generational, constrained, regional).

% Study Latin for years to satisfy examination, ecclesiastical, legal, or literary requirements. They carry the cost of conformity, and their success is measured by distance from their own earlier attempts. Leaving the standard means leaving the credential, the field, or the vocation it opens.
narrative_ontology:constraint_stakeholder(correct_latin__continuity_reading, latin_learners, payer,
    powerless, biographical, constrained, national).

% Speak and write Latin actively, in classrooms, online circles, and ecclesiastical settings, and treat it as a usable language rather than a code to be imitated. They would argue that usage by a community is the ordinary criterion of correctness, but they do not sit in the editorial and credentialing bodies that set the standard, so their practice does not enter the official usage set.
narrative_ontology:constraint_stakeholder(correct_latin__continuity_reading, living_latin_practitioners, excluded,
    moderate, biographical, constrained, global).

% Analyze Latin as a natural language variety over time, tracing phonological, morphological, and syntactic continua across the Classical, late antique, and medieval periods. They neither collect from the standard nor bear its costs, and their evidence is the main external check on the genealogy the parties give for the constraint.
narrative_ontology:constraint_stakeholder(correct_latin__continuity_reading, historical_linguists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(correct_latin__continuity_reading, humanist_philologists).
narrative_ontology:fixing_cost_class(correct_latin__continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a single learned written medium across the post-Roman Latin West so that liturgy, law, scholarship, and diplomacy remain mutually intelligible across regions and centuries despite the fragmentation of spoken Latin into Romance vernaculars.
% TRANSFER_FUNCTION: Moves normative authority and the labor of learning: prestige and editorial authority flow from the continuous tradition of users to the custodians of the Classical standard, while the cost of conformity (years of imitation, and the classification of one's own tradition as barbarous) flows from those custodians to learners, scribes, and medieval authors.
% ABSENT_VOICES: The medieval Latin authors and scribes themselves are dead and cannot testify in their own case. The living Latin practitioners who would argue for a usage-based standard are institutionally marginal and not seated in the credentialing conversation. Also absent are the uncredentialed users of Latin, such as women religious, notaries, and students, whose usage never entered the standard at all.
% DISAPPEARANCE_RATIONALE: If the Classical-normative standard vanished overnight, Latin pedagogy, the critical-edition apparatus, liturgical and legal usage, and the credential value of Latin would all reorganize. The medieval corpus would be read as the ordinary record of a language rather than as evidence of decline, and the boundary between correct and barbarous would be redrawn by usage.
% FOUNDING_PROBLEM: After the collapse of Roman schooling and the fragmentation of spoken Latin into Romance vernaculars, the Latin West needed a single learned written medium that could carry liturgy, law, and scholarship across regions and centuries.
% FOUNDING_PROBLEM_CORROBORATION: Attested from outside the benefiting set by historical linguists and medieval Latin scholars, who document the continuous phonological and syntactic development of the written medium, and by the manuscript record itself: the transmission chain from late antique to medieval texts is unbroken, and the medieval variety is a natural register system rather than a decayed copy. The classicizing establishment attests only that intelligibility is served better by a fixed Classical norm; it does not attest that the founding problem is dead.
narrative_ontology:disappearance_verdict(correct_latin__continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(correct_latin__continuity_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(correct_latin__continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(correct_latin__continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(correct_latin__continuity_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(correct_latin__continuity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(correct_latin__continuity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(correct_latin__continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is high (0.62 at the interval end, peaking at 0.72) because the standard's authority is decoupled from the cost of the transmission it governs: the people who produced the corpus are classified by people who did not. Suppression is higher still (0.70) because the standard has to be actively maintained through curricula, editions, and examination rather than merely being recognized as true. Theater is moderate (0.40): the philological work is real, but a growing share of the apparatus reproduces credential and performs purity through Ciceronian composition rather than serving the intelligibility the founding problem named. Accessibility collapse is middling (0.52): alternatives persisted in liturgical continuity, in the manuscript record, and in active Latin communities, but none of them can set the standard. Resistance (0.45) is the continuity reading itself plus the modern scholarly rehabilitation of medieval Latin, which has pulled extraction down since the mid-twentieth century. The temporal series are authored on a single shared grid so that every metric has a value at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the arrangement is a rescue of a language from corruption: a coordination success story in which precision is a gift to everyone downstream. From the medieval author's seat the same structure is a verdict passed on an entire intellectual life by parties who never met the practitioners. From the learner's seat it is a ladder: a genuine skill acquired at a genuine price. From the excluded living-Latinist seat it is a museum rule applied to a working language. The engine computes these seat types from the same structural data, and that divergence is the point: one constraint, several experienced natures.
 *
 * DIRECTIONALITY LOGIC:
 *   The humanist philologists and the pedagogical institutions they staff sit near the beneficiary end: they hold the definition of the standard, they do not bear its costs, and their authority is the asset the standard protects. Medieval authors and monastic scribes sit near the full-target end: their medium is Latin, they cannot leave it without ceasing to be what they are, and the standard's operation recodes their entire production as error. Learners sit toward the target end as well, mobile only at the price of abandoning the credential. Living Latin practitioners are excluded rather than paying or collecting: they are outside the conversation that defines the standard, so no directionality derivation from beneficiary and victim declarations captures them, and none is overridden for them.
 *
 * MANDATROPHY ANALYSIS:
 *   The Classical standard's founding function is intelligibility, and that problem is largely solved by the standard's own success, while the enforcement apparatus continues to run on credential value and on the classification of medieval production as defective. That is the mandatrophy signature: a mandate outliving the problem that addressed it. The piton hypothesis is real but not yet correct: the standard still coordinates (critical editions, liturgy, terminology) and still concentrates benefit in identifiable seats, so it is authored as a tangled rope rather than as inert performance. If the coordination function atrophied further while the theater ratio kept climbing, the piton reading would become the accurate one. Fixing cost is prohibitive because reform would have to move curricula, editions, liturgical norms, and credentialing simultaneously across institutions that each bear only a fraction of the cost.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    rupture_or_continuity_empirical,
    'Is the transition from Classical to medieval Latin a continuous natural evolution of one written medium, or a rupture in the teaching chain?',
    'Comparative phonological, morphological, and syntactic analysis of the late antique and medieval corpora, together with evidence on the continuity of Roman schooling and on the Romance vernacular substrate beneath written Latin.',
    'If the record shows a genuine break in transmission, the discontinuity reading gains and this arrangement''s claimed coordination function thins; if it shows continuous evolution with register shift, the continuity reading is corroborated and the extraction is mostly distributive rather than productive.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(rupture_or_continuity_empirical, empirical, 'Empirical status of the Classical-medieval rupture claim.').

omega_variable(
    reading_framing_under_determination,
    'The kernel correct_latin supports at least three readings (continuity, discontinuity, hybrid). Does the classification of the same standing arrangement change under the alternative framings?',
    'Compare the compiled stories for the three readings: same referent, different extractiveness, different beneficiary and victim structure. The divergence is the reading-indexed measurement, not an error to be averaged away.',
    'Under the discontinuity reading the arrangement reads as a coordination achievement with low extraction; under the continuity reading it computes as an extractive coordination hybrid. The framing determines the verdict, which is why each reading is authored as its own constraint.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(reading_framing_under_determination, conceptual, 'Reading-indexed under-determination of the correct_latin kernel.').

omega_variable(
    normative_status_of_correctness,
    'Is correct Latin a descriptive fact about an evolving natural variety, or a prescriptive artifact maintained by an institution?',
    'Test whether the standard tracks the usage of a speech community or the usage of a canon: does the standard change when the community changes, or only when the canon is re-edited?',
    'If the standard is a prescriptive artifact, the coordination function is thinner than claimed and the extraction share rises toward the snare side; if it tracks a community, the tangled_rope claim is conservative.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(normative_status_of_correctness, preference, 'Descriptive versus prescriptive character of the correctness standard.').

omega_variable(
    suppression_structural_or_internalized,
    'For the payer seats, is the suppression structural (institutional barriers, exclusion from the standard) or internalized (the practitioner believes their own Latin is defective)?',
    'Post-exit trajectory: whether self-deprecation about one''s own Latin persists after the institutional barriers are removed, as documented in the anxiety of medievalists and active Latinists about speaking before classicists.',
    'If internalized, effective suppression is higher than the structural measure suggests, and the constraint travels with the payer after any formal reform of the standard.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural versus internalized suppression of the continuous-practice tradition.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(correct_latin__continuity_reading, 0, 60).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(corr_tr_t0, correct_latin__continuity_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(corr_tr_t10, correct_latin__continuity_reading, theater_ratio, 10, 0.22).
narrative_ontology:measurement(corr_tr_t20, correct_latin__continuity_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(corr_tr_t30, correct_latin__continuity_reading, theater_ratio, 30, 0.36).
narrative_ontology:measurement(corr_tr_t40, correct_latin__continuity_reading, theater_ratio, 40, 0.42).
narrative_ontology:measurement(corr_tr_t50, correct_latin__continuity_reading, theater_ratio, 50, 0.4).
narrative_ontology:measurement(corr_tr_t60, correct_latin__continuity_reading, theater_ratio, 60, 0.4).

% Extraction over time
narrative_ontology:measurement(corr_be_t0, correct_latin__continuity_reading, base_extractiveness, 0, 0.4).
narrative_ontology:measurement(corr_be_t10, correct_latin__continuity_reading, base_extractiveness, 10, 0.55).
narrative_ontology:measurement(corr_be_t20, correct_latin__continuity_reading, base_extractiveness, 20, 0.68).
narrative_ontology:measurement(corr_be_t30, correct_latin__continuity_reading, base_extractiveness, 30, 0.72).
narrative_ontology:measurement(corr_be_t40, correct_latin__continuity_reading, base_extractiveness, 40, 0.7).
narrative_ontology:measurement(corr_be_t50, correct_latin__continuity_reading, base_extractiveness, 50, 0.64).
narrative_ontology:measurement(corr_be_t60, correct_latin__continuity_reading, base_extractiveness, 60, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(corr_su_t0, correct_latin__continuity_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(corr_su_t10, correct_latin__continuity_reading, suppression_requirement, 10, 0.48).
narrative_ontology:measurement(corr_su_t20, correct_latin__continuity_reading, suppression_requirement, 20, 0.62).
narrative_ontology:measurement(corr_su_t30, correct_latin__continuity_reading, suppression_requirement, 30, 0.74).
narrative_ontology:measurement(corr_su_t40, correct_latin__continuity_reading, suppression_requirement, 40, 0.78).
narrative_ontology:measurement(corr_su_t50, correct_latin__continuity_reading, suppression_requirement, 50, 0.72).
narrative_ontology:measurement(corr_su_t60, correct_latin__continuity_reading, suppression_requirement, 60, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(correct_latin__continuity_reading, identity_coordination).
narrative_ontology:affects_constraint(correct_latin__continuity_reading, correct_latin__discontinuity_reading).
narrative_ontology:affects_constraint(correct_latin__continuity_reading, correct_latin__hybrid_reading).

% DUAL FORMULATION NOTE:
% The correct_latin kernel decomposes into three readings that share a referent but not an extractiveness value. This story (continuity) links to the discontinuity and hybrid readings because the empirical record each cites is the same record: manuscript continuity is evidence for continuity and, read differently, evidence of a drift the humanists had to correct. Classification downstream will differ per reading, which is the intended measurement rather than an inconsistency.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
