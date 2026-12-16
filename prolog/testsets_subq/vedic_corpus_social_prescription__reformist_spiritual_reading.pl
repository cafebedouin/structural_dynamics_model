% ============================================================================
% CONSTRAINT STORY: vedic_corpus_social_prescription__reformist_spiritual_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_vedic_corpus_social_prescription__reformist_spiritual_reading, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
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
 *   constraint_id: vedic_corpus_social_prescription__reformist_spiritual_reading
 *   human_readable: Reformist Spiritual Reading of the Vedic Corpus
 *   domain: religious/social/hermeneutic
 *
 * SUMMARY:
 *   This story is the reformist_spiritual_reading of the kernel
 *   vedic_corpus_social_prescription: the interpretive arrangement that reads
 *   the Vedic corpus as describing spiritual unity and metaphorical cosmology
 *   with no prescriptive social content. It is one of three linked readings
 *   of the same kernel. The orthodox_varna_reading authors the corpus as
 *   divinely mandated varna order; over the same kernel it carries a large
 *   victim set and a high epsilon, because the arrangement it describes
 *   imposes ritual and material disabilities by birth. The
 *   colonial_orientalist_reading authors the corpus plus Dharmashastra as a
 *   unified, timeless Hindu law to be codified for governance; its epsilon is
 *   middling and its victims are those governed by codified personal law. The
 *   epsilon values differ because the readings identify different
 *   arrangements as the constraint - a social order, an administrative
 *   apparatus, and an interpretive practice - which is exactly the
 *   decomposition the invariance rule demands. This story describes the
 *   third: an interpretive practice coordinating Vedic ritual, devotional,
 *   and philosophical life while refusing caste obligations. Its history runs
 *   from early nineteenth-century reform through neo-Vedanta universalism to
 *   contemporary academic and diaspora Hinduism, and its extraction is low
 *   because nothing material is transferred by adopting it.
 *
 * KEY AGENTS:
 *   - reform_vedanta_interpreters: Agenda setter (organized/constrained) - administers the reading and accrues interpretive authority, not material rent
 *   - nondualist_practitioners: Beneficiary (powerless/mobile) - gain a low-cost practice compatible with refusing caste obligation
 *   - caste_equality_advocates: Beneficiary (moderate/constrained) - gain an argumentative resource, not a transfer
 *   - orthodox_varna_authorities: Cost bearer (organized/constrained) - lose the scriptural warrant for hereditary standing
 *   - ambedkarite_critics: Excluded (moderate/mobile) - reject the corpus's authority rather than reinterpret it
 *   - comparative_philologists: Analytical observer (institutional/analytical) - attest the corpus's mixed strata without adjudicating its use
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(vedic_corpus_social_prescription__reformist_spiritual_reading, 0.15).
domain_priors:suppression_score(vedic_corpus_social_prescription__reformist_spiritual_reading, 0.1).
domain_priors:theater_ratio(vedic_corpus_social_prescription__reformist_spiritual_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__reformist_spiritual_reading, extractiveness, 0.15).
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__reformist_spiritual_reading, suppression_requirement, 0.1).
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__reformist_spiritual_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__reformist_spiritual_reading, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(vedic_corpus_social_prescription__reformist_spiritual_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(vedic_corpus_social_prescription__reformist_spiritual_reading, rope).
narrative_ontology:human_readable(vedic_corpus_social_prescription__reformist_spiritual_reading, "Reformist Spiritual Reading of the Vedic Corpus").
narrative_ontology:topic_domain(vedic_corpus_social_prescription__reformist_spiritual_reading, "religious/social/hermeneutic").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(vedic_corpus_social_prescription__reformist_spiritual_reading, '4f31587b-bb20-4f79-8250-1fe860ec23b9').
narrative_ontology:cs_kernel_codification('4f31587b-bb20-4f79-8250-1fe860ec23b9', fixed_text).
narrative_ontology:cs_authority_grounding('4f31587b-bb20-4f79-8250-1fe860ec23b9', practice).
narrative_ontology:cs_interpretation_layer_present('4f31587b-bb20-4f79-8250-1fe860ec23b9').
narrative_ontology:cs_reading_relation('4f31587b-bb20-4f79-8250-1fe860ec23b9', vedic_corpus_social_prescription__orthodox_varna_reading, forecloses).
narrative_ontology:cs_reading_relation('4f31587b-bb20-4f79-8250-1fe860ec23b9', vedic_corpus_social_prescription__colonial_orientalist_reading, influences).
narrative_ontology:cs_axiom('4f31587b-bb20-4f79-8250-1fe860ec23b9', foundational, vedic_corpus_lacks_prescriptive_social_content).
narrative_ontology:cs_axiom_status(vedic_corpus_lacks_prescriptive_social_content, holdable).
narrative_ontology:cs_axiom_grounding('4f31587b-bb20-4f79-8250-1fe860ec23b9', vedic_corpus_lacks_prescriptive_social_content, empirically_contingent).
narrative_ontology:cs_axiom('4f31587b-bb20-4f79-8250-1fe860ec23b9', foundational, vedic_kernel_is_experiential_unity).
narrative_ontology:cs_axiom_status(vedic_kernel_is_experiential_unity, holdable).
narrative_ontology:cs_axiom_grounding('4f31587b-bb20-4f79-8250-1fe860ec23b9', vedic_kernel_is_experiential_unity, theological).
narrative_ontology:cs_axiom('4f31587b-bb20-4f79-8250-1fe860ec23b9', secondary, varna_as_functional_organic_division).
narrative_ontology:cs_axiom_status(varna_as_functional_organic_division, overridden).
narrative_ontology:cs_axiom_grounding('4f31587b-bb20-4f79-8250-1fe860ec23b9', varna_as_functional_organic_division, conventional).
narrative_ontology:cs_reference_frame('4f31587b-bb20-4f79-8250-1fe860ec23b9', spiritual_unity_metaphorical_cosmology).
narrative_ontology:cs_drift_state('4f31587b-bb20-4f79-8250-1fe860ec23b9', contemporary_critical_scholarship, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('4f31587b-bb20-4f79-8250-1fe860ec23b9', '').
narrative_ontology:cs_kernel_id(vedic_corpus_social_prescription__reformist_spiritual_reading, vedic_corpus_social_prescription).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(vedic_corpus_social_prescription__reformist_spiritual_reading, nondualist_practitioners).
narrative_ontology:constraint_beneficiary(vedic_corpus_social_prescription__reformist_spiritual_reading, caste_equality_advocates).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(vedic_corpus_social_prescription__reformist_spiritual_reading, orthodox_varna_authorities).
narrative_ontology:constraint_vindicates(vedic_corpus_social_prescription__reformist_spiritual_reading, caste_as_interpretive_accretion).
narrative_ontology:constraint_vindicates(vedic_corpus_social_prescription__reformist_spiritual_reading, nondual_experiential_hermeneutics).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Teach and publish the reading from ashrams, university religious-studies departments, and diaspora centers. They set the interpretive agenda - which passages count as the kernel and which as later accretion - and their standing tracks the reading's plausibility. What flows to them is interpretive authority tied to service, not a material rent; what flows from them is the labor of harmonizing a corpus that does not always cooperate.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__reformist_spiritual_reading, reform_vedanta_interpreters, agenda_setter,
    organized, generational, constrained, global).

% Use the corpus's unity and cosmological texts for meditation and devotional practice. The reading lowers the cost of keeping a Vedic practice while refusing caste obligations; nothing material flows to them, and leaving for another tradition or another reading costs them little.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__reformist_spiritual_reading, nondualist_practitioners, beneficiary,
    powerless, biographical, mobile, global).

% Cite the reading in public argument, education, and litigation against caste discrimination. What they gain is an argumentative resource - a scriptural warrant for equality - not a transfer of money or authority. Their exit is constrained: inside the communities they serve, abandoning the tradition's authority altogether is a costly move, so they need the reading to be true.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__reformist_spiritual_reading, caste_equality_advocates, beneficiary,
    moderate, generational, constrained, national).

% Hold that the corpus does prescribe varna order and that hereditary standing is its social expression. The reading withdraws the scriptural warrant on which that standing rests; under its own lights this is a correction, under theirs a seizure of interpretive authority. They contest the reading's philology, its authority, and its account of who may interpret.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__reformist_spiritual_reading, orthodox_varna_authorities, payer,
    organized, generational, constrained, national).

% Reject the corpus's authority altogether rather than reinterpret it, arguing that the question is not what the text means but who owns it and who bears the cost of the debate. They stand outside the reformist reading's interpretive circle: the reading addresses caste by spiritualizing the text, which they regard as leaving the material machinery in place. Their exit from the reading is easy; their exit from caste is not.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__reformist_spiritual_reading, ambedkarite_critics, excluded,
    moderate, generational, mobile, national).

% Study the corpus's strata without adjudicating its theological use. They attest that speculative and prescriptive material are interleaved across the same genres, which bears on all three readings and satisfies none of them. They neither collect nor pay under the reading; they supply warrant that the others cite or dispute.
narrative_ontology:constraint_stakeholder(vedic_corpus_social_prescription__reformist_spiritual_reading, comparative_philologists, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(vedic_corpus_social_prescription__reformist_spiritual_reading, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared interpretive frame under which people can keep Vedic ritual, devotional, and philosophical practice while refusing caste-based social obligation. It coordinates a common text and a common practice across a community that disagrees about social order, and it gives teachers and scholars a standardized object of study.
% TRANSFER_FUNCTION: Moves interpretive authority from hereditary ritual specialists toward reformers, teachers, and credentialed scholars, and moves legitimacy - the standing to claim Hindu identity without endorsing hierarchy - toward those who adopt the reading. No material rent flows; what moves is warrant.
% ABSENT_VOICES: Ambedkarite critics, and more broadly the communities that bear caste costs and reject the corpus's authority rather than reinterpret it, are not in the reading's interpretive circle; women largely excluded from traditional textual apprenticeship are only partly in it. They would say that a spiritual reading leaves the material machinery of caste untouched, and that the question is who owns the text rather than what it means.
% DISAPPEARANCE_RATIONALE: Interpretive circles would rearrange immediately: practitioners would migrate to other readings and the reform institutions would lose their charter. Whether material caste arrangements would change is exactly what the parties dispute. The reformist reading says the corpus was never load-bearing for hierarchy, so removing the reading removes nothing material; its critics say the reading is part of the legitimacy supply and its removal would shift the contest.
% FOUNDING_PROBLEM: Nineteenth-century reformers faced a double bind: colonial administration codifying Hindu law out of Dharmashastra, and a missionary critique of Hinduism as inherently hierarchical and polytheistic. The reading was built to recover a spiritual kernel that could ground a modern Hindu identity, and to answer the charge that caste is the religion's essence rather than an interpretive accretion.
% FOUNDING_PROBLEM_CORROBORATION: Orthodox varna authorities, outside the beneficiary set, attest the founding problem while disputing its answer: they hold that the corpus does prescribe social order and that the reading is a modern apologetic. Philologists in academic religious studies, also outside the beneficiary set, attest that the corpus contains both speculative and prescriptive strata, so the no-prescriptive-content claim is a selection rather than a finding. Ambedkarite critics attest a different founding problem: that the reading answers a colonial embarrassment while leaving caste's material basis intact. No non-beneficiary consensus exists on the status.
narrative_ontology:disappearance_verdict(vedic_corpus_social_prescription__reformist_spiritual_reading, contested).
narrative_ontology:founding_problem_status(vedic_corpus_social_prescription__reformist_spiritual_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(vedic_corpus_social_prescription__reformist_spiritual_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(vedic_corpus_social_prescription__reformist_spiritual_reading, 'none', 1).
narrative_ontology:epsilon_provenance(vedic_corpus_social_prescription__reformist_spiritual_reading, 0.15, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(vedic_corpus_social_prescription__reformist_spiritual_reading_tests).
:- end_tests(vedic_corpus_social_prescription__reformist_spiritual_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored for the interpretive arrangement, not for the caste order it interprets. extractiveness 0.15: adopting the reading costs interpretive labor and some honesty about the corpus's ritual-prescriptive strata, but no material rent is collected; it is a low-cost coordination of practice. suppression 0.10: nothing coercive holds it in place - practitioners can and do leave for other readings or traditions. accessibility_collapse 0.30: the orthodox, orientalist, and Ambedkarite alternatives remain fully available; the reading makes none of them unthinkable. resistance 0.55: it meets sustained opposition from orthodox varna authorities, from anti-caste critics who read it as apologetics, and from philological skepticism. theater_ratio 0.30: part of the reading's activity is performative universalism - citing the Upanishads as the essence while the ritual-prescriptive material goes unaddressed - but the practice it coordinates is real, so theater is a component and not the whole. The measurement series share one grid (0, 4, 8, 12, 16, 20, each unit a decade from about 1820 to 2020); extraction and theater decline slowly as the reading becomes one ordinary option rather than a reformist vanguard.
 *
 * PERSPECTIVAL GAP:
 *   From the agenda-setter seat the reading is a service: it recovers the corpus's spiritual kernel and frees practitioners from an illegitimate overlay. From the orthodox payer seat the same structure is a seizure of interpretive authority that withdraws warrant from a hereditary order. From the excluded Ambedkarite seat it is a well-intentioned apologetic that preserves the tradition's authority while caste's material machinery continues. The engine computes these seats from power and exit; the authored claim adjudicates none of them.
 *
 * DIRECTIONALITY LOGIC:
 *   Two beneficiary groups are declared. nondualist_practitioners are the clearest beneficiaries: they gain a practice-compatible reading at no material cost and hold mobile exit, so their derived d should sit near the beneficiary end. caste_equality_advocates gain an argumentative resource but hold constrained exit - the resource matters only inside a tradition they cannot easily abandon - so their d should be nearer symmetric. No victims are declared, because under this reading the corpus prescribes nothing social and there is no extracted party inside the constraint's own frame. orthodox_varna_authorities appear on the stakeholder surface as a payer seat, since the reading costs them legitimacy, but they are deliberately not entered as victims: doing so would import the sibling orthodox reading's extraction structure into this one. If the omega reformist_reading_as_legitimation resolves against the reading, that seat and the communities bearing caste costs would move into the victim set and epsilon would rise toward the tangled rope band.
 *
 * MANDATROPHY ANALYSIS:
 *   The live classification question is rope versus piton. Rope: the reading still coordinates practice, participants are net beneficiaries, and alternatives are not suppressed. Piton: a reformist formula whose function has atrophied into a respectable brand while the institution persists on inertia. The authored theater_ratio of 0.30 and the low but nonzero epsilon keep it in the rope band - the reading still does work for practitioners - but the piton hypothesis is recorded in the legitimation omega rather than dismissed. A second mandatrophy belongs to the sibling colonial reading, whose codification mandate died with colonial administration while its categories persist in personal law; that is not this reading's condition, and the decomposition keeps the two from being confused.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_identification,
    'This constraint is one reading (reformist_spiritual_reading) of the kernel vedic_corpus_social_prescription; which reading correctly characterizes the corpus''s prescriptive force?',
    'Philological and historical analysis of the corpus''s strata - whether the varna and ritual prescriptions occur in the same genres and with the same illocutionary force as the cosmological hymns - plus the hermeneutic question of which texts constitute the referent (samhitas alone, or with Brahmanas and Dharmashastras).',
    'If the orthodox_varna_reading is correct, epsilon rises sharply and a large victim set appears (birth-defined ritual and material disabilities); if the colonial_orientalist_reading is correct, the constraint becomes the administrative apparatus of codified personal law; if this reading is correct, the low-epsilon rope classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_identification, conceptual, 'Which reading of the kernel is authoritative; sibling readings would change epsilon and the victim set.').

omega_variable(
    reformist_reading_as_legitimation,
    'Does denying the corpus''s social-prescriptive content relieve caste hierarchy of a warrant, or does it leave the material machinery intact while giving reformers the sense that the problem has been addressed?',
    'Compare caste-outcome indicators (ritual exclusion, marriage, occupational access, violence) across regions and periods where the reformist reading dominates versus where the orthodox reading dominates, and track whether reformist discourse generates redistributive demands or only interpretive ones.',
    'If it functions as legitimation, epsilon is substantially understated, the victim set is non-empty, and the constraint moves toward tangled_rope or snare; if it genuinely coordinates opposition to caste, the rope classification is conservative and the reading is a net social good.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reformist_reading_as_legitimation, empirical, 'Whether the spiritual reading absolves or obscures the caste order.').

omega_variable(
    recipient_acceptance,
    'Do the communities that bear caste costs accept the reformist reading as a resource, or reject the corpus''s authority altogether?',
    'Survey and ethnographic work on how caste-oppressed communities describe their relation to Vedic authority - Ambedkarite rejection, bhakti traditions that revalue rather than abandon the corpus, and reformist Hindu participation - plus the question of women''s access to textual study.',
    'If the intended beneficiaries reject the reading, the beneficiary declaration captures only already-privileged practitioners and advocates and the coordination function is narrower than claimed; if they accept it, the beneficiary set is broader and the powerless seat''s d moves nearer the beneficiary end.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(recipient_acceptance, empirical, 'Who actually receives the reading''s coordination benefit.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(vedic_corpus_social_prescription__reformist_spiritual_reading, 0, 20).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(vedi_tr_t0, vedic_corpus_social_prescription__reformist_spiritual_reading, theater_ratio, 0, 0.26).
narrative_ontology:measurement(vedi_tr_t4, vedic_corpus_social_prescription__reformist_spiritual_reading, theater_ratio, 4, 0.32).
narrative_ontology:measurement(vedi_tr_t8, vedic_corpus_social_prescription__reformist_spiritual_reading, theater_ratio, 8, 0.34).
narrative_ontology:measurement(vedi_tr_t12, vedic_corpus_social_prescription__reformist_spiritual_reading, theater_ratio, 12, 0.32).
narrative_ontology:measurement(vedi_tr_t16, vedic_corpus_social_prescription__reformist_spiritual_reading, theater_ratio, 16, 0.31).
narrative_ontology:measurement(vedi_tr_t20, vedic_corpus_social_prescription__reformist_spiritual_reading, theater_ratio, 20, 0.3).

% Extraction over time
narrative_ontology:measurement(vedi_be_t0, vedic_corpus_social_prescription__reformist_spiritual_reading, base_extractiveness, 0, 0.22).
narrative_ontology:measurement(vedi_be_t4, vedic_corpus_social_prescription__reformist_spiritual_reading, base_extractiveness, 4, 0.2).
narrative_ontology:measurement(vedi_be_t8, vedic_corpus_social_prescription__reformist_spiritual_reading, base_extractiveness, 8, 0.18).
narrative_ontology:measurement(vedi_be_t12, vedic_corpus_social_prescription__reformist_spiritual_reading, base_extractiveness, 12, 0.17).
narrative_ontology:measurement(vedi_be_t16, vedic_corpus_social_prescription__reformist_spiritual_reading, base_extractiveness, 16, 0.16).
narrative_ontology:measurement(vedi_be_t20, vedic_corpus_social_prescription__reformist_spiritual_reading, base_extractiveness, 20, 0.15).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(vedic_corpus_social_prescription__reformist_spiritual_reading, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(vedic_corpus_social_prescription__reformist_spiritual_reading, identity_coordination).
narrative_ontology:affects_constraint(vedic_corpus_social_prescription__reformist_spiritual_reading, vedic_corpus_social_prescription__orthodox_varna_reading).
narrative_ontology:affects_constraint(vedic_corpus_social_prescription__reformist_spiritual_reading, vedic_corpus_social_prescription__colonial_orientalist_reading).

% DUAL FORMULATION NOTE:
% The kernel decomposes into three readings (orthodox_varna, colonial_orientalist, reformist_spiritual). Each authors its own epsilon over a different arrangement - social order, administrative code, interpretive practice - and they are linked so contamination analysis can propagate. The reformist reading is downstream of both: it responds to the colonial codification and to the orthodox order it reinterprets.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
