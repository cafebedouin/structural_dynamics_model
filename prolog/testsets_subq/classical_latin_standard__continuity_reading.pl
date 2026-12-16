% ============================================================================
% CONSTRAINT STORY: classical_latin_standard__continuity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_classical_latin_standard__continuity_reading, []).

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
 *   constraint_id: classical_latin_standard__continuity_reading
 *   human_readable: Classical Latin Standard (Continuity Reading)
 *   domain: linguistic/institutional
 *
 * SUMMARY:
 *   The classical Latin standard is the norm governing what counts as correct
 *   Latin, carried by the Church, the schools, and the learned professions
 *   for more than a millennium. This reading takes the norm as continuity:
 *   Latin is a living language, and correctness is whatever the unbroken
 *   practice transmits, so post-classical drift - medieval clause syntax,
 *   ecclesiastical pronunciation, neo-Latin coinage for new things - is
 *   legitimate development rather than corruption. The reading is embodied in
 *   the Pontifical Academy for Latin, in curial offices that still draft
 *   documents in Latin, and in the seminaries and universities that certify
 *   teachers. Its self-presentation is coordination: one code stable enough
 *   that a fourth-century text can be argued from in the twenty-first. The
 *   structural data show coordination plus a gatekeeping layer, because the
 *   same credential that certifies comprehension also reserves offices and
 *   chairs. Metrics are authored as what the record shows, not as what the
 *   claim implies.
 *
 * KEY AGENTS:
 *   - pontifical_latin_academy: agenda-setter (institutional/arbitrage) - administers and certifies the norm
 *   - clerical_and_academic_latinists: beneficiary (organized/mobile) - holders of the credential and the reference usage
 *   - vernacular_first_learners: payer (moderate/constrained) - bear correction and remediation
 *   - lay_congregations: excluded (powerless/constrained) - hear the language without a voice in it
 *   - historical_linguists: observer (analytical/analytical) - test whether the transmission is unbroken
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(classical_latin_standard__continuity_reading, 0.4).
domain_priors:suppression_score(classical_latin_standard__continuity_reading, 0.25).
domain_priors:theater_ratio(classical_latin_standard__continuity_reading, 0.48).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(classical_latin_standard__continuity_reading, extractiveness, 0.4).
narrative_ontology:constraint_metric(classical_latin_standard__continuity_reading, suppression_requirement, 0.25).
narrative_ontology:constraint_metric(classical_latin_standard__continuity_reading, theater_ratio, 0.48).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(classical_latin_standard__continuity_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(classical_latin_standard__continuity_reading, resistance, 0.4).

% --- Constraint claim ---
narrative_ontology:constraint_claim(classical_latin_standard__continuity_reading, tangled_rope).
narrative_ontology:human_readable(classical_latin_standard__continuity_reading, "Classical Latin Standard (Continuity Reading)").
narrative_ontology:topic_domain(classical_latin_standard__continuity_reading, "linguistic/institutional").

domain_priors:requires_active_enforcement(classical_latin_standard__continuity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(classical_latin_standard__continuity_reading, '6bcf0e44-a57f-48b0-8b20-39503b98f58d').
narrative_ontology:cs_kernel_codification('6bcf0e44-a57f-48b0-8b20-39503b98f58d', distributed).
narrative_ontology:cs_authority_grounding('6bcf0e44-a57f-48b0-8b20-39503b98f58d', practice).
narrative_ontology:cs_interpretation_layer_present('6bcf0e44-a57f-48b0-8b20-39503b98f58d').
narrative_ontology:cs_reading_relation('6bcf0e44-a57f-48b0-8b20-39503b98f58d', classical_latin_standard__reconstruction_reading, forecloses).
narrative_ontology:cs_reading_relation('6bcf0e44-a57f-48b0-8b20-39503b98f58d', classical_latin_standard__hybrid_reading, influences).
narrative_ontology:cs_axiom('6bcf0e44-a57f-48b0-8b20-39503b98f58d', foundational, living_transmission_defines_correctness).
narrative_ontology:cs_axiom_status(living_transmission_defines_correctness, holdable).
narrative_ontology:cs_axiom_grounding('6bcf0e44-a57f-48b0-8b20-39503b98f58d', living_transmission_defines_correctness, conventional).
narrative_ontology:cs_axiom('6bcf0e44-a57f-48b0-8b20-39503b98f58d', secondary, drift_is_legitimate_development).
narrative_ontology:cs_axiom_status(drift_is_legitimate_development, holdable).
narrative_ontology:cs_axiom_grounding('6bcf0e44-a57f-48b0-8b20-39503b98f58d', drift_is_legitimate_development, instrumental).
narrative_ontology:cs_reference_frame('6bcf0e44-a57f-48b0-8b20-39503b98f58d', continuous_institutional_transmission).
narrative_ontology:cs_drift_state('6bcf0e44-a57f-48b0-8b20-39503b98f58d', post_conciliar_vernacularization, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('6bcf0e44-a57f-48b0-8b20-39503b98f58d', '').
narrative_ontology:cs_kernel_id(classical_latin_standard__continuity_reading, classical_latin_standard).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(classical_latin_standard__continuity_reading, clerical_and_academic_latinists).
narrative_ontology:constraint_victim(classical_latin_standard__continuity_reading, vernacular_first_learners).
narrative_ontology:constraint_vindicates(classical_latin_standard__continuity_reading, maintainability_without_native_speakers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the norm: certifies Latin teachers, publishes the neo-Latin lexicon, runs the yearly competition for Latin prose and poetry, and rules on coinages for new things. Because it sits inside the transmission it enforces, it can move between curial prose, classical imitation, and scholarly Latin without losing standing, and its own practice is part of what it measures.
narrative_ontology:constraint_stakeholder(classical_latin_standard__continuity_reading, pontifical_latin_academy, agenda_setter,
    institutional, generational, arbitrage, global).

% Already hold the norm: they read and write Latin daily in curial offices, seminaries, and universities, and their usage is the reference by which others are judged. The credential the norm gates opens posts, chairs, and editorial authority to them, and they can leave for vernacular work at any time without losing what they have learned.
narrative_ontology:constraint_stakeholder(classical_latin_standard__continuity_reading, clerical_and_academic_latinists, beneficiary,
    organized, generational, mobile, global).

% Come to Latin through a vernacular, usually a Romance one, whose grammar gives them intuitions that the norm labels barbarisms. They must unlearn those intuitions and adopt the practice of a community they cannot join without the very credential the norm controls; the cost is years of remediation and the risk of being read as uneducated, and the benefit is eventual entry.
narrative_ontology:constraint_stakeholder(classical_latin_standard__continuity_reading, vernacular_first_learners, payer,
    moderate, biographical, constrained, regional).

% Hear Latin in liturgy and in official documents without having a voice in what counts as correct. They would argue for the vernacular if consulted, but the norm-setting body represents them only indirectly through the clergy; they bear incomprehension rather than the norm's direct sanction.
narrative_ontology:constraint_stakeholder(classical_latin_standard__continuity_reading, lay_congregations, excluded,
    powerless, biographical, constrained, national).

% Study the transmission as evidence: they date texts, trace morphological change, and test whether the chain is unbroken. They neither collect the offices the norm gates nor bear its sanctions, and they can compare this norm with other learned-language standards.
narrative_ontology:constraint_stakeholder(classical_latin_standard__continuity_reading, historical_linguists, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(classical_latin_standard__continuity_reading, clerical_and_academic_latinists).
narrative_ontology:fixing_cost_class(classical_latin_standard__continuity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Keeps one written code stable enough that a text composed in the fourth century can be argued from in the sixteenth and the twenty-first: shared morphology, lexicon, and genre conventions across regions where no vernacular is common.
% TRANSFER_FUNCTION: Moves the authority to define correct usage from the language community at large to the credentialed transmitters (clergy, schoolmasters, academic Latinists), and with it access to offices, chairs, and publication; the cost of entry is borne by learners.
% ABSENT_VOICES: Lay congregations who hear but do not read the Latin liturgy, and vernacular-first learners, would object that the criterion of correctness is the practice of a small credentialed community; women schooled outside the Latin institutions would object to the chain's demographic gate. They are present in the standard-setting only through clergy who speak for them.
% DISAPPEARANCE_RATIONALE: If the Latin norm and its transmission vanished overnight, canon law, the Church's document archive, botanical and zoological nomenclature, legal maxims, and a millennium of untranslated scholarship would lose their shared code, and the institutions would have to retranslate in order to read their own records. The rearrangement is large but institutional rather than economic.
% FOUNDING_PROBLEM: A literate class spread across Europe needed a single written language that would carry law, liturgy, and learning between regions and centuries without retranslation, and that could be taught from a stable corpus.
% FOUNDING_PROBLEM_CORROBORATION: The Holy See attests that the problem is still live, reaffirming Latin as its official language and funding the Academy (Latina Lingua, 2022). Outside the beneficiary set, sociolinguists and classicists attest that cross-regional communication is now served by vernaculars and English, and that Latin's persistence is better explained by institutional identity than by coordination need; no party outside the institution attests that Latin is still required as a working lingua franca.
narrative_ontology:disappearance_verdict(classical_latin_standard__continuity_reading, world_rearranges).
narrative_ontology:founding_problem_status(classical_latin_standard__continuity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(classical_latin_standard__continuity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(classical_latin_standard__continuity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(classical_latin_standard__continuity_reading, 0.4, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(classical_latin_standard__continuity_reading_tests).
:- end_tests(classical_latin_standard__continuity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.40) is moderate: the norm is not a rent-extraction scheme, but it does control access to a small set of posts, and the criterion of correctness is set by the people who hold them. Suppression (0.25) is low because the reading tolerates drift and the vernacular alternative is available everywhere; the residual suppression is the correction of barbarisms and the requirement of Latin for certain offices. Theater (0.48) is high and rising: much contemporary Latin is ceremonial (diplomas, mottos, orations) while the functional core has shrunk to curial documents, canon law, and nomenclature. Accessibility collapse (0.45) is middling: a learner can walk away into the vernacular, but inside the institution there is no way to be understood in the archive without the norm. Resistance (0.40) comes from the philological alternative and from vernacular preference. The temporal series runs on one shared grid (1500, 1600, 1750, 1900, 1965, 2020) so every metric is authored at every examined point: extraction declines as Latin's monopoly on learning ends, with a small late rise as Latin becomes a prestige marker; theater rises as function gives way to ceremony; suppression requirement declines as coercion gives way to voluntary entry.
 *
 * PERSPECTIVAL GAP:
 *   The same norm computes differently by seat. From the Academy and the credentialed Latinists, it is a heritage held and maintained, with the costs of teaching and lexicography carried by the people who benefit. From the vernacular-first learner, it is a gate whose key is held by others, with remediation costs paid now and entry uncertain. The incumbents have mobile exit and beneficiary standing; the learners have constrained exit and payer standing. Lay congregations experience Latin as incomprehension without a voice, and historical linguists can evaluate the transmission without either paying or collecting.
 *
 * DIRECTIONALITY LOGIC:
 *   clerical_and_academic_latinists are declared beneficiaries: the norm reserves offices, chairs, and editorial authority to those who already hold it, and their exit is mobile. vernacular_first_learners are declared victims: they bear the correction of barbarisms and the cost of conforming to a criterion they did not set, under constrained exit. The Academy administers the norm and can shift register at will, so it is an agenda-setter rather than a target. Lay congregations are excluded rather than charged: their cost is incomprehension, not sanction. No override is declared because the beneficiary/victim declarations plus exit options already carry the distinction.
 *
 * MANDATROPHY ANALYSIS:
 *   The continuity reading's mandate is to keep Latin usable as a working language. Working use has contracted to curial documents, canon law, liturgy in part, and scientific nomenclature, while ceremonial use has grown; the Academy still coins vocabulary actively, so the function is not dead. The classification should not collapse to pure extraction: the archive argument is real, and the coordination is load-bearing for the institution's own records. Nor should it collapse to pure coordination: the credential gates real posts, and the criterion of correctness is circular in a way that favors incumbents. The declared claim records both, and the rent-share omega is where the question stays open.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    continuity_of_transmission_under_speech_loss,
    'Is the transmission chain genuinely unbroken, or does it pass through centuries of learned, non-native use so that ''living form'' is a metaphor for a curriculum?',
    'Historical sociolinguistics of the Latin-Romance transition: whether any community transmitted Latin as a first language into the medieval period, and whether the learned chain preserves morphology in a way continuous with native use.',
    'If the chain is discontinuous, the continuity reading''s criterion loses its empirical anchor and the reconstruction reading gains force; if continuous, the reading''s claim that drift is development is vindicated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(continuity_of_transmission_under_speech_loss, empirical, 'Whether the living-transmission premise is empirically true.').

omega_variable(
    kernel_reading_location,
    'This story instantiates continuity_reading of the classical_latin_standard kernel. Where is the disagreement with the sibling readings located structurally?',
    'Side-by-side comparison of the readings: continuity locates authority in living practice; reconstruction locates it in the philologically recovered Classical corpus and treats post-Classical drift as corruption; hybrid splits the domains, granting Classical norms for composition and post-Classical legitimacy for technical and ecclesiastical use.',
    'Under reconstruction the beneficiary set shifts from clerical and academic users to philological specialists and the extraction moves into the academy''s career structure; under hybrid both seat sets are beneficiaries and the victim set narrows further.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Record of which reading this is and where the readings diverge.').

omega_variable(
    gatekeeping_rent_share,
    'How much of the extraction is the unavoidable cost of maintaining a transmissible standard (teaching, lexicography, archives) and how much is rent (offices and chairs reserved for the credentialed)?',
    'Costing instruction and editorial labor against the number and value of posts that require the credential, plus comparison with institutions that teach the same corpus without a credentialing monopoly.',
    'A high rent share would move the constraint toward extraction-dominant; a low rent share confirms that coordination and gatekeeping ride the same structure.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gatekeeping_rent_share, empirical, 'Coordination cost versus institutional rent in the Latin standard.').

omega_variable(
    barbarism_boundary_under_continuity,
    'Under a criterion that accepts drift, what still counts as a barbarism, and who bears that exclusion?',
    'Survey of correction practice in curial and academic Latin: which forms are corrected, and whether corrected authors are inside or outside the transmission institutions.',
    'If the exclusions fall mainly on outsiders, the declared minimal victim set is confirmed; if they fall on insiders, the victim set is larger than declared.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(barbarism_boundary_under_continuity, conceptual, 'Where the residual exclusion falls.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(classical_latin_standard__continuity_reading, 1500, 2020).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(clas_tr_t1500, classical_latin_standard__continuity_reading, theater_ratio, 1500, 0.15).
narrative_ontology:measurement(clas_tr_t1600, classical_latin_standard__continuity_reading, theater_ratio, 1600, 0.2).
narrative_ontology:measurement(clas_tr_t1750, classical_latin_standard__continuity_reading, theater_ratio, 1750, 0.28).
narrative_ontology:measurement(clas_tr_t1900, classical_latin_standard__continuity_reading, theater_ratio, 1900, 0.38).
narrative_ontology:measurement(clas_tr_t1965, classical_latin_standard__continuity_reading, theater_ratio, 1965, 0.45).
narrative_ontology:measurement(clas_tr_t2020, classical_latin_standard__continuity_reading, theater_ratio, 2020, 0.48).

% Extraction over time
narrative_ontology:measurement(clas_be_t1500, classical_latin_standard__continuity_reading, base_extractiveness, 1500, 0.5).
narrative_ontology:measurement(clas_be_t1600, classical_latin_standard__continuity_reading, base_extractiveness, 1600, 0.52).
narrative_ontology:measurement(clas_be_t1750, classical_latin_standard__continuity_reading, base_extractiveness, 1750, 0.45).
narrative_ontology:measurement(clas_be_t1900, classical_latin_standard__continuity_reading, base_extractiveness, 1900, 0.42).
narrative_ontology:measurement(clas_be_t1965, classical_latin_standard__continuity_reading, base_extractiveness, 1965, 0.38).
narrative_ontology:measurement(clas_be_t2020, classical_latin_standard__continuity_reading, base_extractiveness, 2020, 0.4).

% Suppression requirement over time
narrative_ontology:measurement(clas_su_t1500, classical_latin_standard__continuity_reading, suppression_requirement, 1500, 0.55).
narrative_ontology:measurement(clas_su_t1600, classical_latin_standard__continuity_reading, suppression_requirement, 1600, 0.55).
narrative_ontology:measurement(clas_su_t1750, classical_latin_standard__continuity_reading, suppression_requirement, 1750, 0.45).
narrative_ontology:measurement(clas_su_t1900, classical_latin_standard__continuity_reading, suppression_requirement, 1900, 0.35).
narrative_ontology:measurement(clas_su_t1965, classical_latin_standard__continuity_reading, suppression_requirement, 1965, 0.28).
narrative_ontology:measurement(clas_su_t2020, classical_latin_standard__continuity_reading, suppression_requirement, 2020, 0.25).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(classical_latin_standard__continuity_reading, information_standard).
narrative_ontology:affects_constraint(classical_latin_standard__continuity_reading, classical_latin_standard__reconstruction_reading).
narrative_ontology:affects_constraint(classical_latin_standard__continuity_reading, classical_latin_standard__hybrid_reading).

% DUAL FORMULATION NOTE:
% The classical Latin standard decomposes into three readings of one kernel. They share the corpus and the institutions but differ on the criterion of correctness: living transmission (this story), philological recovery of the Classical form, and a domain-split hybrid. They are linked because each cites the same evidence - the manuscripts, the grammarians, the curial practice - for different conclusions, and because resources (chairs, curial posts, editorial authority) are contested across them.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
