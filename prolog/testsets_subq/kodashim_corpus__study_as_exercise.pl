% ============================================================================
% CONSTRAINT STORY: kodashim_corpus__study_as_exercise
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-25
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_kodashim_corpus__study_as_exercise, []).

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
    narrative_ontology:suppression_profile/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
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
 *   constraint_id: kodashim_corpus__study_as_exercise
 *   human_readable: Kodashim Study as the Exercise of Sacrifice
 *   domain: religious/jewish/rabbinic/commitment-system
 *
 * SUMMARY:
 *   The order Kodashim legislates the sacrificial service -- the burnt
 *   offering, the sin offering, the guilt offering, the meal offerings, the
 *   firstborn, the valuations, the trespasses against consecrated property --
 *   and has had no altar to describe since the destruction of the Second
 *   Temple. This constraint is the study_as_exercise reading of the
 *   kodashim_corpus kernel: the study of those laws is itself the performance
 *   of the mitzvah, so the corpus is not a record of a suspended rite but the
 *   present site of one, occupied through continuous intellectual-spiritual
 *   engagement. The reading is the tradition's own: the Talmudic dicta that
 *   whoever occupies himself with the Torah of the burnt offering is as
 *   though he offered it, the liturgical recitation of the offerings, and the
 *   yeshiva curriculum that treats Kodashim as live law. Its structural
 *   profile is coordination, not extraction: no animal is slaughtered, no
 *   household is assessed, and no one is deprived in order for the study to
 *   be performed. The scholars are beneficiaries of an arrangement they
 *   themselves sustain, and the interpretive authorities who administer the
 *   curriculum are beneficiaries second and agenda-setters first. The seats
 *   the reading does not serve are the hereditary priesthood, whose operative
 *   role it reassigns to scholars, and historical-critical scholars, whose
 *   account of the equivalence as a post-destruction construction has no
 *   standing inside the normative conversation.
 *
 * KEY AGENTS:
 *   - yeshiva_kodashim_students: primary beneficiary (moderate/constrained) -- claims the merit, bears the study cost
 *   - daf_yomi_lay_students: secondary beneficiary (moderate/mobile) -- shares the merit without institutional dependence
 *   - rabbinic_interpretive_authorities: agenda-setter and beneficiary (institutional/arbitrage) -- administers the curriculum, accrues the authority
 *   - temple_priesthood_lineage: excluded seat (moderate/constrained) -- holds the lineage for the rite the reading reassigns
 *   - historical_critical_scholars: excluded analytical seat (analytical/analytical) -- contests the equivalence from outside the normative conversation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(kodashim_corpus__study_as_exercise, 0.12).
domain_priors:suppression_score(kodashim_corpus__study_as_exercise, 0.15).
domain_priors:theater_ratio(kodashim_corpus__study_as_exercise, 0.24).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(kodashim_corpus__study_as_exercise, extractiveness, 0.12).
narrative_ontology:constraint_metric(kodashim_corpus__study_as_exercise, suppression_requirement, 0.15).
narrative_ontology:constraint_metric(kodashim_corpus__study_as_exercise, theater_ratio, 0.24).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(kodashim_corpus__study_as_exercise, accessibility_collapse, 0.3).
narrative_ontology:constraint_metric(kodashim_corpus__study_as_exercise, resistance, 0.3).

% --- Constraint claim ---
narrative_ontology:constraint_claim(kodashim_corpus__study_as_exercise, rope).
narrative_ontology:human_readable(kodashim_corpus__study_as_exercise, "Kodashim Study as the Exercise of Sacrifice").
narrative_ontology:topic_domain(kodashim_corpus__study_as_exercise, "religious/jewish/rabbinic/commitment-system").

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(kodashim_corpus__study_as_exercise, 'a1246498-f59a-4479-ae04-c13a6e23c171').
narrative_ontology:cs_kernel_codification('a1246498-f59a-4479-ae04-c13a6e23c171', fixed_text).
narrative_ontology:cs_authority_grounding('a1246498-f59a-4479-ae04-c13a6e23c171', lineage).
narrative_ontology:cs_interpretation_layer_present('a1246498-f59a-4479-ae04-c13a6e23c171').
narrative_ontology:cs_reading_relation('a1246498-f59a-4479-ae04-c13a6e23c171', kodashim_corpus__performance_only, forecloses).
narrative_ontology:cs_reading_relation('a1246498-f59a-4479-ae04-c13a6e23c171', kodashim_corpus__substitution_archive, influences).
narrative_ontology:cs_axiom('a1246498-f59a-4479-ae04-c13a6e23c171', foundational, study_is_the_offering).
narrative_ontology:cs_axiom_status(study_is_the_offering, holdable).
narrative_ontology:cs_axiom_grounding('a1246498-f59a-4479-ae04-c13a6e23c171', study_is_the_offering, theological).
narrative_ontology:cs_axiom('a1246498-f59a-4479-ae04-c13a6e23c171', secondary, continuous_engagement_sustains_the_cultic_order).
narrative_ontology:cs_axiom_status(continuous_engagement_sustains_the_cultic_order, holdable).
narrative_ontology:cs_axiom_grounding('a1246498-f59a-4479-ae04-c13a6e23c171', continuous_engagement_sustains_the_cultic_order, instrumental).
narrative_ontology:cs_reference_frame('a1246498-f59a-4479-ae04-c13a6e23c171', study_as_present_avodah).
narrative_ontology:cs_drift_state('a1246498-f59a-4479-ae04-c13a6e23c171', contemporary_pluralist_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('a1246498-f59a-4479-ae04-c13a6e23c171', '').
narrative_ontology:cs_kernel_id(kodashim_corpus__study_as_exercise, kodashim_corpus).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(kodashim_corpus__study_as_exercise, yeshiva_kodashim_students).
narrative_ontology:constraint_beneficiary(kodashim_corpus__study_as_exercise, daf_yomi_lay_students).
narrative_ontology:constraint_beneficiary(kodashim_corpus__study_as_exercise, rabbinic_interpretive_authorities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Set the curriculum, authorize who may teach, decide what counts as study, and administer the liturgical calendar through which the offerings are recited. Their standing rests on being the current link in a chain of transmission, and the arrangement underwrites that standing: they are the ones who can move between treating the corpus as presently occupied and treating it as awaiting restoration without leaving the structure.
narrative_ontology:constraint_stakeholder(kodashim_corpus__study_as_exercise, rabbinic_interpretive_authorities, agenda_setter,
    institutional, generational, arbitrage, global).
narrative_ontology:stakeholder_secondary_role(kodashim_corpus__study_as_exercise, rabbinic_interpretive_authorities, beneficiary).

% Learn the sacrificial order full time in a curriculum that treats its laws as live. They are the direct claimants of the merit of the offering without the cost of an animal; what they pay is study hours and forgone income, and what holds them is communal expectation plus the identity that full-time learning confers. Leaving the bench is possible but costs them their standing and their social world.
narrative_ontology:constraint_stakeholder(kodashim_corpus__study_as_exercise, yeshiva_kodashim_students, beneficiary,
    moderate, biographical, constrained, local).

% Participate in the daily page cycle that carries Kodashim along with the rest of the Talmud, across every country where the cycle is kept. Their engagement is voluntary and revocable at any page; they receive continuity, literacy, and a share in the merit without the institutional dependence of the full-time student. Nothing is extracted from them that they do not freely give.
narrative_ontology:constraint_stakeholder(kodashim_corpus__study_as_exercise, daf_yomi_lay_students, beneficiary,
    moderate, biographical, mobile, global).

% Carry the hereditary eligibility for the actual rite that the reading relocates into the study hall. They retain honorific prerogatives (the first aliyah, the priestly blessing, the Yom Kippur recitation of the service) but no operative role in the exercise, and the priestly portions that sustained the altar service have no counterpart in the study regime. They would have something to say about who performs the avodah; the arrangement's agenda is not set through them.
narrative_ontology:constraint_stakeholder(kodashim_corpus__study_as_exercise, temple_priesthood_lineage, excluded,
    moderate, generational, constrained, global).

% Reconstruct the post-destruction formation of the equivalence claim from textual and historical evidence. They hold that the corpus's present-tense normative force is a rabbinic settlement rather than a datum, and they have no seat in the normative conversation, because the corpus's authority does not run through their methods. Their account of the constraint is audible only outside the community that administers it.
narrative_ontology:constraint_stakeholder(kodashim_corpus__study_as_exercise, historical_critical_scholars, excluded,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(kodashim_corpus__study_as_exercise, diffuse).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a trans-generational community of interpretation around a fixed cultic corpus that has had no altar since the Second Temple: it coordinates shared attention to the same texts, a common argumentative standard, continuity of ritual expertise, and the community's self-understanding as the continuing people of the avodah.
% TRANSFER_FUNCTION: Moves the standing of the offering from the altar to the study hall: the offerer's animal cost becomes the student's study time, the priest's officiating role becomes the interpreter's, and interpretive authority over what counts as engagement accrues to the rabbinic class that administers the curriculum.
% ABSENT_VOICES: The hereditary priesthood, whose lineage qualifies them for the actual rite and whose performative role the reading reassigns; women, barred from the beit midrash in parts of the Orthodox world that carry the practice; and historical-critical scholars, who would say the equivalence is a post-destruction construction. None of these sits in the normative conversation through which the corpus's authority runs.
% DISAPPEARANCE_RATIONALE: The text would survive as literature, but the yeshiva curriculum, the daily page cycle, the liturgical recitation of the offerings, and the rabbinic authority that rests on continuous occupation of the corpus would reorganize. The corpus would drift toward the archival reading, and the community's self-understanding of being engaged in avodah would lose its object.
% FOUNDING_PROBLEM: After the destruction of the Second Temple the sacrificial service could not be performed, yet the covenant mandated continuous avodah, and the corpus of sacrificial law had to remain live rather than become a dead record of an unrepeatable cult.
% FOUNDING_PROBLEM_CORROBORATION: The reality of the problem is attested outside the benefiting parties by the historical record of the destruction and by the liturgical structure that presupposes it (the mussaf recitation, the korbanot passages, the mourning for the Temple). That study ANSWERS it is attested mainly by the tradition's own authorities and the yeshiva world that administers the curriculum; the performance_only reading within the tradition attests the problem is live but unmet, and historical-critical scholarship attests the problem is real while the solution is a post-destruction construction. No party outside the benefiting set attests that study is the complete performance.
narrative_ontology:disappearance_verdict(kodashim_corpus__study_as_exercise, world_rearranges).
narrative_ontology:founding_problem_status(kodashim_corpus__study_as_exercise, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(kodashim_corpus__study_as_exercise, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(kodashim_corpus__study_as_exercise, 'none', 1).
narrative_ontology:epsilon_provenance(kodashim_corpus__study_as_exercise, 0.12, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(kodashim_corpus__study_as_exercise_tests).
:- end_tests(kodashim_corpus__study_as_exercise_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored low (0.12) and rising slowly: the arrangement transfers almost nothing away from its participants. What it costs is study time, borne by the same people who claim the merit; the support economy that funds full-time learners is a separate arrangement (see the support_economy_extraction omega) and is not counted here, since counting it would make the interpretive claim pay for the economics of a different constraint. Suppression is low (0.15): participation is voluntary, exit is socially costly but real, and no coercive machinery maintains the claim. Theater is moderate (0.24) and rising: as the corpus becomes an object of scholastic mastery and the 'as if' formula carries more of the load, more of the activity maintains the claim's form rather than exercising it. Accessibility collapse is low (0.30): once the claim is understood the alternatives do not vanish -- one may pray, do chesed, study other orders, or await the Temple. Resistance is moderate (0.30), and its strongest source is internal to the tradition (the performance_only reading) rather than external. Both measurement series share one time grid so no row is backfilled from a scalar.
 *
 * PERSPECTIVAL GAP:
 *   From the student's seat the constraint is a gift: the merit of the offering without the cost of the animal. From the priestly lineage's seat it is a reassignment: the rite they are eligible to perform is performed textually by someone else. From the historical critic's seat it is a construction that reads its own practice back into the verse. The two student seats diverge even at equal power atoms -- the yeshiva student's exit is constrained by identity and community, the lay participant's is mobile at any page -- which is exactly the kind of same-level asymmetry the structural data are meant to carry. The engine computes these seats; the reading's claim is that only the first is the true one, and the story does not adjudicate that.
 *
 * DIRECTIONALITY LOGIC:
 *   Scholars are beneficiaries with constrained exit: the arrangement subsidizes them with merit, status, and community, and leaving costs identity. The lay participant is a beneficiary with mobile exit: nothing is taken and he can stop at any page. The interpretive authorities are beneficiaries and agenda-setters at once: they collect the authority that continuous occupation underwrites while setting what counts as occupation. The priestly lineage is excluded rather than targeted -- nothing is taken from them in the study regime, but the role they would hold in the performance regime is not theirs here. The critics are an analytical seat outside the normative conversation, with no directionality in the arrangement's own terms.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate here is not atrophied: the reading holds the exercise is live and the corpus occupied now. The classification must still prevent two mislabels. First, selective practice (most learners study little Kodashim) can look like inertia maintained theatrically, but theater is authored at 0.24 and extraction is genuinely low, so the honest profile is coordination with drift, not a spent mandate. Second, the identity framing of the practice ('this is who we are as the people of the avodah') is exactly the cover story the framework warns about for identity_coordination; what distinguishes this case is that no concentrated beneficiary captures a transfer and exit options are real. If the support-economy omega resolves toward substantial extraction, that verdict belongs to the support constraint, not to this one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (study_as_exercise) of the kodashim_corpus kernel: where exactly does it disagree with its siblings, and what would change structurally if another reading were adopted?',
    'Compare the readings on the same evidence -- the Talmudic ''as if he offered'' dicta and their parallels, the liturgical recitation of the offerings, and the yeshiva curriculum -- and identify which element each reading treats as the site of the corpus''s normative force: present exercise, future restoration, or past archive.',
    'If the corpus is an archive, the beneficiary set is custodians rather than exercisers and the coordination function is historiographic; if it is a husk, study is preparation and the extraction calculus shifts to maintaining a suspended rite. The reading adopted also determines whether the ''as if'' language asserts identity or resemblance.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the disagreement among the three Kodashim readings.').

omega_variable(
    support_economy_extraction,
    'Does the institutional support economy around full-time Kodashim study -- stipends, family income, donors -- constitute an extraction that this reading''s no-victim profile conceals?',
    'Decompose the support arrangement into its own constraint and measure the incidence of its costs across learners, spouses, and donors, rather than attributing them to the interpretive claim.',
    'If the support economy is substantially extractive from families, the benign classification of the interpretive claim must not be transferred to it, and the composite ''yeshiva world'' would present a mixed profile even though the claim itself does not.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(support_economy_extraction, empirical, 'Whether the study economy hides an extraction not counted here.').

omega_variable(
    priestly_role_reassignment,
    'Is the reassignment of the avodah from the hereditary priesthood to the scholarly class a legitimate diffusion of the rite or a deprivation of the kohanim?',
    'Take the kohanim''s own testimony, and compare the prerogatives they retain (the first aliyah, the priestly blessing, the Yom Kippur recitation of the service) with the operative role the performance reading would give them.',
    'If deprivation, this reading acquires a victim set and moves toward a hybrid classification; if legitimate diffusion, the excluded seat is analytical rather than harmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(priestly_role_reassignment, preference, 'Whether reassigning the rite from priests to scholars harms the priests.').

omega_variable(
    keilu_identity_or_resemblance,
    'Does the Talmudic ''as if he offered'' (ke''ilu) language assert identity between study and sacrifice, or only resemblance?',
    'Read the dicta against the parallel cases where ke''ilu is used (for example, as if he built the Temple) and against the halakhic consequences the tradition draws: an identity reading licenses treating study as a discharge of the obligation, a resemblance reading only as a credit.',
    'If resemblance, this reading drifts toward the archival reading and its extractiveness rises; if identity, the reading stands as authored.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(keilu_identity_or_resemblance, conceptual, 'Identity versus resemblance in the substitution formula.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(kodashim_corpus__study_as_exercise, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(koda_tr_t0, kodashim_corpus__study_as_exercise, theater_ratio, 0, 0.12).
narrative_ontology:measurement(koda_tr_t5, kodashim_corpus__study_as_exercise, theater_ratio, 5, 0.14).
narrative_ontology:measurement(koda_tr_t10, kodashim_corpus__study_as_exercise, theater_ratio, 10, 0.16).
narrative_ontology:measurement(koda_tr_t15, kodashim_corpus__study_as_exercise, theater_ratio, 15, 0.18).
narrative_ontology:measurement(koda_tr_t20, kodashim_corpus__study_as_exercise, theater_ratio, 20, 0.2).
narrative_ontology:measurement(koda_tr_t25, kodashim_corpus__study_as_exercise, theater_ratio, 25, 0.22).
narrative_ontology:measurement(koda_tr_t30, kodashim_corpus__study_as_exercise, theater_ratio, 30, 0.24).

% Extraction over time
narrative_ontology:measurement(koda_be_t0, kodashim_corpus__study_as_exercise, base_extractiveness, 0, 0.05).
narrative_ontology:measurement(koda_be_t5, kodashim_corpus__study_as_exercise, base_extractiveness, 5, 0.06).
narrative_ontology:measurement(koda_be_t10, kodashim_corpus__study_as_exercise, base_extractiveness, 10, 0.08).
narrative_ontology:measurement(koda_be_t15, kodashim_corpus__study_as_exercise, base_extractiveness, 15, 0.09).
narrative_ontology:measurement(koda_be_t20, kodashim_corpus__study_as_exercise, base_extractiveness, 20, 0.1).
narrative_ontology:measurement(koda_be_t25, kodashim_corpus__study_as_exercise, base_extractiveness, 25, 0.11).
narrative_ontology:measurement(koda_be_t30, kodashim_corpus__study_as_exercise, base_extractiveness, 30, 0.12).

% Suppression authored static: scalar-only by design, no temporal series
narrative_ontology:suppression_profile(kodashim_corpus__study_as_exercise, static).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(kodashim_corpus__study_as_exercise, identity_coordination).
narrative_ontology:affects_constraint(kodashim_corpus__study_as_exercise, kodashim_corpus__performance_only).
narrative_ontology:affects_constraint(kodashim_corpus__study_as_exercise, kodashim_corpus__substitution_archive).

% DUAL FORMULATION NOTE:
% Constraint family: kodashim_corpus decomposes into three readings of the same standing arrangement -- performance_only (a husk awaiting restoration), study_as_exercise (present occupation through study), and substitution_archive (a memorial archive of the superseded). They share the referent but not their extraction profiles: the performance reading carries the animal and household costs of the actual cult, the study reading carries almost none, and the archive reading carries the maintenance costs of a historical discipline. Each is written as its own story; this one is study_as_exercise.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
