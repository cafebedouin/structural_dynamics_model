% ============================================================================
% CONSTRAINT STORY: sacrifice_commandment__archive_maintenance
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_sacrifice_commandment__archive_maintenance, []).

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
 *   constraint_id: sacrifice_commandment__archive_maintenance
 *   human_readable: Sacrificial Archive Maintenance: Study as Preservation for Future Restoration
 *   domain: religious/halakhic
 *
 * SUMMARY:
 *   The post-destruction regime of sacrificial law is a preservation
 *   apparatus: an entire corpus of procedure, genealogy, materials, and
 *   liturgy maintained by study houses, priestly lineages, and lay households
 *   without the Temple that would employ it. This reading holds that present
 *   study preserves technical knowledge for a future restoration and does not
 *   constitute present worship. The constraint is claimed as a tangled rope:
 *   a genuine coordination function (transmitting a complex tradition and
 *   sustaining communal identity across interruption) bound to asymmetric
 *   extraction (institutional authority and material support flowing to
 *   administrators, benefit deferred to a voiceless future generation, and
 *   costs borne by households and, prospectively, by animals).
 *
 * KEY AGENTS:
 *   - KEY AGENTS (by structural relationship):
 *   - - rabbinic_academies: Primary administrator and beneficiary (institutional/constrained) - sets curriculum, holds interpretive authority, receives communal funding
 *   - - priestly_lineages: Hereditary beneficiary and bearer of deferred function (organized/identity_locked) - status and entitlements without service
 *   - - observant_households: Primary payer (moderate/constrained) - funds and studies, bears the deferred obligation
 *   - - future_temple_community: Intended beneficiary, structurally absent (powerless/constrained) - cannot consent or specify its needs
 *   - - sacrificial_animals: Voiceless payer (powerless/trapped) - the beings the preserved practice would consume
 *   - - temple_mount_custodians: External veto holder (institutional/mobile) - gates actualization without a seat in the halakhic conversation
 *   - - temple_restoration_activists: Excluded actualizers (organized/constrained) - accept the archive, reject the deferral
 *   - - dissenting_interpreters: Excluded critics (moderate/mobile) - deny the archive's authority or read it as literature
 *   - - women_in_study_and_transmission: Excluded transmitters (moderate/constrained) - sustain the archive without officiating or adjudicating authority
 *   - - comparative_religion_scholars: Analytical observer (analytical/analytical) - describes without collecting or paying
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(sacrifice_commandment__archive_maintenance, 0.48).
domain_priors:suppression_score(sacrifice_commandment__archive_maintenance, 0.52).
domain_priors:theater_ratio(sacrifice_commandment__archive_maintenance, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(sacrifice_commandment__archive_maintenance, extractiveness, 0.48).
narrative_ontology:constraint_metric(sacrifice_commandment__archive_maintenance, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(sacrifice_commandment__archive_maintenance, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(sacrifice_commandment__archive_maintenance, accessibility_collapse, 0.38).
narrative_ontology:constraint_metric(sacrifice_commandment__archive_maintenance, resistance, 0.42).

% --- Constraint claim ---
narrative_ontology:constraint_claim(sacrifice_commandment__archive_maintenance, tangled_rope).
narrative_ontology:human_readable(sacrifice_commandment__archive_maintenance, "Sacrificial Archive Maintenance: Study as Preservation for Future Restoration").
narrative_ontology:topic_domain(sacrifice_commandment__archive_maintenance, "religious/halakhic").

domain_priors:requires_active_enforcement(sacrifice_commandment__archive_maintenance).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(sacrifice_commandment__archive_maintenance, 'beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b').
narrative_ontology:cs_kernel_codification('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', fixed_text).
narrative_ontology:cs_authority_grounding('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', lineage).
narrative_ontology:cs_interpretation_layer_present('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b').
narrative_ontology:cs_reading_relation('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', sacrifice_commandment__performance_only, coexists_with).
narrative_ontology:cs_reading_relation('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', sacrifice_commandment__study_as_performance, forecloses).
narrative_ontology:cs_axiom('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', foundational, study_preserves_without_offering).
narrative_ontology:cs_axiom_status(study_preserves_without_offering, holdable).
narrative_ontology:cs_axiom_grounding('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', study_preserves_without_offering, conventional).
narrative_ontology:cs_axiom('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', secondary, restoration_contingency_warrants_present_cost).
narrative_ontology:cs_axiom_status(restoration_contingency_warrants_present_cost, holdable).
narrative_ontology:cs_axiom_grounding('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', restoration_contingency_warrants_present_cost, instrumental).
narrative_ontology:cs_reference_frame('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', operational_temple_service).
narrative_ontology:cs_drift_state('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', post_destruction_diaspora_consolidation, gap(practice_drift, severe, true)).
narrative_ontology:cs_created_at('beedc34a-b4ba-4cea-ad49-7e8f71a3ae4b', '').
narrative_ontology:cs_kernel_id(sacrifice_commandment__archive_maintenance, sacrifice_commandment).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(sacrifice_commandment__archive_maintenance, rabbinic_academies).
narrative_ontology:constraint_beneficiary(sacrifice_commandment__archive_maintenance, priestly_lineages).
narrative_ontology:constraint_beneficiary(sacrifice_commandment__archive_maintenance, future_temple_community).
narrative_ontology:constraint_victim(sacrifice_commandment__archive_maintenance, observant_households).
narrative_ontology:constraint_victim(sacrifice_commandment__archive_maintenance, sacrificial_animals).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(sacrifice_commandment__archive_maintenance, priestly_lineages).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Define the curriculum of sacrificial law, adjudicate who may transmit it, and administer the communal funds that sustain the study houses. They hold the authority to rule on what counts as legitimate preservation and draw standing and material support from the ongoing mandate. Leaving the arrangement would mean dissolving the institutions built on it.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, rabbinic_academies, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(sacrifice_commandment__archive_maintenance, rabbinic_academies, beneficiary).

% Hold hereditary status, honor, and certain consumption entitlements tied to a service they cannot perform. Their genealogy is meticulously preserved for a restoration they cannot bring about, and their ritual identity is ascribed rather than chosen. Many press to turn preservation into actualization; the decision is kept elsewhere.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, priestly_lineages, beneficiary,
    organized, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(sacrifice_commandment__archive_maintenance, priestly_lineages, payer).

% Fund the study houses, educate their children in the sacrificial corpus, and observe the ancillary commandments that depend on the archive's rulings. They carry the ongoing cost of an obligation they believe cannot be discharged, with the promised return deferred to a future they will not see. Leaving is possible but costs community, family, and identity.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, observant_households, payer,
    moderate, biographical, constrained, global).

% The intended recipient of the preserved knowledge, not yet present and unable to consent, object, or specify what it will need. Whatever the archive gets wrong will be inherited by them as fact. They gain only if the restoration occurs and the transmission is accurate.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, future_temple_community, beneficiary,
    powerless, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(sacrifice_commandment__archive_maintenance, future_temple_community, excluded).

% The living beings whose bodies the preserved law is about: the archive specifies which animals, which defects, which procedures. They have no voice, no exit, and no standing in the debate over whether the knowledge should ever be used. Their fate is decided entirely by how the human parties resolve the question of restoration.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, sacrificial_animals, payer,
    powerless, immediate, trapped, regional).

% Control physical access to the site where any restoration would occur, through state and religious authorities with veto power over excavation, visitation, and rites. They are not party to the halakhic archive and hold no interpretive role in it, yet they gate its actualization more decisively than most of its participants.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, temple_mount_custodians, excluded,
    institutional, generational, mobile, national).

% Accept the archive's content but reject its deferral: they breed candidate red heifers, reconstruct vessels, train priests, and petition for access. Mainstream authorities treat them as premature or fringe, while they argue the archive is meaningless without actualization. They bear political, legal, and reputational costs for a practice the dominant regime keeps theoretical.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, temple_restoration_activists, excluded,
    organized, biographical, constrained, national).

% Karaite, historical-critical, secular, and other readers who deny that the rabbinic archive carries the authority it claims, or who read the sacrificial corpus as ancient Near Eastern literature rather than a live command. They stand outside the transmission chain that decides what the archive means, and their objections do not enter its internal adjudication.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, dissenting_interpreters, excluded,
    moderate, biographical, mobile, global).

% Teach, study, and transmit the archive in households, schools, and women's study frameworks, and bear much of the daily observance that surrounds it, while being barred from the officiating roles and largely from the adjudicating institutions that decide what the archive means. Their relation to the sacrificial law is mediated by an authority they do not hold.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, women_in_study_and_transmission, excluded,
    moderate, biographical, constrained, global).

% Study the archive as a case of textual preservation without institutional context, comparing it with other traditions that maintained ritual knowledge through interruption. They neither collect from it nor pay its costs and can describe its structure without being bound by its claims.
narrative_ontology:constraint_stakeholder(sacrifice_commandment__archive_maintenance, comparative_religion_scholars, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(sacrifice_commandment__archive_maintenance, rabbinic_academies).
narrative_ontology:fixing_cost_class(sacrifice_commandment__archive_maintenance, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Preserves and transmits a specialized body of law, genealogy, liturgy, materials knowledge, and ritual craft across generations when the institution that would employ it does not exist, while maintaining communal identity and continuity in the interim.
% TRANSFER_FUNCTION: Moves study labor, funding, and communal attention from households to academies and their officeholders; moves honor and consumption entitlements to priestly lineages; defers the promised benefit to a future temple community while the costs fall on the present generation and, prospectively, on the animals the preserved practice would consume.
% ABSENT_VOICES: The future temple community cannot speak for itself; the sacrificial animals have no voice at all; dissenting interpreters and the women who transmit the archive are outside the adjudicating structure; the Temple Mount custodians hold decisive external power without a seat in the halakhic conversation; restoration activists press for a future the authorities refuse to schedule.
% DISAPPEARANCE_RATIONALE: If the archive-maintenance norm vanished overnight, the study houses would lose a central mandate, the priestly lineages would lose the rationale for their status and genealogy, the sacrificial corpus would become an antiquarian text, and any future restoration community would inherit nothing usable.
% FOUNDING_PROBLEM: The destruction of the Temple left a whole legal, genealogical, and ritual apparatus without its operational setting; the community needed a way to keep the commandment's knowledge intact and its identity coherent until service could resume.
% FOUNDING_PROBLEM_CORROBORATION: The administering academies and priestly lineages attest that the problem is live, but they are beneficiaries of that answer. Outside the beneficiary set: restoration activists attest it is live precisely because they want actualization now; historical-critical scholars and several modern Jewish movements attest it is effectively dead as a technical matter and that the archive now serves identity rather than restoration; the Temple Mount custodians attest by their veto that restoration is not presently operational.
narrative_ontology:disappearance_verdict(sacrifice_commandment__archive_maintenance, world_rearranges).
narrative_ontology:founding_problem_status(sacrifice_commandment__archive_maintenance, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(sacrifice_commandment__archive_maintenance, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(sacrifice_commandment__archive_maintenance, 'none', 1).
narrative_ontology:epsilon_provenance(sacrifice_commandment__archive_maintenance, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(sacrifice_commandment__archive_maintenance_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(sacrifice_commandment__archive_maintenance, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(sacrifice_commandment__archive_maintenance_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.48): the archive consumes real labor and resources while its promised return is unverifiable in the present. Suppression (0.52) is moderate because participation is sustained by communal norms, authority over legitimate interpretation, and the social cost of exit rather than physical coercion. Theater ratio (0.44) reflects that preservation is partly real transmission and partly the ritualized performance of a service that cannot occur; it has risen over the interval as the institutional apparatus grew around a deferred function. Accessibility collapse (0.38) is low-to-moderate because rival readings, rival religions, and secular exits remain available and live. Resistance (0.42) comes from restorationists who reject deferral, from dissenters who reject the archive's authority, and from modern movements that reject the obligation. The suppression series is authored because enforcement capacity genuinely changes over the interval: consolidation after the destruction, the medieval communal apparatus, then modern erosion of coercive jurisdiction alongside new ideological discipline. All metrics share one time grid (six points, 70-2025) so no metric is sampled at a time where another is missing; the pre-modern values are scholarly estimates from the documentary record rather than direct measurements.
 *
 * PERSPECTIVAL GAP:
 *   From the academy seat the regime is a live coordination success: knowledge transmitted, identity maintained, funds administered for a purpose. From the household seat the same structure is a standing bill for a service it will never witness. From the priestly seat it is a hereditary honor without a function. From the future generation's seat it is an unrequested inheritance. The engine computes these per-seat classifications from the structural data; the authored claim does not adjudicate among them.
 *
 * DIRECTIONALITY LOGIC:
 *   The academies are structural beneficiaries with constrained exit (low d): they collect authority and resources. Priestly lineages are beneficiaries whose identity is ascribed and whose function is deferred (dual position, d nearer the middle). Households are targets with constrained but real exit (high d): they pay and can leave at identity cost. Animals are the extreme target seat (trapped, powerless, high d). Dissenters, custodians, activists, women, and scholars sit outside the beneficiary/victim declarations and take fallback directionality from their power atoms. No override is declared because the derivation from beneficiary/victim plus exit already captures these relationships; the priestly dual position is expressed by the secondary role and by identity-locked exit rather than by a numeric override.
 *
 * MANDATROPHY ANALYSIS:
 *   Is the archive's mandate alive or atrophied? This reading claims it is live because transmission remains real and the restoration horizon remains load-bearing for participants. The piton alternative is serious: after two millennia the theater ratio is substantial and the beneficiary structure is concentrated in administrators, which is what a degraded arrangement looks like. The distinction is not settled here: if restoration is unreachable, the same structure is a piton; if it is reachable, it is a tangled rope with a genuine deferred coordination function. The omega records the fork. Classifying it as a snare would overstate coercion (exit exists and many participants affirm the practice); classifying it as pure rope would ignore the concentrated beneficiaries and the voiceless future generation.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does this reading sit relative to the sibling readings of the sacrifice_commandment kernel, and which structural element decides between them?',
    'Comparative structural analysis of the readings on the same referent: what each says present study accomplishes (preservation, fulfillment, or nothing), and which observable would discriminate them in practice.',
    'If present study functions as fulfillment, extraction falls and the constraint moves toward rope; if it functions as memory only, the archive is closer to a piton or scaffold.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of a contested kernel; the disagreement is located in the status of present study, not in the commandment''s text.').

omega_variable(
    present_value_vs_future_utility,
    'Does the preserved knowledge retain enough technical accuracy and usability to serve an actual restoration, or is future utility a post-hoc justification for present institutional practice?',
    'Comparison of the archive''s specifications against what a restored service would require, plus cases where preserved ritual knowledge was actually reactivated after long interruption.',
    'If the knowledge is not usable, the reading''s central justification fails and the arrangement resembles a piton sustained by inertia; if usable, the deferred-benefit structure is genuine and the tangled-rope claim holds.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(present_value_vs_future_utility, empirical, 'Whether transmission preserves usable capacity or only the appearance of it.').

omega_variable(
    scaffold_horizon_vs_stabilized_regime,
    'Is the archive a transitional scaffold with a real sunset at restoration, or a stabilized institution whose persistence no longer depends on the transition?',
    'Observation of institutional investment, endowment, and recruitment over time: a scaffold should shed capacity as its horizon is judged redundant, while a stabilized regime grows capacity indefinitely.',
    'If stabilized, the claimed tangled-rope reading should shift toward piton or snare; if transitional, a scaffold classification with the restoration horizon as sunset clause is more accurate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(scaffold_horizon_vs_stabilized_regime, empirical, 'Whether the messianic horizon is a real sunset or an indefinite deferral.').

omega_variable(
    animal_victim_standing,
    'Are the sacrificial animals properly counted as victims of the present arrangement, given that no sacrifice currently occurs?',
    'Ethical analysis of prospective harm and of the industries that maintain sacrificial stocks, compared with the treatment of other prospective victim classes.',
    'If animals are not victims now, the victim set shrinks to households and the picture is more symmetric; if they are, the arrangement carries a voiceless class onto which the costs are entirely deferred if restoration occurs.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(animal_victim_standing, preference, 'Whether prospective and instrumental harm to animals counts in the present extraction accounting.').

omega_variable(
    suppression_mechanism_ambiguity,
    'Is the suppression measured here structural (communal enforcement, exclusion of dissenters, economic dependence) or internalized (believers holding the obligation as their own)?',
    'Post-exit suppression trajectory: whether those who leave the community carry the normative pressure with them or shed it.',
    'If internalized, the effective suppression is higher than the structural measure suggests, since individuals carry the enforcement after exit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_mechanism_ambiguity, empirical, 'Structural vs. internalized suppression in the communal enforcement of the archive.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(sacrifice_commandment__archive_maintenance, 70, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sacr_tr_t70, sacrifice_commandment__archive_maintenance, theater_ratio, 70, 0.2).
narrative_ontology:measurement(sacr_tr_t500, sacrifice_commandment__archive_maintenance, theater_ratio, 500, 0.28).
narrative_ontology:measurement(sacr_tr_t1000, sacrifice_commandment__archive_maintenance, theater_ratio, 1000, 0.34).
narrative_ontology:measurement(sacr_tr_t1500, sacrifice_commandment__archive_maintenance, theater_ratio, 1500, 0.4).
narrative_ontology:measurement(sacr_tr_t1900, sacrifice_commandment__archive_maintenance, theater_ratio, 1900, 0.46).
narrative_ontology:measurement(sacr_tr_t2025, sacrifice_commandment__archive_maintenance, theater_ratio, 2025, 0.44).

% Extraction over time
narrative_ontology:measurement(sacr_be_t70, sacrifice_commandment__archive_maintenance, base_extractiveness, 70, 0.3).
narrative_ontology:measurement(sacr_be_t500, sacrifice_commandment__archive_maintenance, base_extractiveness, 500, 0.4).
narrative_ontology:measurement(sacr_be_t1000, sacrifice_commandment__archive_maintenance, base_extractiveness, 1000, 0.44).
narrative_ontology:measurement(sacr_be_t1500, sacrifice_commandment__archive_maintenance, base_extractiveness, 1500, 0.47).
narrative_ontology:measurement(sacr_be_t1900, sacrifice_commandment__archive_maintenance, base_extractiveness, 1900, 0.5).
narrative_ontology:measurement(sacr_be_t2025, sacrifice_commandment__archive_maintenance, base_extractiveness, 2025, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(sacr_su_t70, sacrifice_commandment__archive_maintenance, suppression_requirement, 70, 0.3).
narrative_ontology:measurement(sacr_su_t500, sacrifice_commandment__archive_maintenance, suppression_requirement, 500, 0.42).
narrative_ontology:measurement(sacr_su_t1000, sacrifice_commandment__archive_maintenance, suppression_requirement, 1000, 0.48).
narrative_ontology:measurement(sacr_su_t1500, sacrifice_commandment__archive_maintenance, suppression_requirement, 1500, 0.5).
narrative_ontology:measurement(sacr_su_t1900, sacrifice_commandment__archive_maintenance, suppression_requirement, 1900, 0.55).
narrative_ontology:measurement(sacr_su_t2025, sacrifice_commandment__archive_maintenance, suppression_requirement, 2025, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(sacrifice_commandment__archive_maintenance, identity_coordination).
narrative_ontology:affects_constraint(sacrifice_commandment__archive_maintenance, sacrifice_commandment__performance_only).
narrative_ontology:affects_constraint(sacrifice_commandment__archive_maintenance, sacrifice_commandment__study_as_performance).

% DUAL FORMULATION NOTE:
% The sacrifice_commandment kernel decomposes into three readings with distinct epsilon values: performance_only (suspension until execution; little present extraction, high deferral), study_as_performance (study as present fulfillment; the standing arrangement assessed as substantially extractive by those who deny the fulfillment claim), and this archive_maintenance reading (moderate extraction, uncertain present value, beneficiary is the future generation). They share the same referent but differ in what present activity is taken to accomplish, so they are linked rather than merged per the epsilon-invariance principle.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
