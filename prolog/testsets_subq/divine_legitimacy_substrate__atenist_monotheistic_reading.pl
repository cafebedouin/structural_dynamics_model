% ============================================================================
% CONSTRAINT STORY: divine_legitimacy_substrate__atenist_monotheistic_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_divine_legitimacy_substrate__atenist_monotheistic_reading, []).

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
 *   constraint_id: divine_legitimacy_substrate__atenist_monotheistic_reading
 *   human_readable: Pharaonic Revelation of Aten as Exclusive Deity
 *   domain: religious/political/economic
 *
 * SUMMARY:
 *   The Atenist reading holds that divine legitimacy flows only through the
 *   Aten, the visible sun disk, and only through the pharaoh who alone knows
 *   its plans. Under Akhenaten (Amenhotep IV, roughly 1353-1336 BCE) the
 *   reading became state policy: Amun temples were closed and their estates
 *   absorbed, other gods' names were erased from monuments, the court moved
 *   to a purpose-built capital at Akhetaten, and the king acted as sole high
 *   priest of a cult that forbade divine images. It is one reading of the
 *   kernel divine_legitimacy_substrate - the same question (who legitimately
 *   mediates the divine in Egypt) answered with the pharaoh as sole
 *   interpreter rather than with the temple colleges or with household
 *   practice. Structurally it is a hybrid: it genuinely reorganized the
 *   ritual economy under one account, and it moved estates, labor and
 *   interpretive authority through that same structure, requiring active
 *   enforcement that reversed within a generation of the founder's death.
 *
 * KEY AGENTS:
 *   - pharaoh_aten_sole_interpreter: Agenda-setter and beneficiary (powerful/constrained) - sole mediator of the Aten, high priest, director of temple confiscation and name erasure
 *   - amarna_court_and_aten_priesthood: Beneficiary (organized/mobile) - receives offices, estates and status from the reorganized cult economy
 *   - amun_temple_clergy: Payer (powerful/constrained) - dispossessed of estates, offerings and offices, restored after the reversal
 *   - theban_festival_households: Payer (moderate/constrained) - loses festival income and public access to the gods
 *   - conscripted_temple_laborers: Payer (powerless/trapped) - quarry and construction workforce for the new capital
 *   - household_ritual_practitioners: Payer and excluded (powerless/trapped) - private shrines and amulets suppressed, practices persist covertly
 *   - levantine_vassal_courts: Excluded (moderate/constrained) - tribute and troops flow out, protection does not flow back
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(divine_legitimacy_substrate__atenist_monotheistic_reading, 0.72).
domain_priors:suppression_score(divine_legitimacy_substrate__atenist_monotheistic_reading, 0.84).
domain_priors:theater_ratio(divine_legitimacy_substrate__atenist_monotheistic_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(divine_legitimacy_substrate__atenist_monotheistic_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(divine_legitimacy_substrate__atenist_monotheistic_reading, suppression_requirement, 0.84).
narrative_ontology:constraint_metric(divine_legitimacy_substrate__atenist_monotheistic_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(divine_legitimacy_substrate__atenist_monotheistic_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(divine_legitimacy_substrate__atenist_monotheistic_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(divine_legitimacy_substrate__atenist_monotheistic_reading, tangled_rope).
narrative_ontology:human_readable(divine_legitimacy_substrate__atenist_monotheistic_reading, "Pharaonic Revelation of Aten as Exclusive Deity").
narrative_ontology:topic_domain(divine_legitimacy_substrate__atenist_monotheistic_reading, "religious/political/economic").

domain_priors:requires_active_enforcement(divine_legitimacy_substrate__atenist_monotheistic_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(divine_legitimacy_substrate__atenist_monotheistic_reading, 'bed6aee4-e91c-464e-b76c-cda91c46a1e1').
narrative_ontology:cs_kernel_codification('bed6aee4-e91c-464e-b76c-cda91c46a1e1', formalized).
narrative_ontology:cs_authority_grounding('bed6aee4-e91c-464e-b76c-cda91c46a1e1', extraction).
narrative_ontology:cs_reading_relation('bed6aee4-e91c-464e-b76c-cda91c46a1e1', divine_legitimacy_substrate__amun_polytheistic_reading, forecloses).
narrative_ontology:cs_reading_relation('bed6aee4-e91c-464e-b76c-cda91c46a1e1', divine_legitimacy_substrate__folk_syncretistic_reading, influences).
narrative_ontology:cs_axiom('bed6aee4-e91c-464e-b76c-cda91c46a1e1', foundational, aten_exclusive_deity_no_other_gods).
narrative_ontology:cs_axiom_status(aten_exclusive_deity_no_other_gods, holdable).
narrative_ontology:cs_axiom_grounding('bed6aee4-e91c-464e-b76c-cda91c46a1e1', aten_exclusive_deity_no_other_gods, theological).
narrative_ontology:cs_axiom('bed6aee4-e91c-464e-b76c-cda91c46a1e1', foundational, pharaoh_sole_revealed_interpreter).
narrative_ontology:cs_axiom_status(pharaoh_sole_revealed_interpreter, holdable).
narrative_ontology:cs_axiom_grounding('bed6aee4-e91c-464e-b76c-cda91c46a1e1', pharaoh_sole_revealed_interpreter, theological).
narrative_ontology:cs_axiom('bed6aee4-e91c-464e-b76c-cda91c46a1e1', secondary, cult_mediation_monopolized_by_crown).
narrative_ontology:cs_axiom_status(cult_mediation_monopolized_by_crown, holdable).
narrative_ontology:cs_axiom_grounding('bed6aee4-e91c-464e-b76c-cda91c46a1e1', cult_mediation_monopolized_by_crown, conventional).
narrative_ontology:cs_axiom('bed6aee4-e91c-464e-b76c-cda91c46a1e1', secondary, aten_assimilated_to_re_horakhty).
narrative_ontology:cs_axiom_status(aten_assimilated_to_re_horakhty, overridden).
narrative_ontology:cs_axiom_grounding('bed6aee4-e91c-464e-b76c-cda91c46a1e1', aten_assimilated_to_re_horakhty, theological).
narrative_ontology:cs_reference_frame('bed6aee4-e91c-464e-b76c-cda91c46a1e1', pharaonic_sole_revelation).
narrative_ontology:cs_drift_state('bed6aee4-e91c-464e-b76c-cda91c46a1e1', post_amarna_restoration, gap(repudiation_pressure, severe, true)).
narrative_ontology:cs_created_at('bed6aee4-e91c-464e-b76c-cda91c46a1e1', '').
narrative_ontology:cs_kernel_id(divine_legitimacy_substrate__atenist_monotheistic_reading, divine_legitimacy_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__atenist_monotheistic_reading, pharaoh_aten_sole_interpreter).
narrative_ontology:constraint_beneficiary(divine_legitimacy_substrate__atenist_monotheistic_reading, amarna_court_and_aten_priesthood).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__atenist_monotheistic_reading, amun_temple_clergy).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__atenist_monotheistic_reading, theban_festival_households).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__atenist_monotheistic_reading, conscripted_temple_laborers).
narrative_ontology:constraint_victim(divine_legitimacy_substrate__atenist_monotheistic_reading, household_ritual_practitioners).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Declares himself the only one who knows the Aten's plans and serves as sole high priest of a cult that forbids divine images. Sets doctrine, orders the erasure of other gods' names from monuments, redirects temple estates to the Aten, and relocates the court to a purpose-built capital. He can rewrite any rule but cannot abandon the claim without repudiating the revelation that grounds his own kingship, which is why reversal came from a successor rather than from him.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__atenist_monotheistic_reading, pharaoh_aten_sole_interpreter, agenda_setter,
    powerful, biographical, constrained, national).

% Courtiers, generals, scribes and Aten temple staff who receive offices, estates and status from the reorganized cult economy, and whose careers depend on the new capital's continued operation. They can shift allegiance when the court changes hands, and many do so quickly after the founder's death, keeping their positions under the restored Amun establishment.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__atenist_monotheistic_reading, amarna_court_and_aten_priesthood, beneficiary,
    organized, generational, mobile, national).

% Priests and administrators of the Amun temples at Thebes and elsewhere, whose lands, offerings, workshops and offices are transferred to the Aten temples and the crown. Their alternatives are compliance, retirement to provincial posts, or concealment of the cult; open opposition is not survivable while the regime stands. They recover everything within a generation of Akhenaten's death.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__atenist_monotheistic_reading, amun_temple_clergy, payer,
    powerful, generational, constrained, national).

% Urban households whose food, employment and religious life hang on the public festival cycle and on the redistribution of temple offerings. When the festivals are suspended and the temple economy is redirected, they lose both income and access to the gods, and they have no channel to contest it. They cannot leave the region or the ritual order they live inside.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__atenist_monotheistic_reading, theban_festival_households, payer,
    moderate, biographical, constrained, regional).

% Quarry gangs, stone carriers, craftsmen and construction crews pulled into building the new capital's temples and boundary markers, including the workmen housed at Akhetaten. They bear the physical cost of the program and have no voice in its doctrine; their rations, housing and tools come from the same administration that assigns their labor.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__atenist_monotheistic_reading, conscripted_temple_laborers, payer,
    powerless, biographical, trapped, regional).

% Families performing ancestral offerings and keeping amulets, birth shrines and images of protective deities in their homes. Official doctrine treats this practice as false, and its objects are subject to confiscation, but it has nowhere to go and no representative to speak for it; it persists in private deposits and reappears intact after the restoration.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__atenist_monotheistic_reading, household_ritual_practitioners, payer,
    powerless, biographical, trapped, local).
narrative_ontology:stakeholder_secondary_role(divine_legitimacy_substrate__atenist_monotheistic_reading, household_ritual_practitioners, excluded).

% Client rulers of the Egyptian empire who send tribute, troops and requests for help. Their letters arrive at a court absorbed in temple construction and doctrinal reform, and the protection they expect flows back weakly or not at all. They are not party to the theological dispute, though their tribute and their security are drawn into it.
narrative_ontology:constraint_stakeholder(divine_legitimacy_substrate__atenist_monotheistic_reading, levantine_vassal_courts, excluded,
    moderate, biographical, constrained, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(divine_legitimacy_substrate__atenist_monotheistic_reading, pharaoh_aten_sole_interpreter).
narrative_ontology:fixing_cost_class(divine_legitimacy_substrate__atenist_monotheistic_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Unifies the ritual economy of the Egyptian state under one divine source and one human interpreter: one calendar, one offering stream, one temple administration, and one cosmological account in which the sun's visible circuit orders day, season, flood and life. It removes the competing claims of multiple cults on the same land, revenue and festival days, and it removes the intermediate clergy that adjudicates between king and god.
% TRANSFER_FUNCTION: Moves land, gold, offerings, personnel and festival income from the Amun and other temple estates into the Aten temples and the crown; moves labor out of provincial and temple pools into the construction of Akhetaten; and moves interpretive authority from the priestly colleges into the person of the king.
% ABSENT_VOICES: Household practitioners and the festival-dependent urban population had no seat in the doctrinal conversation; their traces survive only in private amulets and later restoration inscriptions. The Amun clergy were removed rather than argued with. Levantine vassals wrote and were not answered. The dead, whose offering cults required the traditional gods, cannot speak at all.
% DISAPPEARANCE_RATIONALE: Within a generation of Akhenaten's death the capital at Akhetaten was abandoned, the Aten temples were dismantled for stone, the estates were re-endowed to Amun, the festival calendar was restored, and the king's name was chiselled from monuments. The rearrangement was material and institutional, not only doctrinal: estates, calendar, administrative personnel and capital all moved, which is why the restoration stela describes ruined temples and lapsed offerings.
% FOUNDING_PROBLEM: The Amun temple estate had accumulated land, gold, personnel and festival revenue comparable to the crown's own and held the interpretive authority that could legitimate or delegitimate a king; multiple cults competed for the same calendar and offerings; and the polytheistic ritual order dispersed sovereignty among many divine patrons.
% FOUNDING_PROBLEM_CORROBORATION: Akhenaten's own boundary stelae and Aten endowments attest the problem from inside the benefiting seat, and the iconography treats other gods as enemies rather than nullities. Outside the benefiting parties: Tutankhamun's restoration stela describes temples fallen into ruin and offerings lapsed; the post-Amarna re-endowment records show substantial transfers back; and the later ascendancy of the Amun high priests at Thebes (Herihor and his successors) corroborates that priestly power rivaling the crown was a real structural problem, not a theological pretext. Modern scholarship is divided over whether priestly rivalry or Akhenaten's religious conviction was the cause, hence contested.
narrative_ontology:disappearance_verdict(divine_legitimacy_substrate__atenist_monotheistic_reading, world_rearranges).
narrative_ontology:founding_problem_status(divine_legitimacy_substrate__atenist_monotheistic_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(divine_legitimacy_substrate__atenist_monotheistic_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(divine_legitimacy_substrate__atenist_monotheistic_reading, 'none', 1).
narrative_ontology:epsilon_provenance(divine_legitimacy_substrate__atenist_monotheistic_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(divine_legitimacy_substrate__atenist_monotheistic_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(divine_legitimacy_substrate__atenist_monotheistic_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(divine_legitimacy_substrate__atenist_monotheistic_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.72) is high because the doctrine's operation consisted of transferring temple estates to the Aten and the crown; suppression (0.84) is higher still because persistence depended on physical erasure of alternatives rather than on consent; resistance (0.58) is moderate-high because the Amun establishment, the festival economy and household practice never converted and the arrangement was reversed within a generation; accessibility_collapse (0.60) is moderate because visible alternatives were destroyed while interior ones survived in households; theater_ratio (0.40) is moderate because daily Aten ritual and the open-court temple architecture were genuine functions while an increasing share of royal display and erasure activity was not. Interval units are years from Akhenaten's year 1 (0 is about 1353 BCE; 17 his death; about 20 the restoration under Tutankhamun; 27-30 the erasure campaigns under Horemheb). base_properties report the constraint at its operational peak (roughly years 10-15); the measurement series span the full lifecycle, rise then collapse, so the final points describe residue rather than the constraint's character. The boltzmann type is identity_coordination because the cult defines legitimate membership in the divine order - but that framing is not allowed to excuse the extraction: the identity function and the estate transfer are the same operation, which is exactly what a tangled profile records.
 *
 * PERSPECTIVAL GAP:
 *   From the pharaoh's seat the arrangement is the discovery of the single source of life and the correction of a corrupt temple economy. From the Amun clergy's seat it is confiscation dressed as revelation. From household practice it is an assault on the ancestors' cult that brings no visible benefit. From the Amarna court it is a career ladder. From the Levantine vassal courts it is an inattention that costs them cities. The engine computes these per-seat divergences from the declared structural data: the same constraint subsidizes one seat and draws from another, and the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the pharaoh, who is sole interpreter, high priest, and the household that receives the Aten estates; and the Amarna court and Aten priesthood, which receives offices, estates and status. Victims: the Amun temple clergy (dispossessed), the Theban festival households (they lived on the redistribution of offerings the festivals carried), conscripted temple laborers (trapped in the construction program), and household ritual practitioners (suppressed private shrines). The pharaoh is agenda-setter and beneficiary at once, but constrained: the office can reverse doctrine only by repudiating the revelation that grounds it, which is why the reversal required a dynastic transition. The Levantine vassal courts are neither beneficiary nor victim of the doctrine as such - they are excluded from a conversation whose costs they carry.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification matters because the easy readings are both wrong. Reading Atenism as pure extraction would lose the real coordination content: a single calendar, a single offering stream, and a genuinely systematic cosmological account produced by a court that solved a real problem of competing cult claims. Reading it as pure coordination would lose the confiscation, the conscription and the erasure. The authored profile keeps both visible: high extractiveness alongside a coordination function that is real rather than feigned, and suppression that tracks enforcement rather than consent. The mandate's death is documented from outside the benefiting seat - Tutankhamun's restoration stela describes ruined temples and lapsed offerings, and the estates were re-endowed to Amun - while the structural residue persisted briefly as empty Aten temples and reused blocks before erasure. That residue is the inert tail of the arrangement, not a second constraint.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_disagreement_locus,
    'This is one reading (atenist_monotheistic_reading) of the kernel divine_legitimacy_substrate: where exactly do the sibling readings disagree with it structurally?',
    'Compare the three readings'' authority seats and deity sets: if they differ only in the number of deities while all locate legitimacy in some mediating institution, they share beneficiary structure; if they locate interpretive authority in different seats (pharaoh, temple college, household), their beneficiary and victim sets diverge.',
    'Determines whether the readings are variants of one constraint or three constraints with different directionality profiles, and whether the declared foreclosure toward the Amun reading is doctrinal only or also structural.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_disagreement_locus, conceptual, 'Locus of disagreement between kernel readings').

omega_variable(
    coordination_or_cover,
    'Is the Atenist cult a genuine coordination of the state ritual economy (one calendar, one offering stream, one cosmological account), or a legitimation story laid over a revenue transfer from the temples to the crown?',
    'Compare what the Aten temples actually produced and distributed against what they received; check whether the ritual economy became cheaper or more effective to run after the transfer, and whether any non-elite population gained access it lacked before.',
    'If genuine coordination dominates, the constraint is a hybrid coordination-extraction structure; if the coordination story is cover, it is pure extraction with a theological veneer. The measured metrics are compatible with both, which is why the authored claim and the engine''s computation may diverge.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_or_cover, conceptual, 'Whether Atenism coordinates or merely legitimates the transfer').

omega_variable(
    monotheism_category,
    'Is Atenism monotheism, henotheism, or a court cosmotheism that denies not the existence of other gods but their relevance?',
    'Philological analysis of the Aten names, the Great Hymn and erasure practice: whether other gods are denied existence, denied power, or demonized; comparison with contemporaneous Levantine and Mesopotamian solar universalism.',
    'Affects the suppression metric: a doctrine that denies relevance requires less coercion than one that denies existence, and it changes whether the constraint''s coordination function is universalist or strictly court-bound.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(monotheism_category, conceptual, 'The contested doctrinal classification of Atenism').

omega_variable(
    popular_reception_evidence,
    'Did any non-elite population adopt Atenist practice, or was it a purely coercive court cult?',
    'Archaeology of private contexts: amulets and household shrines at Akhetaten and in provincial cemeteries; the ratio of Atenist to traditional objects in non-elite deposits; the speed and completeness of the post-Amarna reversion.',
    'If adoption was real, the suppression metric partly measures internalized compliance and the resistance metric is overstated; if not, the seventeen-year life and rapid reversal are explained by a coercion-only equilibrium.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(popular_reception_evidence, empirical, 'Whether Atenism was adopted or only endured').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(divine_legitimacy_substrate__atenist_monotheistic_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(divi_tr_t0, divine_legitimacy_substrate__atenist_monotheistic_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(divi_tr_t5, divine_legitimacy_substrate__atenist_monotheistic_reading, theater_ratio, 5, 0.24).
narrative_ontology:measurement(divi_tr_t10, divine_legitimacy_substrate__atenist_monotheistic_reading, theater_ratio, 10, 0.31).
narrative_ontology:measurement(divi_tr_t15, divine_legitimacy_substrate__atenist_monotheistic_reading, theater_ratio, 15, 0.4).
narrative_ontology:measurement(divi_tr_t20, divine_legitimacy_substrate__atenist_monotheistic_reading, theater_ratio, 20, 0.55).
narrative_ontology:measurement(divi_tr_t25, divine_legitimacy_substrate__atenist_monotheistic_reading, theater_ratio, 25, 0.68).
narrative_ontology:measurement(divi_tr_t30, divine_legitimacy_substrate__atenist_monotheistic_reading, theater_ratio, 30, 0.8).

% Extraction over time
narrative_ontology:measurement(divi_be_t0, divine_legitimacy_substrate__atenist_monotheistic_reading, base_extractiveness, 0, 0.42).
narrative_ontology:measurement(divi_be_t5, divine_legitimacy_substrate__atenist_monotheistic_reading, base_extractiveness, 5, 0.55).
narrative_ontology:measurement(divi_be_t10, divine_legitimacy_substrate__atenist_monotheistic_reading, base_extractiveness, 10, 0.66).
narrative_ontology:measurement(divi_be_t15, divine_legitimacy_substrate__atenist_monotheistic_reading, base_extractiveness, 15, 0.72).
narrative_ontology:measurement(divi_be_t20, divine_legitimacy_substrate__atenist_monotheistic_reading, base_extractiveness, 20, 0.6).
narrative_ontology:measurement(divi_be_t25, divine_legitimacy_substrate__atenist_monotheistic_reading, base_extractiveness, 25, 0.42).
narrative_ontology:measurement(divi_be_t30, divine_legitimacy_substrate__atenist_monotheistic_reading, base_extractiveness, 30, 0.28).

% Suppression requirement over time
narrative_ontology:measurement(divi_su_t0, divine_legitimacy_substrate__atenist_monotheistic_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(divi_su_t5, divine_legitimacy_substrate__atenist_monotheistic_reading, suppression_requirement, 5, 0.62).
narrative_ontology:measurement(divi_su_t10, divine_legitimacy_substrate__atenist_monotheistic_reading, suppression_requirement, 10, 0.78).
narrative_ontology:measurement(divi_su_t15, divine_legitimacy_substrate__atenist_monotheistic_reading, suppression_requirement, 15, 0.84).
narrative_ontology:measurement(divi_su_t20, divine_legitimacy_substrate__atenist_monotheistic_reading, suppression_requirement, 20, 0.55).
narrative_ontology:measurement(divi_su_t25, divine_legitimacy_substrate__atenist_monotheistic_reading, suppression_requirement, 25, 0.3).
narrative_ontology:measurement(divi_su_t30, divine_legitimacy_substrate__atenist_monotheistic_reading, suppression_requirement, 30, 0.14).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(divine_legitimacy_substrate__atenist_monotheistic_reading, identity_coordination).
narrative_ontology:affects_constraint(divine_legitimacy_substrate__atenist_monotheistic_reading, amun_polytheistic_reading).
narrative_ontology:affects_constraint(divine_legitimacy_substrate__atenist_monotheistic_reading, folk_syncretistic_reading).

% DUAL FORMULATION NOTE:
% This story is one member of the divine_legitimacy_substrate constraint family (kernel readings). The Atenist reading, the Amun polytheistic reading and the folk syncretistic reading share a referent but differ in the seat of interpretive authority and in beneficiary/victim structure, so they are separate constraints with separate epsilon values rather than one constraint with a measurement parameter. The Atenist episode structurally influenced both siblings: the Amun restoration returned with stronger temple claims, and household practice absorbed the Atenist experience without adopting it.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
