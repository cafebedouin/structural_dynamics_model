% ============================================================================
% CONSTRAINT STORY: abrahamic_covenant__ishmael_covenant_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_abrahamic_covenant__ishmael_covenant_reading, []).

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
 *   constraint_id: abrahamic_covenant__ishmael_covenant_reading
 *   human_readable: Islamic Ishmael Covenant Authority
 *   domain: religious studies / comparative theology / institutional authority
 *
 * SUMMARY:
 *   The Abrahamic covenant is one persisting commitment that different
 *   communities read in structurally incompatible ways. This story
 *   instantiates the Islamic reading: the Genesis promise to Abraham is read
 *   as inclusive rather than exclusive (a father of many nations, with
 *   Ishmael blessed and multiplied), the covenant line continues through
 *   Ishmael, Abraham's firstborn, and the prophetic succession culminates in
 *   Muhammad, the seal of the prophets. The reading grounds the ummah's
 *   self-understanding as restoration of Abraham's hanif monotheism and
 *   relocates the covenant's center of gravity from Canaan and Isaac toward
 *   Mecca and Ishmael. The constraint modeled is the authority arrangement
 *   that administers this reading, not the theological proposition in
 *   isolation: it coordinates a global community while concentrating
 *   interpretive authority and material support in scholarly institutions and
 *   lineage claimants, and it has legitimated the subordination of non-Muslim
 *   subjects. The claimed type and the metric values are authored
 *   independently; the engine computes classifications from the structural
 *   data.
 *
 * KEY AGENTS:
 *   - islamic_scholarly_authority: agenda setter and beneficiary (organized/constrained) - administers and profits from the reading
 *   - prophetic_lineage_descendants: beneficiary (moderate/constrained) - collect prestige without administering
 *   - ordinary_believers: primary payer (powerless/constrained) - bear obligations and restricted dissent
 *   - non_muslim_subjects: payer and excluded (powerless/constrained) - bear legal subordination
 *   - comparative_religion_scholars: analytical observer (analytical/analytical) - can describe but not adjudicate
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(abrahamic_covenant__ishmael_covenant_reading, 0.45).
domain_priors:suppression_score(abrahamic_covenant__ishmael_covenant_reading, 0.55).
domain_priors:theater_ratio(abrahamic_covenant__ishmael_covenant_reading, 0.35).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(abrahamic_covenant__ishmael_covenant_reading, extractiveness, 0.45).
narrative_ontology:constraint_metric(abrahamic_covenant__ishmael_covenant_reading, suppression_requirement, 0.55).
narrative_ontology:constraint_metric(abrahamic_covenant__ishmael_covenant_reading, theater_ratio, 0.35).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(abrahamic_covenant__ishmael_covenant_reading, accessibility_collapse, 0.5).
narrative_ontology:constraint_metric(abrahamic_covenant__ishmael_covenant_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(abrahamic_covenant__ishmael_covenant_reading, tangled_rope).
narrative_ontology:human_readable(abrahamic_covenant__ishmael_covenant_reading, "Islamic Ishmael Covenant Authority").
narrative_ontology:topic_domain(abrahamic_covenant__ishmael_covenant_reading, "religious studies / comparative theology / institutional authority").

domain_priors:requires_active_enforcement(abrahamic_covenant__ishmael_covenant_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(abrahamic_covenant__ishmael_covenant_reading, 'f33ad3e2-3823-419f-a332-19e70f076e50').
narrative_ontology:cs_kernel_codification('f33ad3e2-3823-419f-a332-19e70f076e50', fixed_text).
narrative_ontology:cs_authority_grounding('f33ad3e2-3823-419f-a332-19e70f076e50', lineage).
narrative_ontology:cs_interpretation_layer_present('f33ad3e2-3823-419f-a332-19e70f076e50').
narrative_ontology:cs_reading_relation('f33ad3e2-3823-419f-a332-19e70f076e50', abrahamic_covenant__isaac_covenant_reading, forecloses).
narrative_ontology:cs_reading_relation('f33ad3e2-3823-419f-a332-19e70f076e50', abrahamic_covenant__christian_supersessionist_reading, coexists_with).
narrative_ontology:cs_reading_relation('f33ad3e2-3823-419f-a332-19e70f076e50', abrahamic_covenant__land_promise_constraint, influences).
narrative_ontology:cs_axiom('f33ad3e2-3823-419f-a332-19e70f076e50', foundational, ishmaelic_covenant_continuity).
narrative_ontology:cs_axiom_status(ishmaelic_covenant_continuity, holdable).
narrative_ontology:cs_axiom_grounding('f33ad3e2-3823-419f-a332-19e70f076e50', ishmaelic_covenant_continuity, theological).
narrative_ontology:cs_axiom('f33ad3e2-3823-419f-a332-19e70f076e50', foundational, muhammad_seal_of_prophetic_succession).
narrative_ontology:cs_axiom_status(muhammad_seal_of_prophetic_succession, holdable).
narrative_ontology:cs_axiom_grounding('f33ad3e2-3823-419f-a332-19e70f076e50', muhammad_seal_of_prophetic_succession, theological).
narrative_ontology:cs_axiom('f33ad3e2-3823-419f-a332-19e70f076e50', secondary, covenant_inheritance_by_descent_alone).
narrative_ontology:cs_axiom_status(covenant_inheritance_by_descent_alone, overridden).
narrative_ontology:cs_axiom_grounding('f33ad3e2-3823-419f-a332-19e70f076e50', covenant_inheritance_by_descent_alone, conventional).
narrative_ontology:cs_reference_frame('f33ad3e2-3823-419f-a332-19e70f076e50', inclusive_primordial_covenant).
narrative_ontology:cs_drift_state('f33ad3e2-3823-419f-a332-19e70f076e50', contemporary_historical_critical_era, gap(axiom_overriding, substantial, false)).
narrative_ontology:cs_created_at('f33ad3e2-3823-419f-a332-19e70f076e50', '').
narrative_ontology:cs_kernel_id(abrahamic_covenant__ishmael_covenant_reading, abrahamic_covenant).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(abrahamic_covenant__ishmael_covenant_reading, islamic_scholarly_authority).
narrative_ontology:constraint_beneficiary(abrahamic_covenant__ishmael_covenant_reading, prophetic_lineage_descendants).
narrative_ontology:constraint_victim(abrahamic_covenant__ishmael_covenant_reading, ordinary_believers).
narrative_ontology:constraint_victim(abrahamic_covenant__ishmael_covenant_reading, non_muslim_subjects).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(abrahamic_covenant__ishmael_covenant_reading, ordinary_believers).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Exegetes the Genesis and Quranic Abraham narratives, adjudicates lineage and inheritance questions, and issues rulings on communal membership. It holds the interpretive monopoly over the covenant reading and draws institutional authority and material support (endowments, waqf, state religious budgets, donations) from its custodianship. Its position inside the credentialing system constrains exit: leaving the role means losing the standing through which it speaks.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__ishmael_covenant_reading, islamic_scholarly_authority, agenda_setter,
    organized, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(abrahamic_covenant__ishmael_covenant_reading, islamic_scholarly_authority, beneficiary).

% Inherits descent from the Prophet through Ishmael's line and with it social prestige, honorific standing, and in some polities stipends or privileged treatment in courts and marriage. The status is ascribed, not chosen: individuals neither set the terms of the covenant nor can easily shed the expectations attached to the lineage.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__ishmael_covenant_reading, prophetic_lineage_descendants, beneficiary,
    moderate, generational, constrained, regional).

% Live inside the covenant order: they pray toward Mecca, fast, give alms, and organize family and economic life by its law, receiving community, meaning, ritual orientation, and moral identity in return. They also carry its costs - obligatory transfers, legal restrictions, and no institutional channel for dissent - and leaving the community is socially costly and in some jurisdictions legally dangerous.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__ishmael_covenant_reading, ordinary_believers, payer,
    powerless, biographical, constrained, global).
narrative_ontology:stakeholder_secondary_role(abrahamic_covenant__ishmael_covenant_reading, ordinary_believers, beneficiary).

% Jewish and Christian communities living under Muslim-majority authority, historically subject to the dhimma arrangement of jizya, legal subordination, and restrictions on worship and office, which the covenant's supersession logic helped legitimate. Their own covenant readings are excluded from the authoritative conversation; exit runs through conversion, emigration, or endurance.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__ishmael_covenant_reading, non_muslim_subjects, payer,
    powerless, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(abrahamic_covenant__ishmael_covenant_reading, non_muslim_subjects, excluded).

% Study the Abrahamic traditions comparatively, dating texts, tracing the Quranic Abraham material against Jewish and Christian scriptural sources, and mapping how each community's reading allocates legitimacy and cost. They can describe the readings but cannot adjudicate them, and their accounts are themselves contested by the communities they study.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__ishmael_covenant_reading, comparative_religion_scholars, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(abrahamic_covenant__ishmael_covenant_reading, islamic_scholarly_authority).
narrative_ontology:fixing_cost_class(abrahamic_covenant__ishmael_covenant_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a shared Abrahamic ancestry and prophetic lineage that unifies a global community across ethnicity and polity, anchoring common ritual orientation (prayer toward Mecca, Hajj), a legal-moral framework, and a narrative of continuity with the older monotheisms.
% TRANSFER_FUNCTION: Moves legitimacy, deference, and material resources from ordinary believers and subject communities to the scholarly authority and lineage claimants that administer the covenant reading; it also moves sacred history itself, relocating the center of the Abrahamic narrative from the Canaan and Isaac axis to the Ishmael and Mecca axis.
% ABSENT_VOICES: The Isaac-exclusive and Christian-supersessionist communities would contest the inclusive reading on its own text (Genesis 17:19-21), and non-Abrahamic traditions would contest the covenant's universal claims. Non-Muslim subjects under the arrangement have the most direct objection but the least access to the interpretive conversation, and women are largely absent from the historical interpretive body that fixed the reading.
% DISAPPEARANCE_RATIONALE: If the Ishmael covenant claim vanished overnight, the ummah's self-understanding as the Abrahamic restoration, the ritual centrality of Mecca and the Hajj narrative, and the legal legitimation of Muslim authority over non-Muslims would all have to be reorganized; the Quranic Abraham material would lose its genealogical frame and Islamic identity would fall back on strictly post-610 revelation.
% FOUNDING_PROBLEM: In the seventh-century Hijaz, the emerging Muslim community needed an Abrahamic identity that grounded its monotheism in the older scriptural world while freeing it from dependence on Jewish and Christian recognition, and a prophetic lineage that authenticated Muhammad without requiring the older communities' consent.
% FOUNDING_PROBLEM_CORROBORATION: Islamic tradition attests the problem, but from the beneficiary seat. Independent corroboration comes from late antique historians, who document the Jewish and Christian communities of Arabia and the Quran's sustained engagement with their scriptural claims, and from the sibling readings' communities, who attest the dispute over Abraham's heirs while rejecting the Islamic resolution. No party outside the benefiting tradition attests that the lineage claim is true.
narrative_ontology:disappearance_verdict(abrahamic_covenant__ishmael_covenant_reading, world_rearranges).
narrative_ontology:founding_problem_status(abrahamic_covenant__ishmael_covenant_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(abrahamic_covenant__ishmael_covenant_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(abrahamic_covenant__ishmael_covenant_reading, 'none', 1).
narrative_ontology:epsilon_provenance(abrahamic_covenant__ishmael_covenant_reading, 0.45, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(abrahamic_covenant__ishmael_covenant_reading_tests).
:- end_tests(abrahamic_covenant__ishmael_covenant_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.45): the arrangement delivers real coordination - shared identity, law, ritual, community - while extracting obligatory transfers, deference, and legal submission from those it governs. Suppression is somewhat higher (0.55) because boundary maintenance against rival readings and internal dissent is enforced, not merely asserted: the Isaac and Christian readings are actively contested, apostasy is costly, and non-Muslim subjects lived under legal subordination. Theater is moderate-low (0.35): exegesis and ritual are functional for community reproduction, though a share of authority activity is custodial and reputational. Accessibility collapse (0.5) is middling because alternative Abrahamic readings remain available and live; resistance (0.45) reflects continual contestation from other Abrahamic communities, internal reform movements, and secular criticism. The measurement series runs on one shared grid from 610 to 2025 for all three tracked metrics, tracking imperial consolidation, collapse, revival, and the post-1924 reorganization; the trajectory oscillates with institutional consolidation and disruption rather than forming a clean cycle, and the final values equal the base properties.
 *
 * PERSPECTIVAL GAP:
 *   Seats should compute differently. The scholarly authority sits at organized power with constrained exit and collects the gains: from its position the arrangement is legitimate coordination that it maintains on behalf of the community. The lineage claimants collect prestige without administering anything: near the beneficiary end but with less structural weight. Ordinary believers and non-Muslim subjects sit at powerless with constrained exit: from their positions the same structure is a set of obligations, restrictions, and unaccountable authority. The reading is inclusion-expanding toward those it admits to the covenant and boundary-maintaining toward those outside it, so directionality is not uniform across seats; the engine derives this from declarations and exit options, not from roles.
 *
 * DIRECTIONALITY LOGIC:
 *   The base declarations drive d. Beneficiaries - islamic_scholarly_authority and prophetic_lineage_descendants - collect legitimacy, material support, or prestige, so they sit toward the beneficiary end (low d). Victims - ordinary_believers and non_muslim_subjects - bear transfers, legal subordination, and restricted dissent with constrained exit, so they sit toward the target end (high d). Constrained rather than mobile exit keeps the victims nearer the full-target end; the lineage claimants' constrained exit keeps them from being treated as pure beneficiaries, since their status is ascribed and inescapable. No overrides are declared because the structural derivation already distinguishes the seats.
 *
 * MANDATROPHY ANALYSIS:
 *   Two mislabelings are avoided. Reading the arrangement as pure extraction (snare) would ignore the genuine coordination: community, moral orientation, ritual, and law that participants would lose if it vanished - which is why the disappearance verdict is world_rearranges rather than world_unchanged. Reading it as pure coordination (rope) would ignore that authority and resources concentrate in seats that do not bear the costs, that the boundary is enforced, and that cost-bearing seats have no dissent channel. The tangled-rope claim holds both at once. Whether the mandate has outlived its founding function is not asserted: it is left as a contested R5 status, with the authority attesting a live problem and payers and outside observers attesting a solved one.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_construction,
    'Which reading of the abrahamic_covenant kernel is authoritative: exclusive transmission through Isaac, supersession in Christ, inclusive continuation through Ishmael, or the territorial-grant reading?',
    'No empirical evidence can settle it; resolution turns on which scriptural hermeneutic and theological commitment a party adopts. Comparative analysis can only map what each reading structurally changes.',
    'The classification of the covenant arrangement changes with the reading: beneficiary sets, victim sets, and epsilon all differ across the four readings of the same kernel.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(kernel_reading_construction, conceptual, 'This constraint is one reading (ishmael_covenant_reading) of the abrahamic_covenant kernel; sibling readings instantiate different constraints from the same commitment.').

omega_variable(
    genealogical_historicity,
    'Is the Ishmael-to-Muhammad genealogical linkage a historically attested descent or a late-tradition construction?',
    'Epigraphic, papyrological, and textual-historical evidence on pre-Islamic Arab genealogies and the dating of the Muhammad lineage traditions, compared with Jewish and Christian genealogical material.',
    'If constructed, the reading''s continuity claim rests on theological rather than historical authority and the lineage axiom''s grounding is weaker; if attested, the lineage claim carries historical weight.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(genealogical_historicity, empirical, 'Whether the Ishmael-Muhammad lineage is historical descent or retrospective construction.').

omega_variable(
    inclusion_extraction_ambiguity,
    'Does the inclusive reading reduce extraction for previously excluded groups, or does it widen the beneficiary set while preserving the same authority structure?',
    'Compare the material position of newly included claimants with that of ordinary believers and non-Muslim subjects under the same authority; test whether inclusion redistributes authority or only membership.',
    'If inclusion only widens membership while concentrating authority, the constraint is closer to a snare with a coordination cover story; if it redistributes authority, the tangled-rope coordination component is larger.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(inclusion_extraction_ambiguity, conceptual, 'Whether inclusion is redistribution or expansion of the same extraction.').

omega_variable(
    exit_cost_measurement,
    'How much of ordinary believers'' compliance is carried by external suppression (law, community sanction) versus internalized commitment?',
    'Observe participation in lower-cost exit environments (diaspora, secular jurisdictions) where legal and communal sanctions are weaker: persistence there indicates internalized rather than structural suppression.',
    'If internalized, effective suppression is higher than the structural measure suggests and the target directionality of the payer seat is underestimated.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(exit_cost_measurement, empirical, 'Structural versus internalized suppression for ordinary believers.').

omega_variable(
    authority_grounding_framing,
    'Is the covenant authority best framed as lineage (a chain of transmission from Abraham), extraction (institutions profiting from the claim), or distributed (each community producing its own authoritative reading)?',
    'Trace how adjudication actually operates: a credentialed chain points to lineage, institutional profit to extraction, and competing communities with no final arbiter to distributed.',
    'A distributed framing would remove the interpretation-layer declaration; an extraction framing would shift the commitment-system pattern toward a captured authority.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_framing, conceptual, 'Under-determination of the authority-grounding frame for the covenant reading.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(abrahamic_covenant__ishmael_covenant_reading, 610, 2025).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(abra_tr_t610, abrahamic_covenant__ishmael_covenant_reading, theater_ratio, 610, 0.1).
narrative_ontology:measurement(abra_tr_t700, abrahamic_covenant__ishmael_covenant_reading, theater_ratio, 700, 0.2).
narrative_ontology:measurement(abra_tr_t1000, abrahamic_covenant__ishmael_covenant_reading, theater_ratio, 1000, 0.3).
narrative_ontology:measurement(abra_tr_t1258, abrahamic_covenant__ishmael_covenant_reading, theater_ratio, 1258, 0.35).
narrative_ontology:measurement(abra_tr_t1453, abrahamic_covenant__ishmael_covenant_reading, theater_ratio, 1453, 0.35).
narrative_ontology:measurement(abra_tr_t1800, abrahamic_covenant__ishmael_covenant_reading, theater_ratio, 1800, 0.4).
narrative_ontology:measurement(abra_tr_t1924, abrahamic_covenant__ishmael_covenant_reading, theater_ratio, 1924, 0.45).
narrative_ontology:measurement(abra_tr_t2025, abrahamic_covenant__ishmael_covenant_reading, theater_ratio, 2025, 0.35).

% Extraction over time
narrative_ontology:measurement(abra_be_t610, abrahamic_covenant__ishmael_covenant_reading, base_extractiveness, 610, 0.15).
narrative_ontology:measurement(abra_be_t700, abrahamic_covenant__ishmael_covenant_reading, base_extractiveness, 700, 0.35).
narrative_ontology:measurement(abra_be_t1000, abrahamic_covenant__ishmael_covenant_reading, base_extractiveness, 1000, 0.5).
narrative_ontology:measurement(abra_be_t1258, abrahamic_covenant__ishmael_covenant_reading, base_extractiveness, 1258, 0.45).
narrative_ontology:measurement(abra_be_t1453, abrahamic_covenant__ishmael_covenant_reading, base_extractiveness, 1453, 0.55).
narrative_ontology:measurement(abra_be_t1800, abrahamic_covenant__ishmael_covenant_reading, base_extractiveness, 1800, 0.5).
narrative_ontology:measurement(abra_be_t1924, abrahamic_covenant__ishmael_covenant_reading, base_extractiveness, 1924, 0.35).
narrative_ontology:measurement(abra_be_t2025, abrahamic_covenant__ishmael_covenant_reading, base_extractiveness, 2025, 0.45).

% Suppression requirement over time
narrative_ontology:measurement(abra_su_t610, abrahamic_covenant__ishmael_covenant_reading, suppression_requirement, 610, 0.15).
narrative_ontology:measurement(abra_su_t700, abrahamic_covenant__ishmael_covenant_reading, suppression_requirement, 700, 0.45).
narrative_ontology:measurement(abra_su_t1000, abrahamic_covenant__ishmael_covenant_reading, suppression_requirement, 1000, 0.55).
narrative_ontology:measurement(abra_su_t1258, abrahamic_covenant__ishmael_covenant_reading, suppression_requirement, 1258, 0.45).
narrative_ontology:measurement(abra_su_t1453, abrahamic_covenant__ishmael_covenant_reading, suppression_requirement, 1453, 0.6).
narrative_ontology:measurement(abra_su_t1800, abrahamic_covenant__ishmael_covenant_reading, suppression_requirement, 1800, 0.55).
narrative_ontology:measurement(abra_su_t1924, abrahamic_covenant__ishmael_covenant_reading, suppression_requirement, 1924, 0.4).
narrative_ontology:measurement(abra_su_t2025, abrahamic_covenant__ishmael_covenant_reading, suppression_requirement, 2025, 0.55).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(abrahamic_covenant__ishmael_covenant_reading, identity_coordination).
narrative_ontology:affects_constraint(abrahamic_covenant__ishmael_covenant_reading, isaac_covenant_reading).
narrative_ontology:affects_constraint(abrahamic_covenant__ishmael_covenant_reading, christian_supersessionist_reading).
narrative_ontology:affects_constraint(abrahamic_covenant__ishmael_covenant_reading, land_promise_constraint).

% DUAL FORMULATION NOTE:
% The Abrahamic covenant kernel is one commitment with structurally distinct readings. This Ishmael reading assigns the covenant's continuation to Ishmael's line and its culmination to Muhammad, expanding the beneficiary set to the Islamic community; the Isaac reading restricts transmission to Isaac and excludes Ishmael, raising exclusivity and concentrating authority in Israelite lineage institutions; the Christian supersessionist reading relocates fulfillment to Christ and the church, dissolving the lineage criterion into faith; the land-promise reading foregrounds the territorial grant and maps onto the Israeli-Palestinian conflict. Each reading has a different epsilon because each assigns different beneficiaries, victims, and extraction structures over the same referent.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
