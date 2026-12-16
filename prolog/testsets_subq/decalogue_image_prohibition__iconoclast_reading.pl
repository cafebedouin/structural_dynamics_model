% ============================================================================
% CONSTRAINT STORY: decalogue_image_prohibition__iconoclast_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_decalogue_image_prohibition__iconoclast_reading, []).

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
    narrative_ontology:measurement_basis/2,
    narrative_ontology:coordination_type/2,
    constraint_indexing:constraint_classification/3,
    narrative_ontology:constraint_stakeholder/7,
    narrative_ontology:stakeholder_secondary_role/3,
    narrative_ontology:disappearance_verdict/2,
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
 *   constraint_id: decalogue_image_prohibition__iconoclast_reading
 *   human_readable: Absolute Prohibition of Cultic Images (Iconoclast Reading of the Second Commandment)
 *   domain: theology/religious_authority/visual_culture
 *
 * SUMMARY:
 *   This constraint is the iconoclast reading of the second commandment: the
 *   Decalogue's prohibition covers all religious imagery, so any material
 *   representation used in worship is both a violation of the commandment and
 *   idolatry. The reading governed the Byzantine church and state in two
 *   enforcement waves (726-787 and 815-843), producing icon destruction,
 *   monastic closure and confiscation, punishment of image-makers and
 *   image-venerators, and the deposition of patriarchs; it was condemned at
 *   the Second Council of Nicaea (787) and definitively repudiated in 843. It
 *   remains the practice of aniconic communities (Jewish, Islamic, Reformed
 *   Christian), while the iconodule reading became the norm of Orthodox and
 *   Catholic worship. The story models the enforced prohibition regime over
 *   726-843 and does not adjudicate the theological truth of either reading.
 *   The arrangement under contest is the enforced prohibition, not the
 *   aniconic ideal it endorses; the metric measures the burden on those it
 *   governs, and the reading's own view that this burden is discipline rather
 *   than extraction is recorded, not adopted.
 *
 * KEY AGENTS:
 *   - imperial_authority: primary beneficiary and agenda-setter (institutional/arbitrage) - promulgates and enforces the prohibition, gains control of worship, appointments, and monastic property
 *   - iconoclast_ecclesiastical_hierarchy: beneficiary (organized/mobile) - staffs the sees emptied by deposition and depends on the policy's continuation
 *   - constantinople_patriarchate: dual-positioned seat (institutional/constrained) - administers the church while being deposed when it resists
 *   - monastic_communities: primary target (organized/identity-locked) - centers of image veneration and the main organized resistance
 *   - icon_painters: target (powerless/constrained) - craft criminalized, no political standing
 *   - icon_venerating_laity: target (powerless/constrained) - devotional life disrupted, no institutional voice
 *   - iconodule_theologians: excluded voice (moderate/constrained) - produce the counter-arguments, are imprisoned or outside the empire
 *   - papal_see: outside-jurisdiction seat (institutional/mobile) - rejects the policy but is not party to the imperial councils
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(decalogue_image_prohibition__iconoclast_reading, 0.64).
domain_priors:suppression_score(decalogue_image_prohibition__iconoclast_reading, 0.74).
domain_priors:theater_ratio(decalogue_image_prohibition__iconoclast_reading, 0.38).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconoclast_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconoclast_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconoclast_reading, theater_ratio, 0.38).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconoclast_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(decalogue_image_prohibition__iconoclast_reading, resistance, 0.7).

% --- Constraint claim ---
narrative_ontology:constraint_claim(decalogue_image_prohibition__iconoclast_reading, tangled_rope).
narrative_ontology:human_readable(decalogue_image_prohibition__iconoclast_reading, "Absolute Prohibition of Cultic Images (Iconoclast Reading of the Second Commandment)").
narrative_ontology:topic_domain(decalogue_image_prohibition__iconoclast_reading, "theology/religious_authority/visual_culture").

domain_priors:requires_active_enforcement(decalogue_image_prohibition__iconoclast_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(decalogue_image_prohibition__iconoclast_reading, '8ad2471d-1775-4b0c-9d65-8f7cbd7de685').
narrative_ontology:cs_kernel_codification('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', fixed_text).
narrative_ontology:cs_authority_grounding('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', lineage).
narrative_ontology:cs_interpretation_layer_present('8ad2471d-1775-4b0c-9d65-8f7cbd7de685').
narrative_ontology:cs_reading_relation('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', decalogue_image_prohibition__iconodule_reading, forecloses).
narrative_ontology:cs_reading_relation('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', decalogue_image_prohibition__moderate_iconoclast_reading, coexists_with).
narrative_ontology:cs_axiom('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', foundational, material_mediation_of_the_holy_is_idolatrous).
narrative_ontology:cs_axiom_status(material_mediation_of_the_holy_is_idolatrous, holdable).
narrative_ontology:cs_axiom_grounding('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', material_mediation_of_the_holy_is_idolatrous, theological).
narrative_ontology:cs_axiom('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', secondary, depiction_of_christ_divides_or_confuses_natures).
narrative_ontology:cs_axiom_status(depiction_of_christ_divides_or_confuses_natures, holdable).
narrative_ontology:cs_axiom_grounding('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', depiction_of_christ_divides_or_confuses_natures, theological).
narrative_ontology:cs_reference_frame('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', strict_aniconic_prohibition).
narrative_ontology:cs_drift_state('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', contemporary, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('8ad2471d-1775-4b0c-9d65-8f7cbd7de685', '').
narrative_ontology:cs_kernel_id(decalogue_image_prohibition__iconoclast_reading, decalogue_image_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(decalogue_image_prohibition__iconoclast_reading, imperial_authority).
narrative_ontology:constraint_beneficiary(decalogue_image_prohibition__iconoclast_reading, iconoclast_ecclesiastical_hierarchy).
narrative_ontology:constraint_victim(decalogue_image_prohibition__iconoclast_reading, monastic_communities).
narrative_ontology:constraint_victim(decalogue_image_prohibition__iconoclast_reading, icon_painters).
narrative_ontology:constraint_victim(decalogue_image_prohibition__iconoclast_reading, icon_venerating_laity).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(decalogue_image_prohibition__iconoclast_reading, constantinople_patriarchate).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Emperor and court at Constantinople. Issues the edicts against images, convokes the council of 754, appoints and deposes patriarchs, orders icons removed and destroyed, and closes or reassigns monasteries whose property then falls under state control. It presents the policy as obedience to the commandment and the restoration of pure worship. Its own position is not constrained by the policy: it can and does reverse it (787 and 843). It holds the political and material gains of controlling the church's form, offices, and wealth.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconoclast_reading, imperial_authority, agenda_setter,
    institutional, generational, arbitrage, continental).
narrative_ontology:stakeholder_secondary_role(decalogue_image_prohibition__iconoclast_reading, imperial_authority, beneficiary).

% Bishops and clergy appointed under the imperial policy, occupying sees left by those deposed for image veneration. Their standing and revenues depend on the prohibition staying in force; when the imperial line changed they were deposed in turn (787) and restored when iconoclasm returned (815). Conformity to whichever policy prevails preserves their office, so their exit is comparatively open.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconoclast_reading, iconoclast_ecclesiastical_hierarchy, beneficiary,
    organized, biographical, mobile, regional).
narrative_ontology:stakeholder_secondary_role(decalogue_image_prohibition__iconoclast_reading, iconoclast_ecclesiastical_hierarchy, agenda_setter).

% The see of Constantinople, nominally the highest ecclesiastical office in the empire, held at imperial pleasure. Germanus I resisted the edicts and was deposed in 730; Anastasius complied; Nikephoros resisted and was deposed in 815. The office administers the liturgy and church affairs while bearing the cost of either course: resistance loses the office, compliance loses the allegiance of the monastic party. Its authority comes from the imperial city itself, which limits its room to maneuver.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconoclast_reading, constantinople_patriarchate, agenda_setter,
    institutional, biographical, constrained, regional).
narrative_ontology:stakeholder_secondary_role(decalogue_image_prohibition__iconoclast_reading, constantinople_patriarchate, payer).

% Communities of monks and nuns who venerate icons, produce them, and organize the devotional life around them. Under iconoclast emperors they face closure, confiscation, forced recantation, flogging, exile, and imprisonment (Theodore the Studite, Stephen the Younger). Recantation would dissolve the vocation that constitutes them, and flight is available only where the emperor's reach ends (Italy, Palestine, Sinai), so many have no acceptable way out.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconoclast_reading, monastic_communities, payer,
    organized, generational, identity_locked, regional).

% Craftsmen and monk-artists who make icons. Their craft is criminalized at the center of the empire; they can paint in hiding, work on manuscripts or secular commissions, flee, or abandon the trade. They have no political standing and no way to contest the edicts, and some were punished severely (the painter Lazarus was mutilated).
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconoclast_reading, icon_painters, payer,
    powerless, biographical, constrained, local).

% Ordinary worshippers whose devotional life is organized around icons, relics, and the shrines that house them. They can venerate privately, conform outwardly while keeping images at home, emigrate, or join resistance. They bear the disruption of their worship and the pressure to conform, and they have no seat in the councils that legislate on their practice.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconoclast_reading, icon_venerating_laity, payer,
    powerless, biographical, constrained, regional).

% Monks and scholars who produce the counter-arguments: John of Damascus, writing from Palestine under the caliphate; Theodore the Studite, in Constantinople; the patriarch Nikephoros. They hold that the Incarnation makes the depiction of Christ possible and that honor shown to an image passes to its prototype. Inside the empire they are flogged, imprisoned, and exiled; their writings circulate without secure attribution; they are not seated in the iconoclast councils.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconoclast_reading, iconodule_theologians, excluded,
    moderate, biographical, constrained, regional).

% The see of Rome, outside the emperor's effective jurisdiction. It rejects the imperial policy by letter and synod (731) and shelters iconodule exiles, but it is not a party to the Byzantine councils and neither collects from nor pays for the constraint's operation inside the empire. Its interest is in the doctrinal settlement and in its standing as guardian of tradition.
narrative_ontology:constraint_stakeholder(decalogue_image_prohibition__iconoclast_reading, papal_see, observer,
    institutional, generational, mobile, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(decalogue_image_prohibition__iconoclast_reading, imperial_authority).
narrative_ontology:fixing_cost_class(decalogue_image_prohibition__iconoclast_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a shared aniconic standard of worship for a community committed to the invisibility and uncircumscribability of God: it keeps public cult from absorbing the creator into a manageable object, and it gives a diverse empire one liturgical norm administered by one hierarchy.
% TRANSFER_FUNCTION: Moves control over worship, church appointments, and monastic wealth from image-centered monastic networks and their allied clergy to the imperial court and the hierarchy it appoints; moves the costs of uniformity onto image-dependent communities, who lose devotional objects, property, and sometimes liberty.
% ABSENT_VOICES: The image-venerating laity and the iconodule theologians (John of Damascus in Palestine, the imprisoned Theodore the Studite), the deposed patriarchs Germanus I and Nikephoros, and the sees outside imperial control (Rome, Alexandria, Antioch, Jerusalem). They would argue that the Incarnation consecrates matter as a conduit and that the distinction between honor and worship is coherent; they are absent from the councils that condemn them because those councils are convened and controlled by the court they oppose.
% DISAPPEARANCE_RATIONALE: The 843 reversal is the closest thing to a natural experiment: when enforcement disappeared, icons returned to the churches, the monasteries were restored, the iconoclast hierarchy was deposed, and imperial church policy reversed within a year. The aniconic norm continued elsewhere (Judaism, Islam, Reformed Christianity) without the empire, which shows which parts of the arrangement depended on the constraint and which did not.
narrative_ontology:disappearance_verdict(decalogue_image_prohibition__iconoclast_reading, world_rearranges).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(decalogue_image_prohibition__iconoclast_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(decalogue_image_prohibition__iconoclast_reading, 'none', 1).
narrative_ontology:epsilon_provenance(decalogue_image_prohibition__iconoclast_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(decalogue_image_prohibition__iconoclast_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(decalogue_image_prohibition__iconoclast_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(decalogue_image_prohibition__iconoclast_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored from the descriptive record, not from any target classification. Îµ = 0.64: the enforced prohibition imposes substantial costs on image-dependent communities (devotional objects, monastic property, liberty, in some cases life), but many of the governed adhere to aniconic worship at no cost, so the burden is real without being total. suppression = 0.74: the policy was held in place by coercive enforcement - destruction orders, monastic closures, flogging, exile, imprisonment - rather than by the assent of those it governed. theater_ratio = 0.38: the theological argumentation is sincere and sophisticated, yet a growing share of enforcement served the court's control of appointments and monastic wealth, and after the theological program lost purchase the maintenance became more ceremonial (rising to 0.42 by 843). accessibility_collapse = 0.55: exits persisted - private devotion, outward conformity, exile to iconodule jurisdictions - but public alternatives to the official worship were closed inside the empire. resistance = 0.70: organized monastic and lay resistance was sustained and ultimately reversed the policy. Measurements share one time grid across 726-843 so every metric is authored at every point; the series traces a full enforcement cycle (imposition, peak, reversal, reimposition, final reversal). base_properties values describe the peak-enforcement phase of the cycle, not its 843 endpoint.
 *
 * PERSPECTIVAL GAP:
 *   Seats at the same nominal power level diverge on exit and relation. Among institutional seats: the imperial court can reverse the policy at will (arbitrage) and gains control over worship, appointments, and property; the patriarchate holds the highest ecclesiastical office but is deposed when it resists (Germanus I in 730, Nikephoros in 815), so formal rank is no protection; the papal see stands outside imperial jurisdiction and neither collects nor pays within this constraint. Among the powerless: icon painters lose a criminalized craft and have only hiding, flight, or abandonment; the laity lose the practice around which their worship is organized but can conform outwardly. The monastic communities are the seat with the least acceptable exit, because recantation would dissolve the vocation that constitutes them.
 *
 * DIRECTIONALITY LOGIC:
 *   Victim declarations (monastic communities, icon painters, image-venerating laity) carry high directionality toward the target end: they bear the costs, and their exits are constrained or identity-locked. Beneficiary declarations (imperial authority, iconoclast hierarchy) carry low directionality: the court collects control, appointments, and property, and the appointed hierarchy collects the sees emptied of resisters. The patriarchate is declared an agenda-setter with a secondary payer role because it administers the church while bearing imperial costs; its situation sits nearer the target end than its formal power suggests. The per-atom override mechanism cannot separate it from the imperial and papal seats (all institutional), so the divergence is documented here rather than forced into an override that would misclassify the other two.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding mandate was the purification of worship from idolatry. Whether that problem is dead is contested: aniconic communities maintain the practice without state power, suggesting the mandate retains a live coordination function, while the Byzantine enforcement ended by repudiation, suggesting the imperial form was a capture of that function. Classifying the constraint as tangled rope rather than snare records that the coordination is not mere cover: aniconic worship survives the collapse of the empire that enforced it. Classifying it as tangled rope rather than mountain records that it did not persist by itself where enforcement ceased: it needed councils, edicts, and punishments, and it fell when those stopped. With founding_problem_status contested and disappearance_verdict world_rearranges, the R5 mismatch consumer does not read this as capture/zombie, because the founding problem is not attested dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    reading_underdetermination,
    'This constraint is one reading of the kernel decalogue_image_prohibition; would the sibling readings change the classification if the kernel''s text were adjudicated differently?',
    'Comparative compilation of all three readings against the same kernel text; the engine''s reading_relations and axiom-contradiction machinery computes foreclosure from the declared axioms.',
    'If the honor/worship distinction is coherent, the extraction attributed to the prohibition''s enforcement is separable from the worship practice it governs; if not, the iconoclast claim that all material mediation is idolatry stands and the constraint is closer to an unchangeable limit.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reading_underdetermination, conceptual, 'Committer structure: this is the iconoclast reading of a contested kernel; sibling readings disagree on whether material mediation is permissible.').

omega_variable(
    sincerity_vs_instrumentality_of_imperial_motive,
    'Was imperial enforcement driven primarily by theological conviction or by the political and fiscal benefits of controlling worship, appointments, and monastic property?',
    'Documentary analysis of imperial legislation and confiscation records, the military and fiscal context (Arab sieges, the 741-742 revolt of Artabasdos, who restored icons), and the counterfactual of whether the policy would have persisted without material gain.',
    'If primarily instrumental, the extraction component dominates and the constraint moves toward pure extraction; if primarily sincere, the coordination component is larger and the tangled-rope classification is confirmed.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(sincerity_vs_instrumentality_of_imperial_motive, empirical, 'Whether imperial enforcement served theology, state power, or both.').

omega_variable(
    persistence_without_state_power,
    'Does the aniconic norm persist by its own coordination value (as in Judaism, Islam, and Reformed Protestantism) or only under state enforcement?',
    'Comparison of aniconic communities without state power against those that had it; the observation that Byzantine iconoclasm ended when the state stopped enforcing it while aniconic practice continued elsewhere.',
    'If the norm persists without enforcement, the suppression and extraction metrics describe the imperial episode only and the coordination function is independently vindicated; if not, the norm is a creature of state power.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(persistence_without_state_power, empirical, 'Whether the prohibition''s durability is intrinsic or enforcement-dependent.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(decalogue_image_prohibition__iconoclast_reading, 726, 843).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(deca_tr_t726, decalogue_image_prohibition__iconoclast_reading, theater_ratio, 726, 0.18).
narrative_ontology:measurement_basis(deca_tr_t726, observed).
narrative_ontology:measurement(deca_tr_t754, decalogue_image_prohibition__iconoclast_reading, theater_ratio, 754, 0.3).
narrative_ontology:measurement_basis(deca_tr_t754, observed).
narrative_ontology:measurement(deca_tr_t775, decalogue_image_prohibition__iconoclast_reading, theater_ratio, 775, 0.33).
narrative_ontology:measurement_basis(deca_tr_t775, observed).
narrative_ontology:measurement(deca_tr_t787, decalogue_image_prohibition__iconoclast_reading, theater_ratio, 787, 0.25).
narrative_ontology:measurement_basis(deca_tr_t787, observed).
narrative_ontology:measurement(deca_tr_t815, decalogue_image_prohibition__iconoclast_reading, theater_ratio, 815, 0.36).
narrative_ontology:measurement_basis(deca_tr_t815, observed).
narrative_ontology:measurement(deca_tr_t830, decalogue_image_prohibition__iconoclast_reading, theater_ratio, 830, 0.39).
narrative_ontology:measurement_basis(deca_tr_t830, observed).
narrative_ontology:measurement(deca_tr_t843, decalogue_image_prohibition__iconoclast_reading, theater_ratio, 843, 0.42).
narrative_ontology:measurement_basis(deca_tr_t843, observed).

% Extraction over time
narrative_ontology:measurement(deca_be_t726, decalogue_image_prohibition__iconoclast_reading, base_extractiveness, 726, 0.35).
narrative_ontology:measurement_basis(deca_be_t726, observed).
narrative_ontology:measurement(deca_be_t754, decalogue_image_prohibition__iconoclast_reading, base_extractiveness, 754, 0.72).
narrative_ontology:measurement_basis(deca_be_t754, observed).
narrative_ontology:measurement(deca_be_t775, decalogue_image_prohibition__iconoclast_reading, base_extractiveness, 775, 0.66).
narrative_ontology:measurement_basis(deca_be_t775, observed).
narrative_ontology:measurement(deca_be_t787, decalogue_image_prohibition__iconoclast_reading, base_extractiveness, 787, 0.36).
narrative_ontology:measurement_basis(deca_be_t787, observed).
narrative_ontology:measurement(deca_be_t815, decalogue_image_prohibition__iconoclast_reading, base_extractiveness, 815, 0.68).
narrative_ontology:measurement_basis(deca_be_t815, observed).
narrative_ontology:measurement(deca_be_t830, decalogue_image_prohibition__iconoclast_reading, base_extractiveness, 830, 0.6).
narrative_ontology:measurement_basis(deca_be_t830, observed).
narrative_ontology:measurement(deca_be_t843, decalogue_image_prohibition__iconoclast_reading, base_extractiveness, 843, 0.32).
narrative_ontology:measurement_basis(deca_be_t843, observed).

% Suppression requirement over time
narrative_ontology:measurement(deca_su_t726, decalogue_image_prohibition__iconoclast_reading, suppression_requirement, 726, 0.45).
narrative_ontology:measurement_basis(deca_su_t726, observed).
narrative_ontology:measurement(deca_su_t754, decalogue_image_prohibition__iconoclast_reading, suppression_requirement, 754, 0.8).
narrative_ontology:measurement_basis(deca_su_t754, observed).
narrative_ontology:measurement(deca_su_t775, decalogue_image_prohibition__iconoclast_reading, suppression_requirement, 775, 0.73).
narrative_ontology:measurement_basis(deca_su_t775, observed).
narrative_ontology:measurement(deca_su_t787, decalogue_image_prohibition__iconoclast_reading, suppression_requirement, 787, 0.35).
narrative_ontology:measurement_basis(deca_su_t787, observed).
narrative_ontology:measurement(deca_su_t815, decalogue_image_prohibition__iconoclast_reading, suppression_requirement, 815, 0.75).
narrative_ontology:measurement_basis(deca_su_t815, observed).
narrative_ontology:measurement(deca_su_t830, decalogue_image_prohibition__iconoclast_reading, suppression_requirement, 830, 0.7).
narrative_ontology:measurement_basis(deca_su_t830, observed).
narrative_ontology:measurement(deca_su_t843, decalogue_image_prohibition__iconoclast_reading, suppression_requirement, 843, 0.28).
narrative_ontology:measurement_basis(deca_su_t843, observed).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(decalogue_image_prohibition__iconoclast_reading, identity_coordination).
narrative_ontology:affects_constraint(decalogue_image_prohibition__iconoclast_reading, decalogue_image_prohibition__iconodule_reading).
narrative_ontology:affects_constraint(decalogue_image_prohibition__iconoclast_reading, decalogue_image_prohibition__moderate_iconoclast_reading).

% DUAL FORMULATION NOTE:
% The Decalogue image prohibition is a constraint family: the iconoclast reading (this story), the iconodule reading (worship prohibited, honor permitted; the Incarnation sanctifies matter), and the moderate iconoclast reading (statuary prohibited, regulated two-dimensional images permitted). They share a kernel text but differ in extractiveness: the enforced iconoclast reading bears substantially on image-dependent communities, whereas the iconodule reading's ecclesial operation is largely inclusive of images and far less costly to worshippers. They are modeled as separate stories linked as family members rather than as one story with a measurement parameter, because the readings disagree about the metaphysics of mediation, not about how to measure the same thing.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
