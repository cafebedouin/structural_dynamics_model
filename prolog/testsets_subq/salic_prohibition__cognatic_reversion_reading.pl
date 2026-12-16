% ============================================================================
% CONSTRAINT STORY: salic_prohibition__cognatic_reversion_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_salic_prohibition__cognatic_reversion_reading, []).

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
 *   constraint_id: salic_prohibition__cognatic_reversion_reading
 *   human_readable: Salic Exclusion in Non-Frankish Dynastic Succession (Cognatic-Reversion Reading)
 *   domain: constitutional_law/dynastic_succession/political_history
 *
 * SUMMARY:
 *   The Salic prohibition is the dynastic rule excluding women, and their
 *   descendants, from succession to a throne or fief. It originates in a
 *   Frankish clause on the inheritance of Salic land and was converted from
 *   the 1350s into a constitutional doctrine of the French monarchy; from
 *   there it was exported to dynasties that had never been Frankish, notably
 *   Spain after the Bourbon Auto Acordado of 1713, Russia after 1797, and
 *   several German and Italian houses. This story is the cognatic-reversion
 *   reading of that kernel: it holds that the Salic text is a Frankish land
 *   custom with no jurisdiction outside Frankish territory, that female
 *   succession by cognatic primogeniture (eldest child regardless of sex) is
 *   the legitimate default, and that territorial integrity is better
 *   preserved by cognatic primogeniture than by agnatic purity. The standing
 *   arrangement assessed here is the agnatic exclusion as it actually
 *   operated in non-Frankish realms; the extractiveness authored is for that
 *   arrangement, not for the cognatic alternative this reading would put in
 *   its place.
 *
 * KEY AGENTS:
 *   - salic_legists: agenda setter (organized/mobile) - jurists who constructed and exported the doctrine, collecting offices and interpretive authority
 *   - agnatic_collateral_princes: beneficiary (powerful/arbitrage) - male-line cousins who collect thrones when the exclusion holds
 *   - french_crown: beneficiary (institutional/arbitrage) - origin and prestige holder of the doctrine, bearing none of the foreign wars
 *   - female_heirs_excluded: payer and excluded (moderate/constrained) - carry the claim but cannot exercise it, and are not heard in the bodies that rule on it
 *   - cognatic_claimant_houses: payer (powerful/identity_locked) - houses claiming through a mother, generation after generation
 *   - realm_populations: payer (powerless/trapped) - pay taxes, billets, and conscription for the settlement
 *   - pragmatic_sanction_monarchs: agenda setter (powerful/constrained) - monarchs bending the rule for a daughter
 *   - dynastic_war_arbiters: observer (institutional/analytical) - courts, Cortes, and congresses that ratify one reading over another
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(salic_prohibition__cognatic_reversion_reading, 0.68).
domain_priors:suppression_score(salic_prohibition__cognatic_reversion_reading, 0.45).
domain_priors:theater_ratio(salic_prohibition__cognatic_reversion_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(salic_prohibition__cognatic_reversion_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(salic_prohibition__cognatic_reversion_reading, suppression_requirement, 0.45).
narrative_ontology:constraint_metric(salic_prohibition__cognatic_reversion_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(salic_prohibition__cognatic_reversion_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(salic_prohibition__cognatic_reversion_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(salic_prohibition__cognatic_reversion_reading, tangled_rope).
narrative_ontology:human_readable(salic_prohibition__cognatic_reversion_reading, "Salic Exclusion in Non-Frankish Dynastic Succession (Cognatic-Reversion Reading)").
narrative_ontology:topic_domain(salic_prohibition__cognatic_reversion_reading, "constitutional_law/dynastic_succession/political_history").

domain_priors:requires_active_enforcement(salic_prohibition__cognatic_reversion_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(salic_prohibition__cognatic_reversion_reading, '2b5b9bdb-c4b8-4a09-9d58-de06d0f95669').
narrative_ontology:cs_kernel_codification('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', fixed_text).
narrative_ontology:cs_authority_grounding('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', lineage).
narrative_ontology:cs_interpretation_layer_present('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669').
narrative_ontology:cs_reading_relation('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', salic_prohibition__immutable_mandate_reading, forecloses).
narrative_ontology:cs_reading_relation('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', salic_prohibition__sovereign_override_reading, influences).
narrative_ontology:cs_axiom('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', foundational, salic_exclusion_bounded_to_frankish_custom).
narrative_ontology:cs_axiom_status(salic_exclusion_bounded_to_frankish_custom, holdable).
narrative_ontology:cs_axiom_grounding('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', salic_exclusion_bounded_to_frankish_custom, empirically_contingent).
narrative_ontology:cs_axiom('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', foundational, sex_blind_primogeniture_preserves_territorial_integrity).
narrative_ontology:cs_axiom_status(sex_blind_primogeniture_preserves_territorial_integrity, holdable).
narrative_ontology:cs_axiom_grounding('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', sex_blind_primogeniture_preserves_territorial_integrity, instrumental).
narrative_ontology:cs_reference_frame('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', jurisdictionally_bounded_frankish_custom).
narrative_ontology:cs_drift_state('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', post_bourbon_dynastic_order, gap(practice_drift, severe, false)).
narrative_ontology:cs_created_at('2b5b9bdb-c4b8-4a09-9d58-de06d0f95669', '').
narrative_ontology:cs_kernel_id(salic_prohibition__cognatic_reversion_reading, salic_prohibition).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(salic_prohibition__cognatic_reversion_reading, agnatic_collateral_princes).
narrative_ontology:constraint_beneficiary(salic_prohibition__cognatic_reversion_reading, salic_legists).
narrative_ontology:constraint_beneficiary(salic_prohibition__cognatic_reversion_reading, french_crown).
narrative_ontology:constraint_victim(salic_prohibition__cognatic_reversion_reading, female_heirs_excluded).
narrative_ontology:constraint_victim(salic_prohibition__cognatic_reversion_reading, cognatic_claimant_houses).
narrative_ontology:constraint_victim(salic_prohibition__cognatic_reversion_reading, realm_populations).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Royal chancery jurists and magistrates of the Parlement of Paris, later imitated by court lawyers in Spain, Austria, and Russia. From the 1350s they read a Frankish clause on the inheritance of Salic land as a bar on women succeeding to the crown, and they furnished the doctrine to any dynasty that wanted it. They are paid in offices, judicial authority, and royal favor; their standing depends on the clause's antiquity being believed, and they can move between courts.
narrative_ontology:constraint_stakeholder(salic_prohibition__cognatic_reversion_reading, salic_legists, agenda_setter,
    organized, generational, mobile, continental).

% Male-line cousins of a monarch who has daughters or no surviving sons: Philip of Valois in 1328, Don Carlos in Spain after 1833, the agnatic house of Liechtenstein today. Each collects a throne, or the hope of one, when the exclusion holds, and loses both when it does not. They can press a claim by marriage, litigation, or war, and often press all three.
narrative_ontology:constraint_stakeholder(salic_prohibition__cognatic_reversion_reading, agnatic_collateral_princes, beneficiary,
    powerful, generational, arbitrage, continental).

% The monarchy whose jurists produced the doctrine and whose example exported it. It collects prestige as the original Salic throne, and its cadet lines, above all the Bourbons in Spain, carried the rule abroad. It bears none of the succession wars it seeds elsewhere and can press or drop a Salic claim for its relatives as suits its interests.
narrative_ontology:constraint_stakeholder(salic_prohibition__cognatic_reversion_reading, french_crown, beneficiary,
    institutional, generational, arbitrage, continental).

% Women born to a crown or a great house: Jeanne of France in 1316, Maria Theresa in 1740, Isabella II in Spain, Hereditary Princess Leonor today. They carry the same genealogical claim as a male cousin but cannot exercise it where the exclusion holds. They can marry, litigate, or serve as regent, and their children's rights depend on other people's willingness to recognize them. The jurists discuss them far more often than they hear them.
narrative_ontology:constraint_stakeholder(salic_prohibition__cognatic_reversion_reading, female_heirs_excluded, payer,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(salic_prohibition__cognatic_reversion_reading, female_heirs_excluded, excluded).

% Houses that trace a right to a realm through a mother: the Plantagenets for France after 1328, the Evreux for Navarre, the Habsburg-Lorraine line after 1740, the Isabelline line in Spain. Their title is as genealogically close as an agnatic competitor's, but it depends on the realm recognizing that a woman transmits a claim. They pursue it by marriage, treaty, and war across generations, and cannot easily abandon it without abandoning what the house is.
narrative_ontology:constraint_stakeholder(salic_prohibition__cognatic_reversion_reading, cognatic_claimant_houses, payer,
    powerful, generational, identity_locked, continental).

% The inhabitants of the contested realms: Spaniards during the Carlist wars, Austrians and Prussians in the 1740s, Russians after 1797. They pay the taxes, the billets, and the conscription that decide whose genealogy prevails. They have no seat at the genealogical table and cannot leave the realm; their welfare is the stake, not the argument.
narrative_ontology:constraint_stakeholder(salic_prohibition__cognatic_reversion_reading, realm_populations, payer,
    powerless, biographical, trapped, regional).

% Monarchs without surviving sons who tried to bind their realms to a daughter: Charles VI of Habsburg with the Pragmatic Sanction of 1713, Carlos IV and Ferdinand VII in Spain in 1789 and 1830. They administer the very dynastic law they are trying to bend, need the estates, the clergy, and foreign powers to consent, and their success depends on whether the exclusion is treated as immemorial or as positive custom.
narrative_ontology:constraint_stakeholder(salic_prohibition__cognatic_reversion_reading, pragmatic_sanction_monarchs, agenda_setter,
    powerful, generational, constrained, continental).

% The assemblies, courts, and congresses that adjudicate succession disputes without claiming a throne: the Estates-General of France in 1316 and 1328, the Spanish Cortes, the peace congress at Utrecht in 1713, the Imperial Aulic Council. They weigh genealogies against rival constitutional claims, can ratify one reading over another, and bear little of the outcome themselves.
narrative_ontology:constraint_stakeholder(salic_prohibition__cognatic_reversion_reading, dynastic_war_arbiters, observer,
    institutional, generational, analytical, continental).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(salic_prohibition__cognatic_reversion_reading, agnatic_collateral_princes).
narrative_ontology:fixing_cost_class(salic_prohibition__cognatic_reversion_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Gives a realm a single, determinate heir so that sovereignty passes without a partition, a regency council, or a standing election among claimants. The agnatic form also keeps the throne from passing to a prince who inherits through marriage and is drawn into another power's orbit.
% TRANSFER_FUNCTION: Moves crowns, appanages, titles, and the revenues attached to them away from women and from houses that trace descent through women, toward male-line collateral princes. It also moves the costs of settling the resulting disputes onto the populations of the contested realms.
% ABSENT_VOICES: The women whose exclusion is legislated were not seated in the bodies that declared them incapable: the Estates-General of 1316 and 1328, the jurist courts of Spain and Austria, the chanceries. Also absent are the subjects of the contested realms, whose taxes and conscripts paid for the settlement; they appear in the record as provisions and billets, not as parties. Where women appear at all, it is as marriage pledges, regents, or plaintiffs, not as claimants in their own right.
% DISAPPEARANCE_RATIONALE: If the exclusion vanished overnight, the Spanish succession of 1833 would not have produced a Carlist war, the Habsburg succession of 1740 would not have produced a war of Austrian succession, and the French crown of 1328 would not have produced the Plantagenet claim. The reigning houses of Spain, Liechtenstein, and much of Europe would be different people. The arrangement carries weight; it is not a natural fact that would leave the world unchanged.
% FOUNDING_PROBLEM: How to keep a realm's inheritance indivisible and in the hands of a house that will not be absorbed by a foreign one: the Frankish clause kept the Salic allotment from being split among daughters, and the later dynastic doctrine kept the crown from passing to a foreign husband or into a long minority.
% FOUNDING_PROBLEM_CORROBORATION: Outside the benefiting jurist and agnatic circles, legal historians (e.g. Craig Taylor on the Valois construction of the Salic Law) attest that the succession application was a fourteenth- and fifteenth-century reading of a land-inheritance clause, and comparative constitutional practice attests that the partition and foreign-husband problems are handled by other instruments: marriage-consent rules, parliamentary succession, and sex-blind primogeniture in Sweden, the Netherlands, Belgium, Norway, Denmark, and the United Kingdom. The Spanish Cortes debated abolishing male preference in 2005 and 2011. Defenders of the rule in the Carlist and Liechtenstein traditions dispute this status, but no source outside the benefiting parties shows the sex exclusion doing necessary coordination work.
narrative_ontology:disappearance_verdict(salic_prohibition__cognatic_reversion_reading, world_rearranges).
narrative_ontology:founding_problem_status(salic_prohibition__cognatic_reversion_reading, dead).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(salic_prohibition__cognatic_reversion_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(salic_prohibition__cognatic_reversion_reading, 'none', 1).
narrative_ontology:epsilon_provenance(salic_prohibition__cognatic_reversion_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(salic_prohibition__cognatic_reversion_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(salic_prohibition__cognatic_reversion_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(salic_prohibition__cognatic_reversion_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is substantial (0.68 at the end of the interval) because the rule disposes of crowns, disinherits genealogically equal claimants, and repeatedly settled disputes by war; it is not maximal because the succession-ordering it performs is a real service that the realms would otherwise have to improvise. Suppression is moderate (0.45) at the end and was much higher in the crisis eras (0.72 at the Carlist outbreak): the rule now excludes by constitutional text rather than by armies, but it was enforced by censorship, clerical authority, and conscription when it was contested. Theater is 0.44: the doctrinal apparatus that derives a crown-succession rule from a clause about farm allotments is substantially ceremonial, yet the wars it justified were real, so the ratio sits near the middle rather than high. Accessibility collapse (0.42) is low because cognatic succession was practiced in Castile, Navarre, England, and Austria, and resistance (0.55) is high because female claimants and their partisans kept pressing alternatives. The three temporal series share one grid (1316, 1358, 1593, 1713, 1833, 1978, 2024) so no metric is sampled at a point where another is missing.
 *
 * PERSPECTIVAL GAP:
 *   From the agnatic seat the rule is the ancient constitution that saved the realm from foreign domination and civil war. From the female heir's seat it is a juristic invention applied to her person, discussed in assemblies she cannot attend. From the subjects' seat it is the genealogical pretext for their conscription. From the arbiter's seat it is a legal question to be weighed. The engine computes these per-seat classifications from the structural data; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The declared beneficiaries sit toward the beneficiary end: agnatic princes collect crowns, the French crown collects prestige and cadet advantage, and the legists collect offices and interpretive authority - none of them pays the settlement costs. The declared victims sit toward the target end: female heirs lose thrones they would otherwise hold, cognatic houses lose claims that run through a mother, and realm populations pay the taxes and conscripts that decide the question. Realm populations, powerless and trapped, sit nearest the full-target end; agnatic princes, with arbitrage-grade exit, sit nearest the beneficiary end. The arbiter seat is symmetric by construction - it ratifies outcomes without bearing them.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the Salic exclusion was an indivisible, native dynasty. The coordination half of that mandate is real and appears to be servable by sex-blind primogeniture with marriage-consent rules (see the succession_order_separability omega); the extraction half is the sex exclusion, which persists on dynastic inertia and on the interest of agnatic collateral lines. Claiming Tangled Rope rather than Snare keeps the genuine coordination function visible; claiming Tangled Rope rather than Rope keeps the asymmetric extraction visible. The constraint presents itself as immemorial law; the declared beneficiaries and the origin-dispute omega are what make that presentation a measurable claim rather than a premise.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of kernel salic_prohibition; where does the disagreement among its readings actually lie?',
    'Set the three readings side by side on the same structural elements: the cognatic-reversion reading locates the clause''s authority in Frankish territorial custom, the immutable-mandate reading in natural or divine law embedded in the dynastic constitution, the sovereign-override reading in the sovereign''s positive will. Legal-historical evidence on the Salic text''s scope, plus the record of sovereign acts (the Spanish Auto Acordado of 1713, the Pragmatic Sanctions, modern constitutional reform proposals), can rank the readings'' explanatory power.',
    'If the immutable-mandate reading holds, the beneficiary set collapses (no human collects from a natural law) and the constraint is a natural limit; if the sovereign-override reading holds, the extraction is a function of sovereign discretion and positive-law reform is the fix; if this reading holds, the exclusion is an imported anachronism sustained by dynastic capture.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Where the Salic prohibition''s authority is located across its three readings.').

omega_variable(
    spain_salic_origin_dispute,
    'Was the Salic exclusion in Spain an imported Bourbon doctrine or a continuous ancient custom of the Spanish monarchy?',
    'Legal-historical work on the Spanish succession: the Siete Partidas permitted female succession in Castile and Navarre had reigning queens, while the 1713 Auto Acordado was a Bourbon import; Carlist jurists cite Gothic and medieval precedents. Archival study of the Cortes of 1789 and the Pragmatic Sanctions of 1789 and 1830.',
    'If imported, the Spanish exclusion is a clear case of a foreign house capturing a succession; if ancient custom, the constraint sits closer to a genuine coordinate rule of the realm and the extractiveness drops.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(spain_salic_origin_dispute, empirical, 'Whether the Spanish Salic exclusion is an import or an inherited custom.').

omega_variable(
    succession_order_separability,
    'Is the succession-ordering function separable from the sex exclusion, i.e., would cognatic primogeniture resolve succession disputes as well as agnatic exclusion?',
    'The comparative record of realms with cognatic or semi-Salic succession (Castile, Navarre, England, Austria after 1740, Sweden, the Netherlands, Belgium, Norway, Denmark, the United Kingdom) once marriage-consent rules are in place.',
    'If separable, the sex exclusion is extraction riding on a real coordination function; if not, part of the measured extraction is the price of the coordination itself.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(succession_order_separability, empirical, 'Whether sex-blind primogeniture can perform the succession-coordination function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(salic_prohibition__cognatic_reversion_reading, 1316, 2024).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(sali_tr_t1316, salic_prohibition__cognatic_reversion_reading, theater_ratio, 1316, 0.2).
narrative_ontology:measurement(sali_tr_t1358, salic_prohibition__cognatic_reversion_reading, theater_ratio, 1358, 0.28).
narrative_ontology:measurement(sali_tr_t1593, salic_prohibition__cognatic_reversion_reading, theater_ratio, 1593, 0.32).
narrative_ontology:measurement(sali_tr_t1713, salic_prohibition__cognatic_reversion_reading, theater_ratio, 1713, 0.38).
narrative_ontology:measurement(sali_tr_t1833, salic_prohibition__cognatic_reversion_reading, theater_ratio, 1833, 0.46).
narrative_ontology:measurement(sali_tr_t1978, salic_prohibition__cognatic_reversion_reading, theater_ratio, 1978, 0.44).
narrative_ontology:measurement(sali_tr_t2024, salic_prohibition__cognatic_reversion_reading, theater_ratio, 2024, 0.44).

% Extraction over time
narrative_ontology:measurement(sali_be_t1316, salic_prohibition__cognatic_reversion_reading, base_extractiveness, 1316, 0.35).
narrative_ontology:measurement(sali_be_t1358, salic_prohibition__cognatic_reversion_reading, base_extractiveness, 1358, 0.42).
narrative_ontology:measurement(sali_be_t1593, salic_prohibition__cognatic_reversion_reading, base_extractiveness, 1593, 0.5).
narrative_ontology:measurement(sali_be_t1713, salic_prohibition__cognatic_reversion_reading, base_extractiveness, 1713, 0.6).
narrative_ontology:measurement(sali_be_t1833, salic_prohibition__cognatic_reversion_reading, base_extractiveness, 1833, 0.76).
narrative_ontology:measurement(sali_be_t1978, salic_prohibition__cognatic_reversion_reading, base_extractiveness, 1978, 0.7).
narrative_ontology:measurement(sali_be_t2024, salic_prohibition__cognatic_reversion_reading, base_extractiveness, 2024, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(sali_su_t1316, salic_prohibition__cognatic_reversion_reading, suppression_requirement, 1316, 0.3).
narrative_ontology:measurement(sali_su_t1358, salic_prohibition__cognatic_reversion_reading, suppression_requirement, 1358, 0.32).
narrative_ontology:measurement(sali_su_t1593, salic_prohibition__cognatic_reversion_reading, suppression_requirement, 1593, 0.4).
narrative_ontology:measurement(sali_su_t1713, salic_prohibition__cognatic_reversion_reading, suppression_requirement, 1713, 0.52).
narrative_ontology:measurement(sali_su_t1833, salic_prohibition__cognatic_reversion_reading, suppression_requirement, 1833, 0.72).
narrative_ontology:measurement(sali_su_t1978, salic_prohibition__cognatic_reversion_reading, suppression_requirement, 1978, 0.48).
narrative_ontology:measurement(sali_su_t2024, salic_prohibition__cognatic_reversion_reading, suppression_requirement, 2024, 0.45).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(salic_prohibition__cognatic_reversion_reading, identity_coordination).
narrative_ontology:affects_constraint(salic_prohibition__cognatic_reversion_reading, salic_prohibition__immutable_mandate_reading).
narrative_ontology:affects_constraint(salic_prohibition__cognatic_reversion_reading, salic_prohibition__sovereign_override_reading).

% DUAL FORMULATION NOTE:
% The salic_prohibition kernel decomposes into three readings with distinct extractiveness. This cognatic-reversion reading assesses the standing agnatic arrangement as substantially extractive (an imported doctrine, dispossession of cognatic heirs, succession wars). The immutable-mandate reading assesses the same arrangement as a low-extraction natural or divine limit. The sovereign-override reading assesses it as positive law whose extraction depends on sovereign will. Same kernel text, different constraints: they are linked here, not merged.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
