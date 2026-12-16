% ============================================================================
% CONSTRAINT STORY: technology_reformation_causality__co_constitution_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_technology_reformation_causality__co_constitution_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: technology_reformation_causality__co_constitution_reading
 *   human_readable: Print-Mediated Reformation Settlement (Co-Constitution Reading)
 *   domain: history/technology/religion/media
 *
 * SUMMARY:
 *   Between 1450 and 1600 the Latin Church's mediation of scripture was
 *   transformed by a new reproduction technology and by the movements that
 *   used it. The press standardized texts and made them cheap and identical
 *   across distance; the clerical hierarchy that had controlled copying and
 *   interpretation answered with licensing, the Index, and inquisitorial
 *   courts; reformers wrote, preached, and negotiated protection; princes
 *   chose confessions and seized church property; printers produced what the
 *   confessional market paid for. The constraint is the print-mediated
 *   scriptural order that resulted. It coordinates: a shared canon, a common
 *   liturgy, standardized catechisms, and a transregional textual network. It
 *   also transfers: ecclesiastical revenues, lands, and interpretive
 *   authority move between the hierarchy, the princes, and the new clerical
 *   establishments, while radicals and the unlettered rural majority bear
 *   discipline and war costs. The press enabled the Reformation but did not
 *   determine it: vernacular scripture and heresy existed before print, and
 *   what the presses produced was shaped by what reformers, censors, and
 *   buyers demanded. Conversely, the reformers' message was shaped by what
 *   print could make: pamphlets, images, hymns, and standardized vernacular
 *   Bibles.
 *
 * KEY AGENTS:
 *   - roman_church_hierarchy: agenda setter and institutional enforcer of the pre-print mediation regime, and a structural target of the print-mediated constraint (institutional, constrained)
 *   - magisterial_reformers: organized challengers who became a new clerical establishment (organized, constrained)
 *   - territorial_princes: confession-choosing magistrates who captured church property and jurisdiction (powerful, arbitrage)
 *   - printing_houses: capital investors in presses profiting from confessional competition while bearing prosecution risk (moderate, mobile)
 *   - lay_vernacular_readers: vernacular readers gaining access while bearing confessional discipline (moderate, constrained)
 *   - radical_reformers: persecuted by every establishment (powerless, trapped)
 *   - illiterate_rural_laity: the unvoiced majority bearing tithe, war, and discipline (powerless, trapped)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(technology_reformation_causality__co_constitution_reading, 0.58).
domain_priors:suppression_score(technology_reformation_causality__co_constitution_reading, 0.74).
domain_priors:theater_ratio(technology_reformation_causality__co_constitution_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(technology_reformation_causality__co_constitution_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(technology_reformation_causality__co_constitution_reading, suppression_requirement, 0.74).
narrative_ontology:constraint_metric(technology_reformation_causality__co_constitution_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(technology_reformation_causality__co_constitution_reading, accessibility_collapse, 0.42).
narrative_ontology:constraint_metric(technology_reformation_causality__co_constitution_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(technology_reformation_causality__co_constitution_reading, tangled_rope).
narrative_ontology:human_readable(technology_reformation_causality__co_constitution_reading, "Print-Mediated Reformation Settlement (Co-Constitution Reading)").
narrative_ontology:topic_domain(technology_reformation_causality__co_constitution_reading, "history/technology/religion/media").

domain_priors:requires_active_enforcement(technology_reformation_causality__co_constitution_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(technology_reformation_causality__co_constitution_reading, '4842bbca-7e13-4ce4-96c3-78d03776d009').
narrative_ontology:cs_kernel_codification('4842bbca-7e13-4ce4-96c3-78d03776d009', distributed).
narrative_ontology:cs_authority_grounding('4842bbca-7e13-4ce4-96c3-78d03776d009', distributed).
narrative_ontology:cs_reading_relation('4842bbca-7e13-4ce4-96c3-78d03776d009', technology_reformation_causality__technological_determinism_reading, forecloses).
narrative_ontology:cs_reading_relation('4842bbca-7e13-4ce4-96c3-78d03776d009', technology_reformation_causality__beneficiary_agency_reading, influences).
narrative_ontology:cs_axiom('4842bbca-7e13-4ce4-96c3-78d03776d009', foundational, mutual_constitution_of_press_and_social_actors).
narrative_ontology:cs_axiom_status(mutual_constitution_of_press_and_social_actors, holdable).
narrative_ontology:cs_axiom_grounding('4842bbca-7e13-4ce4-96c3-78d03776d009', mutual_constitution_of_press_and_social_actors, empirically_contingent).
narrative_ontology:cs_axiom('4842bbca-7e13-4ce4-96c3-78d03776d009', foundational, print_enables_without_determining_reform_outcomes).
narrative_ontology:cs_axiom_status(print_enables_without_determining_reform_outcomes, holdable).
narrative_ontology:cs_axiom_grounding('4842bbca-7e13-4ce4-96c3-78d03776d009', print_enables_without_determining_reform_outcomes, empirically_contingent).
narrative_ontology:cs_reference_frame('4842bbca-7e13-4ce4-96c3-78d03776d009', mutual_constitution_framework).
narrative_ontology:cs_drift_state('4842bbca-7e13-4ce4-96c3-78d03776d009', contemporary_historiography, gap(practice_drift, minor, true)).
narrative_ontology:cs_created_at('4842bbca-7e13-4ce4-96c3-78d03776d009', '').
narrative_ontology:cs_kernel_id(technology_reformation_causality__co_constitution_reading, technology_reformation_causality).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(technology_reformation_causality__co_constitution_reading, territorial_princes).
narrative_ontology:constraint_beneficiary(technology_reformation_causality__co_constitution_reading, printing_houses).
narrative_ontology:constraint_beneficiary(technology_reformation_causality__co_constitution_reading, lay_vernacular_readers).
narrative_ontology:constraint_victim(technology_reformation_causality__co_constitution_reading, radical_reformers).
narrative_ontology:constraint_victim(technology_reformation_causality__co_constitution_reading, illiterate_rural_laity).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(technology_reformation_causality__co_constitution_reading, printing_houses).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the Latin Church's mediation of scripture: canon, liturgy, sacraments, and the fiscal apparatus of tithes, benefices, and indulgences. Before the press it controlled textual production through a clerical monopoly on literacy and copying. After the press it builds licensing, the Index, and inquisitorial courts to regain control of what is printed, while losing monopoly, revenues, and territory in reforming states. It can adapt to print but cannot exit the print ecology that now defines public argument.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__co_constitution_reading, roman_church_hierarchy, agenda_setter,
    institutional, generational, constrained, continental).

% Preach and publish the critique of Roman doctrine and practice, negotiate protection with princes and city councils, and build church ordinances, catechisms, and schools. They depend on the press for reach and on magistrates for safety. In the second and third generations their movement administers its own consistories, heresy courts, and schools, with the founding protest bound up in maintaining the new establishment. Exit means recantation or exile.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__co_constitution_reading, magisterial_reformers, agenda_setter,
    organized, generational, constrained, continental).

% Choose, negotiate, or impose confession within their territories, seize or secularize ecclesiastical property, appoint clergy, and license presses. They can align with Rome, with a reforming confession, or with an intermediate settlement, and they draw revenues and jurisdictional authority from whichever settlement they choose. Their scope is the territory, though the settlement system they operate in is continental.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__co_constitution_reading, territorial_princes, agenda_setter,
    powerful, generational, arbitrage, regional).
narrative_ontology:stakeholder_secondary_role(technology_reformation_causality__co_constitution_reading, territorial_princes, beneficiary).

% Invest capital in presses, type, and paper, and produce what sells: Reformation pamphlets, catechisms, Bibles, and devotional works, but also Catholic missals, humanist editions, and schoolbooks. They profit from confessional competition and bear risk from confiscation, privilege revocation, and prosecution for what they print. They can move between cities but remain dependent on licenses and markets.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__co_constitution_reading, printing_houses, beneficiary,
    moderate, biographical, mobile, continental).
narrative_ontology:stakeholder_secondary_role(technology_reformation_causality__co_constitution_reading, printing_houses, payer).

% Read, or hear read, vernacular texts: Bibles, catechisms, hymnals, and polemic. They gain access to scripture and to public argument in their own language, and they bear the discipline of whichever confession governs them, along with tithes and war costs. Their literacy and their confession are largely set by the authorities around them.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__co_constitution_reading, lay_vernacular_readers, beneficiary,
    moderate, biographical, constrained, regional).

% Preach and print a more thorough reform than the magisterial churches allow: adult baptism, community of goods, spiritualist readings, rejection of tithes and of secular authority. They are persecuted by the Roman hierarchy and by magisterial reformers alike; their presses are destroyed, their leaders executed, and their communities dispersed. Flight or dissimulation is the only available exit.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__co_constitution_reading, radical_reformers, payer,
    powerless, biographical, trapped, regional).

% Form the majority of the population, hear preaching but cannot read the texts that decide their confession, and bear tithes, war taxes, quartering, and the enforcement of whichever settlement governs them. Their local world is the unit of consequence, and they have no voice in the print-mediated deliberation that determines it.
narrative_ontology:constraint_stakeholder(technology_reformation_causality__co_constitution_reading, illiterate_rural_laity, payer,
    powerless, biographical, trapped, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(technology_reformation_causality__co_constitution_reading, territorial_princes).
narrative_ontology:fixing_cost_class(technology_reformation_causality__co_constitution_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: The press standardizes and distributes identical texts across distance, coordinating a shared canon, liturgy, catechism, and public argument; the Church's mediation regime coordinated a common Latin canon and calendar across Christendom; the confessional settlements coordinated identity and jurisdiction within territories.
% TRANSFER_FUNCTION: Moves ecclesiastical revenues, land, and jurisdiction from the Roman Church and its dependent communities to princes and new clerical establishments; moves interpretive authority from a clerical hierarchy to literate lay and clerical publics; moves the costs of discipline, tithe, and war onto parishes, radicals, and the unlettered.
% ABSENT_VOICES: The illiterate rural majority could not read the texts that decided their confession, and radical reformers such as Anabaptists, spiritualists, and peasant movements were excluded from the settlements and then persecuted by both the Roman hierarchy and the magisterial churches. Women's vernacular reading and dissent is also largely unrecorded in the official print record.
% DISAPPEARANCE_RATIONALE: If the print-mediated confessional settlement vanished overnight, the territorial churches, the censorship apparatus, the vernacular Bible traditions, and the property titles derived from secularization would reorganize; literacy institutions and the public sphere built on print would have to be reconstituted.
% FOUNDING_PROBLEM: Latin Christendom's scriptural mediation was controlled by a clerical hierarchy whose fiscal demands and interpretive monopoly were contested, while manuscript reproduction made texts scarce, expensive, and error-prone; reformers sought accurate, accessible scripture and a purified church.
% FOUNDING_PROBLEM_CORROBORATION: Reformers and printers attest the access and abuse dimensions; the Roman hierarchy's own reform efforts at the Fifth Lateran Council and Trent attest the abuses while contesting the remedy; radical reformers attest that the magisterial settlement abandoned the founding problem. No party inside the settlement attests the full causal story, and secular historians of the book are the only external corroboration of the print-access dimension.
narrative_ontology:disappearance_verdict(technology_reformation_causality__co_constitution_reading, world_rearranges).
narrative_ontology:founding_problem_status(technology_reformation_causality__co_constitution_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(technology_reformation_causality__co_constitution_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(technology_reformation_causality__co_constitution_reading, 'none', 1).
narrative_ontology:epsilon_provenance(technology_reformation_causality__co_constitution_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(technology_reformation_causality__co_constitution_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(technology_reformation_causality__co_constitution_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(technology_reformation_causality__co_constitution_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate (0.58): the Church's mediation genuinely extracted through tithes, indulgences, and benefice rents, but it also coordinated a canon and a transregional institution, and the Reformation transferred rather than abolished the extraction. Suppression is high (0.74): heresy courts, book burning, the Index, edicts, and religious war operated on every side. Theater is moderate (0.34): polemic, disputation, and ritual spectacle are performative, but the doctrinal and fiscal stakes were real. Accessibility collapse is moderate (0.42): print expanded access to alternatives while confessional states narrowed what was available within each territory. Resistance is high (0.72): reformers against Rome, radicals against the magisterial churches, and Catholics against the settlements. The temporal series share one eight-point grid (1450, 1475, 1500, 1520, 1540, 1560, 1580, 1600): extractiveness peaks during the wars of religion and settles as confessional states institutionalize; suppression rises with the construction of censorship and declines slightly as the settlement consolidates; theater rises as confessional identity becomes ritualized.
 *
 * PERSPECTIVAL GAP:
 *   From the prince's seat the arrangement is an opportunity: arbitrage across confessions, property transfer, jurisdictional gain. From the hierarchy's seat it is a loss it cannot exit: it administers a rearguard censorship apparatus whose effectiveness depends on the very technology that undermined it. From the printer's seat it is a market with high risk. From the radical's seat the same arrangement is persecution with no exit, and from the rural laity's seat it is discipline and tithe with no voice. These seats should compute very differently even though they are parties to one arrangement.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: territorial princes (property and jurisdiction), printing houses (market), lay vernacular readers (access to texts). Victims: radical reformers (persecuted by every establishment), illiterate rural laity (bear costs without voice). The Roman hierarchy is an agenda setter of the pre-print regime and an enforcer of the post-print censorship, but it is also structurally a target of the constraint: it loses monopoly, revenues, and territory. Without an override the derivation would treat it as a beneficiary because it administers; the institutional override to d=0.6 records its target position.
 *
 * MANDATROPHY ANALYSIS:
 *   The reform movement's mandate was to correct Roman extraction and open scripture. By 1600 the magisterial churches administered their own consistories, tithes, and heresy courts, while radical alternatives were suppressed or dispersed. Whether this is mandate atrophy, with the founding problem dead while the institution persists, or a live coordination function is recorded in the omega reformer_movement_function_atrophy. The classification must not read the later establishment back onto the founding movement, nor treat the founding movement's genuine coordination as pure extraction. The R5 status is contested with a world_rearranges verdict, so no capture flag is asserted here.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'Which reading of the technology_reformation_causality kernel does this constraint instantiate, and where is the disagreement located?',
    'Compare the family''s readings structurally: a determinist reading models the press as sufficient cause and the reformers as effects; an agency reading models the press as a neutral tool deployed strategically. This co-constitution reading models bidirectional causality with extractiveness drawn from the interaction term.',
    'The same historical events yield different classifications: this reading''s extractiveness is neither the technology''s alone nor the reformers'' alone, so decomposition into sibling readings changes per-seat directionality.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'This constraint is the co_constitution_reading of the technology_reformation_causality kernel.').

omega_variable(
    causal_weighting_of_print_and_agency,
    'How much of the Reformation''s trajectory is attributable to the affordances of print versus the strategic choices of reformers, princes, and printers?',
    'Regional comparison of press diffusion timing against reform adoption; book-production records tied to heresy outcomes; counterfactual analysis of reform movements in manuscript-only settings.',
    'Shifts extractiveness along the interaction term and changes the directionality of the printing-house and reformer seats: a strong press weighting moves the constraint toward the determinist reading''s values, a strong agency weighting toward the agency reading''s.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(causal_weighting_of_print_and_agency, empirical, 'Where causal weight sits between press affordances and human agency.').

omega_variable(
    reformer_movement_function_atrophy,
    'Did the reforming movement''s founding function atrophy into a new confessional establishment maintained by inertia and magisterial enforcement?',
    'Institutional analysis of consistories, visitations, and church ordinances after 1550; measure whether radical alternatives were suppressed or absorbed; compare the extraction borne by parishes before and after.',
    'If atrophied, the reformer seat classifies as inertial maintenance with diffuse costs and no concentrated beneficiary; if not, it remains a genuine coordination seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(reformer_movement_function_atrophy, empirical, 'Whether the reform movement retained its founding function or became a new established discipline.').

omega_variable(
    print_as_coordination_or_extraction,
    'Is the press primarily a coordination technology (standardized texts, shared reference, lowered transmission cost) or an extraction vehicle (privilege monopolies, princely licensing, pamphlet markets)?',
    'Cost and profit accounting of printing houses; comparison of licensed and unlicensed markets; the fate of printers who served different confessions.',
    'Changes the printing-house seat''s directionality between beneficiary and target and shifts the technology''s contribution to the constraint''s extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(print_as_coordination_or_extraction, conceptual, 'Whether the press''s role is coordination, extraction, or both.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(technology_reformation_causality__co_constitution_reading, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(tech_tr_t0, technology_reformation_causality__co_constitution_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(tech_tr_t25, technology_reformation_causality__co_constitution_reading, theater_ratio, 25, 0.18).
narrative_ontology:measurement(tech_tr_t50, technology_reformation_causality__co_constitution_reading, theater_ratio, 50, 0.22).
narrative_ontology:measurement(tech_tr_t70, technology_reformation_causality__co_constitution_reading, theater_ratio, 70, 0.27).
narrative_ontology:measurement(tech_tr_t90, technology_reformation_causality__co_constitution_reading, theater_ratio, 90, 0.31).
narrative_ontology:measurement(tech_tr_t110, technology_reformation_causality__co_constitution_reading, theater_ratio, 110, 0.33).
narrative_ontology:measurement(tech_tr_t130, technology_reformation_causality__co_constitution_reading, theater_ratio, 130, 0.34).
narrative_ontology:measurement(tech_tr_t150, technology_reformation_causality__co_constitution_reading, theater_ratio, 150, 0.34).

% Extraction over time
narrative_ontology:measurement(tech_be_t0, technology_reformation_causality__co_constitution_reading, base_extractiveness, 0, 0.5).
narrative_ontology:measurement(tech_be_t25, technology_reformation_causality__co_constitution_reading, base_extractiveness, 25, 0.52).
narrative_ontology:measurement(tech_be_t50, technology_reformation_causality__co_constitution_reading, base_extractiveness, 50, 0.55).
narrative_ontology:measurement(tech_be_t70, technology_reformation_causality__co_constitution_reading, base_extractiveness, 70, 0.59).
narrative_ontology:measurement(tech_be_t90, technology_reformation_causality__co_constitution_reading, base_extractiveness, 90, 0.61).
narrative_ontology:measurement(tech_be_t110, technology_reformation_causality__co_constitution_reading, base_extractiveness, 110, 0.6).
narrative_ontology:measurement(tech_be_t130, technology_reformation_causality__co_constitution_reading, base_extractiveness, 130, 0.59).
narrative_ontology:measurement(tech_be_t150, technology_reformation_causality__co_constitution_reading, base_extractiveness, 150, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(tech_su_t0, technology_reformation_causality__co_constitution_reading, suppression_requirement, 0, 0.55).
narrative_ontology:measurement(tech_su_t25, technology_reformation_causality__co_constitution_reading, suppression_requirement, 25, 0.58).
narrative_ontology:measurement(tech_su_t50, technology_reformation_causality__co_constitution_reading, suppression_requirement, 50, 0.62).
narrative_ontology:measurement(tech_su_t70, technology_reformation_causality__co_constitution_reading, suppression_requirement, 70, 0.7).
narrative_ontology:measurement(tech_su_t90, technology_reformation_causality__co_constitution_reading, suppression_requirement, 90, 0.74).
narrative_ontology:measurement(tech_su_t110, technology_reformation_causality__co_constitution_reading, suppression_requirement, 110, 0.77).
narrative_ontology:measurement(tech_su_t130, technology_reformation_causality__co_constitution_reading, suppression_requirement, 130, 0.76).
narrative_ontology:measurement(tech_su_t150, technology_reformation_causality__co_constitution_reading, suppression_requirement, 150, 0.74).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(technology_reformation_causality__co_constitution_reading, information_standard).
narrative_ontology:affects_constraint(technology_reformation_causality__co_constitution_reading, technological_determinism_reading).
narrative_ontology:affects_constraint(technology_reformation_causality__co_constitution_reading, beneficiary_agency_reading).

% DUAL FORMULATION NOTE:
% This constraint is one member of the technology_reformation_causality family: each reading authors a different causal structure over the same historical kernel, with its own extractiveness and beneficiary/victim structure. The family decomposes per the epsilon-invariance principle: the readings' values differ because they measure different structural claims about the same events, not because one story has a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(technology_reformation_causality__co_constitution_reading, institutional, 0.6).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
