% ============================================================================
% CONSTRAINT STORY: lycurgan_laws__sacral_fidelity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-12
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_lycurgan_laws__sacral_fidelity_reading, []).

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
    narrative_ontology:disappearance_verdict/2,
    narrative_ontology:founding_problem_status/2,
    narrative_ontology:stakeholder_gain_flow/2,
    narrative_ontology:fixing_cost_class/2,
    domain_priors:emerges_naturally/1,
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
 *   constraint_id: lycurgan_laws__sacral_fidelity_reading
 *   human_readable: Lycurgan Ordinance as Sacred, Unchangeable Divine Law
 *   domain: political/constitutional
 *
 * SUMMARY:
 *   The Lycurgan order of Sparta as its own tradition presents it: a
 *   constitution delivered by the lawgiver under Delphic sanction, held to be
 *   divine and unchangeable, and binding absolutely on the citizen body. This
 *   story is one of three co-readings of the same kernel. It takes the
 *   immutability at face value as a sacred commitment and attributes Sparta's
 *   later decline to foreign pressure and civic vice rather than to the
 *   design of the order. The story assesses the standing arrangement the
 *   reading is about: a small citizen caste living off a large servile
 *   population, coordinated by common messes and common education,
 *   legitimated by an oracle, and enforced by an ephorate and a secret
 *   police. The claimed type records the reading's own assertion (a mountain
 *   of divine law); the authored metrics record the arrangement's operation
 *   (substantial extraction, high suppression, real resistance). The
 *   divergence between them is the measurement this story contributes, not an
 *   error to reconcile.
 *
 * KEY AGENTS:
 *   - - spartiate_citizen_body: primary beneficiary (organized/identity_locked) - receives the helot surplus and caste standing, and is captured by the same order it benefits from
 *   - - helots: primary target (powerless/trapped) - the labor base, subject to the annual war declaration and the secret police
 *   - - perioikoi: secondary payer (moderate/constrained) - taxed and mobilized without political share
 *   - - hypomeiones: demoted insider payer (powerless/trapped) - lost rank and cannot recover it by effort
 *   - - gerousia_elders: custodian agenda setter (institutional/constrained) - interprets the sacred text
 *   - - ephoral_college: enforcement agenda setter (institutional/constrained) - administers the gap between unchanging law and changing circumstance
 *   - - dual_kingship: sacral agenda setter (institutional/constrained) - carries the ordinance's authority and is the ephors' hostage
 *   - - delphic_sanctuary: external beneficiary (institutional/mobile) - supplies legitimation and retains the option to withdraw it
 *   - - spartiate_women: excluded seat (organized/constrained) - holds property and is barred from every decision
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(lycurgan_laws__sacral_fidelity_reading, 0.72).
domain_priors:suppression_score(lycurgan_laws__sacral_fidelity_reading, 0.81).
domain_priors:theater_ratio(lycurgan_laws__sacral_fidelity_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(lycurgan_laws__sacral_fidelity_reading, extractiveness, 0.72).
narrative_ontology:constraint_metric(lycurgan_laws__sacral_fidelity_reading, suppression_requirement, 0.81).
narrative_ontology:constraint_metric(lycurgan_laws__sacral_fidelity_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(lycurgan_laws__sacral_fidelity_reading, accessibility_collapse, 0.68).
narrative_ontology:constraint_metric(lycurgan_laws__sacral_fidelity_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(lycurgan_laws__sacral_fidelity_reading, mountain).
narrative_ontology:human_readable(lycurgan_laws__sacral_fidelity_reading, "Lycurgan Ordinance as Sacred, Unchangeable Divine Law").
narrative_ontology:topic_domain(lycurgan_laws__sacral_fidelity_reading, "political/constitutional").

domain_priors:requires_active_enforcement(lycurgan_laws__sacral_fidelity_reading).
domain_priors:emerges_naturally(lycurgan_laws__sacral_fidelity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(lycurgan_laws__sacral_fidelity_reading, '0057df8c-ae02-4b03-b657-2f796999f4bc').
narrative_ontology:cs_kernel_codification('0057df8c-ae02-4b03-b657-2f796999f4bc', fixed_text).
narrative_ontology:cs_authority_grounding('0057df8c-ae02-4b03-b657-2f796999f4bc', lineage).
narrative_ontology:cs_interpretation_layer_present('0057df8c-ae02-4b03-b657-2f796999f4bc').
narrative_ontology:cs_reading_relation('0057df8c-ae02-4b03-b657-2f796999f4bc', lycurgan_laws__demographic_trap_reading, coexists_with).
narrative_ontology:cs_reading_relation('0057df8c-ae02-4b03-b657-2f796999f4bc', lycurgan_laws__adaptive_fiction_reading, forecloses).
narrative_ontology:cs_axiom('0057df8c-ae02-4b03-b657-2f796999f4bc', foundational, lycurgan_ordinance_is_divine_revelation).
narrative_ontology:cs_axiom_status(lycurgan_ordinance_is_divine_revelation, holdable).
narrative_ontology:cs_axiom_grounding('0057df8c-ae02-4b03-b657-2f796999f4bc', lycurgan_ordinance_is_divine_revelation, theological).
narrative_ontology:cs_axiom('0057df8c-ae02-4b03-b657-2f796999f4bc', foundational, unrevisability_is_a_perfection_not_a_defect).
narrative_ontology:cs_axiom_status(unrevisability_is_a_perfection_not_a_defect, holdable).
narrative_ontology:cs_axiom_grounding('0057df8c-ae02-4b03-b657-2f796999f4bc', unrevisability_is_a_perfection_not_a_defect, deontological).
narrative_ontology:cs_axiom('0057df8c-ae02-4b03-b657-2f796999f4bc', secondary, decline_traces_to_fidelity_lapse_or_foreign_pressure).
narrative_ontology:cs_axiom_status(decline_traces_to_fidelity_lapse_or_foreign_pressure, holdable).
narrative_ontology:cs_axiom_grounding('0057df8c-ae02-4b03-b657-2f796999f4bc', decline_traces_to_fidelity_lapse_or_foreign_pressure, empirically_contingent).
narrative_ontology:cs_reference_frame('0057df8c-ae02-4b03-b657-2f796999f4bc', sacred_immutable_politeia).
narrative_ontology:cs_drift_state('0057df8c-ae02-4b03-b657-2f796999f4bc', hellenistic_reform_era, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('0057df8c-ae02-4b03-b657-2f796999f4bc', '').
narrative_ontology:cs_kernel_id(lycurgan_laws__sacral_fidelity_reading, lycurgan_laws).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(lycurgan_laws__sacral_fidelity_reading, spartiate_citizen_body).
narrative_ontology:constraint_beneficiary(lycurgan_laws__sacral_fidelity_reading, delphic_sanctuary).
narrative_ontology:constraint_victim(lycurgan_laws__sacral_fidelity_reading, helots).
narrative_ontology:constraint_victim(lycurgan_laws__sacral_fidelity_reading, perioikoi).
narrative_ontology:constraint_victim(lycurgan_laws__sacral_fidelity_reading, hypomeiones).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% The full citizens (homoioi) whose households are provisioned by helot labor and who alone hold the assembly, the common messes, and the phalanx. They receive the surplus and the caste standing, and they pay with the agoge, the mess dues, and the prohibition on any other livelihood. Their identity is the constitution itself: to fail the agoge or lose one's mess membership is to cease being a Spartiate, and exile carries religious taint, so exit is not a move they can choose. Their numbers shrink over the centuries as allotments concentrate into fewer hands.
narrative_ontology:constraint_stakeholder(lycurgan_laws__sacral_fidelity_reading, spartiate_citizen_body, beneficiary,
    organized, generational, identity_locked, national).

% The twenty-eight elders plus the two kings, holding life tenure, preparing the assembly's business, and deciding what the sacred text requires in any given case. They are the living custodians of the ordinance and the ones who rule on what fidelity means. They collect honor and judicial authority and cannot be removed; the office is the end of a political life rather than a step in one.
narrative_ontology:constraint_stakeholder(lycurgan_laws__sacral_fidelity_reading, gerousia_elders, agenda_setter,
    institutional, generational, constrained, national).

% The five annually elected ephors, who enforce the ordinance day to day: they preside over the assembly, prosecute kings, police the helots, and declare war on them each year so that killing carries no bloodguilt. Their powers grew beyond anything the rhetra grants, so they administer the gap between an unchanging law and changing circumstance. Each ephor returns to the citizen body after a year, but the college as an institution has no exit from its custodial role.
narrative_ontology:constraint_stakeholder(lycurgan_laws__sacral_fidelity_reading, ephoral_college, agenda_setter,
    institutional, generational, constrained, national).

% The two hereditary kings of the Agiad and Eurypontid houses, who lead the army, hold priestly functions, and sit in the gerousia. Their legitimacy is dynastic and sacral, but they are bound monthly by oath to the ephors and can be fined, deposed, or exiled. They carry the ordinance's authority and are also its most visible hostages.
narrative_ontology:constraint_stakeholder(lycurgan_laws__sacral_fidelity_reading, dual_kingship, agenda_setter,
    institutional, generational, constrained, national).

% The sanctuary of Apollo at Delphi, whose oracle delivered the rhetra and sanctioned Lycurgus' mission. It gains prestige, dedications, and influence from being the source of Sparta's sacred law, and it can always qualify or withdraw that sanction. It is not bound by the ordinance it authorizes and deals with Sparta's rivals as readily.
narrative_ontology:constraint_stakeholder(lycurgan_laws__sacral_fidelity_reading, delphic_sanctuary, beneficiary,
    institutional, civilizational, mobile, continental).

% The conquered Messenian and Laconian population, bound to the land and working the allotments that feed the citizen messes. They deliver the surplus that makes the citizen body possible, and they are subject to the annual declaration of war, to the secret police, and to ritualized humiliation, with no assembly, no legal standing against a Spartiate, and no licensed exit. Their revolts are the constraint's constant strategic horizon; manumission and the liberation of Messenia in 370 are the only exits that ever opened.
narrative_ontology:constraint_stakeholder(lycurgan_laws__sacral_fidelity_reading, helots, payer,
    powerless, biographical, trapped, regional).

% The free inhabitants of the peripheral towns, who farm, trade, and produce the goods the order consumes, and who fight in the Spartan army without any share in the assembly. They are taxed and mobilized but not enslaved; their towns keep local self-government while foreign and military policy belongs to Sparta. They are the order's largest free population and its most persistently excluded client.
narrative_ontology:constraint_stakeholder(lycurgan_laws__sacral_fidelity_reading, perioikoi, payer,
    moderate, biographical, constrained, regional).

% The 'inferiors' - Spartiates who lost standing through poverty, failure in the agoge, or inability to pay mess dues - together with the mothakes and the descendants of freed helots. They live inside the society that demoted them, share its discipline, and can never recover rank by effort. They are the natural recruits of conspiracies, and they appear in Cinadon's plot of 399 alongside helots and perioikoi.
narrative_ontology:constraint_stakeholder(lycurgan_laws__sacral_fidelity_reading, hypomeiones, payer,
    powerless, biographical, trapped, local).

% The women of the citizen class, raised with unusual physical training and holding substantial landed property by inheritance, but barred from the assembly, the gerousia, and the ephorate. Their wealth and public voice were noted and criticized by outsiders, yet the sacred ordinance gives them no seat in the order it defines. They would have much to say about the property regime whose concentration dissolved the citizen body.
narrative_ontology:constraint_stakeholder(lycurgan_laws__sacral_fidelity_reading, spartiate_women, excluded,
    organized, biographical, constrained, local).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(lycurgan_laws__sacral_fidelity_reading, spartiate_citizen_body).
narrative_ontology:fixing_cost_class(lycurgan_laws__sacral_fidelity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a hoplite peer group as a single governed body: common upbringing, common meals, equal allotments, and a fixed procedure among kings, elders, and assembly. It solves the standing problem of a small conquering caste holding a much larger servile population while suppressing the stasis that divided other poleis.
% TRANSFER_FUNCTION: Moves agricultural surplus and labor from the helots (and taxation and military service from the perioikoi) to Spartiate households and their messes; moves obedience and deference from the citizen body to the gerousia and ephors; and returns prestige and dedications to the Delphic sanctuary that authorizes the law.
% ABSENT_VOICES: The helots, perioikoi, hypomeiones, and women are all outside the assembly that decides everything. The helots would demand the end of servitude and the return of Messenian land; the perioikoi would demand citizenship; the hypomeiones would demand restoration of rank; the women would contest the property regime. They are not hypothetical objectors - the Messenian revolts, the rising after the 464 earthquake, and Cinadon's conspiracy are their voices in the only form available, and the enforcement machinery exists to keep them out of the room.
% DISAPPEARANCE_RATIONALE: The whole household economy of Laconia rests on helot labor and the whole political order on the messes fed by it. When the arrangement was actually broken - the liberation of Messenia after Leuctra in 370/369 - the labor base shrank, the citizen order collapsed into a handful of large landowners, and Sparta became a regional town with a nostalgic cult. That is the experiment that answers the question.
% FOUNDING_PROBLEM: After the Messenian conquest, how to hold a territory whose inhabitants outnumber the rulers by an order of magnitude, keep the ruling caste unified enough to fight as one phalanx, and settle succession and deliberation disputes under the sanction of a divine lawgiver.
% FOUNDING_PROBLEM_CORROBORATION: No one outside the tradition attests a sacral founding problem. The sacral account comes from inside the beneficiary set: Plutarch's Life of Lycurgus, the Spartan verse and proverb tradition, and the Delphic oracle's own role as authorizer. External witnesses attest a different problem and outcome - Aristotle (Politics 1269-1270) treats the helots as the dangerous base and the small citizen body as the fatal flaw, and Polybius (6.45-48) calls the order sound in principle but brittle in its property regime - while the archaeology of the Artemis Orthia sanctuary shows the agoge developing gradually rather than delivered once. The sacral reading attests that the problem is still live (the ordinance still binds); the demographic and adaptive readings attest that it is dead.
narrative_ontology:disappearance_verdict(lycurgan_laws__sacral_fidelity_reading, world_rearranges).
narrative_ontology:founding_problem_status(lycurgan_laws__sacral_fidelity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(lycurgan_laws__sacral_fidelity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(lycurgan_laws__sacral_fidelity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(lycurgan_laws__sacral_fidelity_reading, 0.72, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(lycurgan_laws__sacral_fidelity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(lycurgan_laws__sacral_fidelity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

% OQ-194: diagnostic probe, NOT a gate. Failure here means the authored
% mountain claim diverges from the story's computed metrics (claim != actual
% is the DR core) -- contested/extractive territory, not a regression. Bars
% (E=<0.25, S=<0.05, AC>=0.85, R=<0.15) are hardcoded; recalibration -> OQ-48.
test(mountain_threshold_validation) :-
    config:param(extractiveness_metric_name, ExtMetricName),
    narrative_ontology:constraint_metric(lycurgan_laws__sacral_fidelity_reading, ExtMetricName, E),
    domain_priors:suppression_score(lycurgan_laws__sacral_fidelity_reading, S),
    E =< 0.25,
    S =< 0.05.

test(nl_profile_validation) :-
    domain_priors:emerges_naturally(lycurgan_laws__sacral_fidelity_reading),
    narrative_ontology:constraint_metric(lycurgan_laws__sacral_fidelity_reading, accessibility_collapse, AC),
    narrative_ontology:constraint_metric(lycurgan_laws__sacral_fidelity_reading, resistance, R),
    AC >= 0.85,
    R =< 0.15.

:- end_tests(lycurgan_laws__sacral_fidelity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extraction is 0.72 because the helot surplus is the material base of every citizen household and the perioikoi bear taxation and service without political share. Suppression is 0.81 because persistence depended on active coercion - the annual war declaration against the helots, the krypteia, the agoge's discipline, and the demotion of inferiors - not on the willing compliance of those it governed. Theater is 0.42: the sacred ritual was functional legitimation for centuries, but the Roman-era revival of the agoge (the flogging contest as a spectator spectacle) is performative maintenance of a function that had already departed. Resistance is 0.45: the Messenian revolts, the rising after the 464 earthquake, and Cinadon's conspiracy are documented, though the order's own sources suppress their scale. Accessibility collapse is 0.68: alternatives did not vanish (the Theban liberation of Messenia, the reforms of Agis and Cleomenes, Nabis' redistribution), but within Laconia the servile population had no legal route out for most of the interval. The temporal series runs on one shared grid (0, 10, 20, 30) so each metric is authored at every point.
 *
 * PERSPECTIVAL GAP:
 *   From the gerousia and the ephorate the ordinance is a sacred trust they interpret and defend, and their authority is precisely their custodianship. From the Spartiate household it is at once the source of subsistence and an identity that cannot be laid down - beneficiary and captive together. From the helot allotment the same ordinance is a standing license for killing, with the annual war declaration converting murder into ritual. From Delphi it is a source of prestige with an option to withdraw. The engine computes these seats from the same structural data; the story does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The Delphic sanctuary and the Spartiate citizen body are declared beneficiaries: the sanctuary collects legitimation rents, the citizen body collects the surplus and status. The helots, perioikoi, and hypomeiones are declared victims - the helots as the trapped labor base, the perioikoi as excluded military clients, the hypomeiones as demoted insiders. The gerousia, the ephorate, and the kings are agenda setters: they administer and enforce without being the seat the surplus lands in. Exit modulation does the differentiating work: the citizen body's identity lock keeps it near the constraint even though it benefits, while the helots' trap puts them at the full-target end.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading's own account - sacred, unchangeable, faithfully adhered to - would classify the order as a mountain needing no defense. The authored structural data show the opposite of a mountain signature: an arrangement that required an ephorate, a secret police, and a permanent war footing to persist, and that collapsed when its labor base was released. The classification prevents mislabeling in both directions. It does not accept the sacred claim as natural law merely because the tradition asserts it, and it does not reduce the order to pure extraction either, since the messes, the common education, and the assembly did coordinate a real citizen peer group. The late performative phase is carried by the rising theater ratio rather than by a separate claim.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    natural_law_vs_constructed_ordinance,
    'Is the Lycurgan order a genuine natural or divine necessity, or a human arrangement legitimated as sacred with identifiable beneficiaries?',
    'Stratigraphic and votive evidence from the sanctuary of Artemis Orthia, the absence of the ephorate from the rhetra''s original clause, and comparative constitutional history of other poleis would distinguish a single delivered order from a gradual construction later retrojected onto a lawgiver.',
    'If constructed, the mountain claim is a false summit and the order is at most a tangled rope whose coordination benefits the Spartiate elite while extracting from helots and perioikoi. If natural, the reading''s immutability claim holds and the extraction is the unavoidable price of an order no human could revise.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_law_vs_constructed_ordinance, conceptual, 'Natural-law vs constructed-and-legitimated status of the Lycurgan ordinance.').

omega_variable(
    kernel_reading_contest,
    'Which reading of the Lycurgan kernel is correct: sacral fidelity, adaptive fiction, or demographic trap?',
    'Test the three readings against the same evidence: whether inscriptions and archaeology show institutional change across the sixth to third centuries (adaptive), whether citizen numbers track the property regime (demographic), and whether practice matched the sacral claim (fidelity).',
    'The sibling readings would re-author this constraint structurally. The demographic_trap_reading keeps the referent but attributes the collapse to unrevisability, making the system the cause rather than the victim; the adaptive_fiction_reading authors a high theater ratio with covert revision and demotes the sacred claim to display. The disagreement is located in the interpretation of the rhetra''s unrevisability clause and in the causal attribution of the post-Leuctra collapse.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'This constraint is the sacral_fidelity_reading of kernel lycurgan_laws; sibling readings contest the same referent.').

omega_variable(
    decline_attribution,
    'Was the Spartan collapse caused by foreign pressure and civic vice, as the sacral reading holds, or by the unrevisability of the system, as the demographic reading holds?',
    'Decompose the contributors to the fall in citizen numbers: the 464 earthquake, war losses, helot revolt, and the concentration of allotments. If the decline is driven mainly by property concentration - a mechanism the ordinance was meant to prevent but could not revise - the design attribution is supported.',
    'Attribution to design supports the demographic reading and weakens the mountain claim; attribution to external shock supports the sacral account of a sound order broken from outside.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(decline_attribution, empirical, 'Causal attribution of the Spartan collapse.').

omega_variable(
    helot_cost_under_sacral_lights,
    'Does the sacral reading''s own lights register the helot surplus as extraction, or as rightful ordering?',
    'Read the sympathetic ancient witnesses: Plato''s praise of the Spartan order alongside his notice of its servile base, Aristotle''s account of helotage as the order''s danger, Plutarch''s condemnation of the krypteia.',
    'If even the tradition''s friends treat the helot condition as a cost, the extraction measure is not an external imposition and this reading''s extraction value is not near zero; if not, extraction is reading-indexed and the sacral reading would author it much lower.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(helot_cost_under_sacral_lights, conceptual, 'Whether the helot cost registers as extraction under the sacral reading''s own lights.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(lycurgan_laws__sacral_fidelity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(lycu_tr_t0, lycurgan_laws__sacral_fidelity_reading, theater_ratio, 0, 0.12).
narrative_ontology:measurement(lycu_tr_t10, lycurgan_laws__sacral_fidelity_reading, theater_ratio, 10, 0.2).
narrative_ontology:measurement(lycu_tr_t20, lycurgan_laws__sacral_fidelity_reading, theater_ratio, 20, 0.3).
narrative_ontology:measurement(lycu_tr_t30, lycurgan_laws__sacral_fidelity_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(lycu_be_t0, lycurgan_laws__sacral_fidelity_reading, base_extractiveness, 0, 0.52).
narrative_ontology:measurement(lycu_be_t10, lycurgan_laws__sacral_fidelity_reading, base_extractiveness, 10, 0.64).
narrative_ontology:measurement(lycu_be_t20, lycurgan_laws__sacral_fidelity_reading, base_extractiveness, 20, 0.68).
narrative_ontology:measurement(lycu_be_t30, lycurgan_laws__sacral_fidelity_reading, base_extractiveness, 30, 0.72).

% Suppression requirement over time
narrative_ontology:measurement(lycu_su_t0, lycurgan_laws__sacral_fidelity_reading, suppression_requirement, 0, 0.58).
narrative_ontology:measurement(lycu_su_t10, lycurgan_laws__sacral_fidelity_reading, suppression_requirement, 10, 0.72).
narrative_ontology:measurement(lycu_su_t20, lycurgan_laws__sacral_fidelity_reading, suppression_requirement, 20, 0.78).
narrative_ontology:measurement(lycu_su_t30, lycurgan_laws__sacral_fidelity_reading, suppression_requirement, 30, 0.81).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(lycurgan_laws__sacral_fidelity_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(lycurgan_laws__sacral_fidelity_reading, lycurgan_laws__demographic_trap_reading).
narrative_ontology:affects_constraint(lycurgan_laws__sacral_fidelity_reading, lycurgan_laws__adaptive_fiction_reading).

% DUAL FORMULATION NOTE:
% The Lycurgan kernel decomposes into three readings of one referent. This one (sacral fidelity) supplies the legitimacy conditions whose underside the other two describe: the sacred claim is what makes adaptation covert and immutability costly. The readings are linked as a family rather than a hierarchy because none is empirically upstream of the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
