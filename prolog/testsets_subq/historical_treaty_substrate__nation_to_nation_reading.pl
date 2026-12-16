% ============================================================================
% CONSTRAINT STORY: historical_treaty_substrate__nation_to_nation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_historical_treaty_substrate__nation_to_nation_reading, []).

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
 *   constraint_id: historical_treaty_substrate__nation_to_nation_reading
 *   human_readable: Historical Treaty Substrate (Nation-to-Nation Reading)
 *   domain: legal_anthropology/indigenous_law/comparative_constitutional_theory
 *
 * SUMMARY:
 *   The historical treaty substrate is the body of agreements signed between
 *   Indigenous nations and settler states, together with the courts,
 *   statutes, and administrative apparatus that now interpret and implement
 *   them. This story is the nation-to-nation reading of that kernel: it holds
 *   that the treaties are international agreements between sovereign equals,
 *   that the consent of the Indigenous parties is ongoing rather than spent
 *   at signing, and that modern treaty law principles govern their
 *   construction. Under this reading, Indigenous nations are co-equal
 *   sovereigns whose consent is required for territorial changes, the settler
 *   state is constrained by obligations it did not unilaterally create, and
 *   resource authorizations granted without consent are treaty violations
 *   rather than exercises of sovereign discretion. The sibling readings of
 *   the same kernel (extinguishment, stewardship) instantiate different
 *   constraints and are authored as separate stories linked through network
 *   edges, not folded into this one.
 *
 * KEY AGENTS:
 *   - indigenous_treaty_nations: Primary target (organized/generational/constrained) - bear the loss of land base and jurisdiction while holding treaty rights
 *   - grassroots_land_defenders: Immediate-cost bearer (powerless/generational/trapped) - policed and enjoined, excluded from implementation tables
 *   - settler_state: Agenda setter and beneficiary (institutional/generational/constrained) - holds underlying title, authorizes extraction, defends tenures
 *   - domestic_courts: Agenda setter (institutional/generational/constrained) - interpret treaty meaning within one party's constitutional order
 *   - resource_extraction_industries: Beneficiary (powerful/biographical/mobile) - hold tenures premised on unconsented jurisdiction
 *   - settler_landholding_population: Diffuse beneficiary (moderate/biographical/mobile) - titles and institutions rest on the settlement
 *   - international_treaty_bodies: Excluded (institutional/generational/mobile) - issue non-binding findings outside the domestic conversation
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(historical_treaty_substrate__nation_to_nation_reading, 0.78).
domain_priors:suppression_score(historical_treaty_substrate__nation_to_nation_reading, 0.84).
domain_priors:theater_ratio(historical_treaty_substrate__nation_to_nation_reading, 0.52).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(historical_treaty_substrate__nation_to_nation_reading, extractiveness, 0.78).
narrative_ontology:constraint_metric(historical_treaty_substrate__nation_to_nation_reading, suppression_requirement, 0.84).
narrative_ontology:constraint_metric(historical_treaty_substrate__nation_to_nation_reading, theater_ratio, 0.52).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(historical_treaty_substrate__nation_to_nation_reading, accessibility_collapse, 0.58).
narrative_ontology:constraint_metric(historical_treaty_substrate__nation_to_nation_reading, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(historical_treaty_substrate__nation_to_nation_reading, tangled_rope).
narrative_ontology:human_readable(historical_treaty_substrate__nation_to_nation_reading, "Historical Treaty Substrate (Nation-to-Nation Reading)").
narrative_ontology:topic_domain(historical_treaty_substrate__nation_to_nation_reading, "legal_anthropology/indigenous_law/comparative_constitutional_theory").

domain_priors:requires_active_enforcement(historical_treaty_substrate__nation_to_nation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(historical_treaty_substrate__nation_to_nation_reading, 'eb2a0ec3-6041-4f8d-b074-40760eb2acc8').
narrative_ontology:cs_kernel_codification('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', fixed_text).
narrative_ontology:cs_authority_grounding('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', distributed).
narrative_ontology:cs_reading_relation('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', historical_treaty_substrate__extinguishment_reading, forecloses).
narrative_ontology:cs_reading_relation('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', historical_treaty_substrate__stewardship_reading, coexists_with).
narrative_ontology:cs_axiom('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', foundational, treaty_parties_retain_sovereign_consent_rights).
narrative_ontology:cs_axiom_status(treaty_parties_retain_sovereign_consent_rights, holdable).
narrative_ontology:cs_axiom_grounding('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', treaty_parties_retain_sovereign_consent_rights, deontological).
narrative_ontology:cs_axiom('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', foundational, treaty_obligations_bind_under_international_law).
narrative_ontology:cs_axiom_status(treaty_obligations_bind_under_international_law, holdable).
narrative_ontology:cs_axiom_grounding('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', treaty_obligations_bind_under_international_law, conventional).
narrative_ontology:cs_axiom('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', secondary, unilateral_resource_authorization_is_treaty_violation).
narrative_ontology:cs_axiom_status(unilateral_resource_authorization_is_treaty_violation, holdable).
narrative_ontology:cs_axiom_grounding('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', unilateral_resource_authorization_is_treaty_violation, instrumental).
narrative_ontology:cs_reference_frame('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', treaty_as_inter_national_compact).
narrative_ontology:cs_drift_state('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', contemporary_settler_state_consolidation, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('eb2a0ec3-6041-4f8d-b074-40760eb2acc8', '').
narrative_ontology:cs_kernel_id(historical_treaty_substrate__nation_to_nation_reading, historical_treaty_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__nation_to_nation_reading, settler_state).
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__nation_to_nation_reading, resource_extraction_industries).
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__nation_to_nation_reading, settler_landholding_population).
narrative_ontology:constraint_victim(historical_treaty_substrate__nation_to_nation_reading, indigenous_treaty_nations).
narrative_ontology:constraint_victim(historical_treaty_substrate__nation_to_nation_reading, grassroots_land_defenders).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Governments and citizens of nations that signed treaties with settler states, holding their own legal orders, citizenship, and treaty records. They receive annuities, services, and reserved rights, and they bear the loss of the land base and jurisdiction the agreements were meant to secure. They litigate, negotiate, and legislate inside the settler state's institutions; leaving the arrangement would mean abandoning the only legal basis for their land and governance claims, so exit is confined to contesting the relationship from within it.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__nation_to_nation_reading, indigenous_treaty_nations, payer,
    organized, generational, constrained, national).

% Oppose particular pipelines, logging blocks, mines, and developments on treaty territory through camps, blockades, and direct action. They face injunctions, police enforcement, and criminal charges, and they are usually absent from the negotiation tables where their nations' governments and the state settle implementation. They carry the immediate costs of enforcement without access to the compensation those tables distribute.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__nation_to_nation_reading, grassroots_land_defenders, payer,
    powerless, generational, trapped, local).

% Holds underlying title, legislates, grants resource tenures, and defends them in its own courts. It collects the land base and the revenues drawn from it, while its legitimacy rests on honoring the agreements it signed. It claims to recognize and affirm treaty rights and can justify their infringement; it cannot simply abandon the treaties without undermining the legal basis of its title.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__nation_to_nation_reading, settler_state, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(historical_treaty_substrate__nation_to_nation_reading, settler_state, beneficiary).

% Adjudicate treaty meaning inside the settler state's constitutional order. They have enforced treaty rights and the honour of the Crown, required consultation, and also construed treaties narrowly, presumed Crown sovereignty at contact, and permitted justified infringement. Their authority to interpret is itself contested by treaty nations, precisely because they are the institutions of one treaty party.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__nation_to_nation_reading, domestic_courts, agenda_setter,
    institutional, generational, constrained, national).

% Hold licenses, tenures, and permits granted and defended by the settler state. Their authorizations presume jurisdiction over territories where consent was never obtained, so they gain from the current administration of the treaty substrate. They can move capital elsewhere, and they lobby against any consent standard that would give treaty nations a veto.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__nation_to_nation_reading, resource_extraction_industries, beneficiary,
    powerful, biographical, mobile, regional).

% Own and occupy land and use public services secured by state title. Most take no direct part in treaty administration; their stake is diffuse, since their titles, municipalities, and infrastructure rest on the settlement the treaties formalized. Unlike the treaty nations, they can move, and their political power over treaty policy is intermittent rather than structural.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__nation_to_nation_reading, settler_landholding_population, beneficiary,
    moderate, biographical, mobile, national).

% UN treaty-monitoring bodies, special mechanisms on Indigenous rights, and regional human rights courts issue findings that treaty rights are being violated and that consent standards apply. Their views bind no domestic court, so they are heard without being seated in the negotiations or the adjudications that actually settle the claims.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__nation_to_nation_reading, international_treaty_bodies, excluded,
    institutional, generational, mobile, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(historical_treaty_substrate__nation_to_nation_reading, settler_state).
narrative_ontology:fixing_cost_class(historical_treaty_substrate__nation_to_nation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Structures coexistence between distinct polities over shared territory: it settles land use, peace, trade, services, and jurisdictional boundaries between Indigenous nations and the settler state, and it remains the standing framework within which both governments still negotiate and litigate.
% TRANSFER_FUNCTION: Moves jurisdiction over land and resources from Indigenous nations to the settler state and its grantees, and moves annuities, services, reserved rights, and limited self-government back to the treaty nations; in the contemporary period it also moves legitimacy toward the treaty nations' consent claims and attention from both parties toward negotiation tables.
% ABSENT_VOICES: Grassroots land defenders and future generations have no seat at the implementation tables; international treaty bodies are heard but not seated; and the oral understandings of the original signatories were excluded from the recorded meaning of the treaties for a century.
% DISAPPEARANCE_RATIONALE: The settler state's underlying title across most of its territory rests on the treaty substrate. If it vanished overnight, land titles, resource tenures, and the constitutional architecture built around treaty rights would have to be re-established from first principles, and the jurisdictional claims of the treaty nations would immediately reopen.
% FOUNDING_PROBLEM: How two or more polities can share a territory without either absorbing the other: how to establish peace, allocate land use, and keep government-to-government obligations alive across generations.
% FOUNDING_PROBLEM_CORROBORATION: The treaty nations' own governments and the oral record attest the problem as live, and external bodies (UN Indigenous-rights mechanisms, human rights committees, regional courts) corroborate from outside the benefiting parties. The settler state attests it as live in reconciliation rhetoric while its resource authorizations attest otherwise; treaty commission and tribunal reports by historians corroborate from outside the beneficiary set.
narrative_ontology:disappearance_verdict(historical_treaty_substrate__nation_to_nation_reading, world_rearranges).
narrative_ontology:founding_problem_status(historical_treaty_substrate__nation_to_nation_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(historical_treaty_substrate__nation_to_nation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(historical_treaty_substrate__nation_to_nation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(historical_treaty_substrate__nation_to_nation_reading, 0.78, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(historical_treaty_substrate__nation_to_nation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(historical_treaty_substrate__nation_to_nation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(historical_treaty_substrate__nation_to_nation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claimed type is tangled_rope: the treaty substrate performs a real coordination function (it structures coexistence between polities, funds services, and remains the framework both governments actually use) and simultaneously carries asymmetric extraction (the land base and jurisdiction it was meant to secure have been largely alienated, and the state's own courts can justify further infringement). Extractiveness is 0.78 because the consideration flowing to the treaty nations is modest relative to what has been taken and because consent is still not operational. Suppression is 0.84: persistence depends on injunctions, policing of blockades, and control of the forum in which treaty meaning is decided. Theater ratio is 0.52: ceremonies, commemoration, apologies, and reconciliation rhetoric now carry a large share of treaty activity while consent rights remain unrecognized. Accessibility collapse 0.58: litigation, negotiation, direct action, and international fora all remain open, but each is mediated by institutions the state controls. Resistance 0.72: treaty nations contest the arrangement continuously through courts, tables, and on the land. The measurement grid is indexed to 1950-2025 (time point 0 = 1950, 75 = 2025): extractiveness declines modestly as legal recognition grows, theater rises as recognition discourse substitutes for consent, and suppression traces a U-curve from overt administrative coercion through relaxation to re-hardening through injunctions and managed consultation.
 *
 * PERSPECTIVAL GAP:
 *   From the settler state's seat the substrate looks like a functioning governance arrangement it administers generously: services flow, courts protect rights, negotiations continue. From the treaty nations' seat the same structure converts sovereignty into services and adjudicates consent claims in the alleged violator's forum. The engine computes each seat's classification from the structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations (settler_state, resource_extraction_industries, settler_landholding_population) push those seats toward the beneficiary end of the directionality scale; victim declarations (indigenous_treaty_nations, grassroots_land_defenders) push those seats toward the target end. The settler state is dual-positioned: it administers the arrangement and collects from it, and its beneficiary declaration reflects the latter. Exit asymmetries widen the gap: industries and landholders are mobile, while treaty nations are generational and constrained and land defenders are trapped locally. Courts and international bodies carry no beneficiary or victim declaration, so their directionality falls to the engine's canonical fallback for their power atoms.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification prevents two opposite errors. Calling the substrate pure extraction would erase coordination the treaty nations themselves invoke: the treaties are the basis of their land and governance claims, and the relationship is still jointly used. Calling it pure coordination would erase the taking: the land base is gone and consent is not required. Tangled Rope holds both because the coordination and the extraction run through the same structure. The mandatrophy question is whether the coordination function has died, which would push the arrangement toward pure extraction or toward an inertia-maintained form. The rising theater ratio (0.18 to 0.52) is the drift signal: ritual and rhetorical maintenance growing relative to consent implementation, but not yet at the point where the function is mere performance.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'Is the historical treaty substrate a completed cession (extinguishment reading), an ongoing agreement between sovereigns (this reading), or a relational stewardship pact (stewardship reading)?',
    'Comparative interpretation of the treaty texts against the oral record and the subsequent conduct of both parties, adjudicated in a forum whose authority both parties accept rather than in one party''s domestic courts.',
    'Under the extinguishment reading the Indigenous nations leave the victim structure and epsilon falls toward the settler state''s coordination cost; under the stewardship reading sovereignty is retained but the obligation shifts from consent over territory to shared caretaking, changing who is coordinated rather than extracted from.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'The kernel is contested across three readings; this story authors only the nation-to-nation reading''s structural consequences.').

omega_variable(
    written_text_vs_oral_record,
    'Does the written treaty text or the oral understanding of the Indigenous signatories govern the agreement''s meaning?',
    'Treaty-history scholarship cross-checked against elders'' testimony, interpreters'' contemporaneous records, and the conduct of both parties in the first decades after signing.',
    'If the oral record governs, the cession language in the written texts is a translation artifact and the extraction measured against the nation-to-nation frame is higher than the text alone implies.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(written_text_vs_oral_record, empirical, 'Written text versus oral record as the source of treaty meaning.').

omega_variable(
    consent_standard_indeterminacy,
    'What satisfies ongoing consent: a veto over territorial changes, a consent-or-justify duty, or consultation and accommodation?',
    'Comparison of the treaty nations'' own constitutional processes with state practice under UNDRIP articles 19 and 32 and with the consent practices both parties used at signing.',
    'If consultation satisfies consent, epsilon falls substantially; if consent means a veto, nearly every contemporary resource authorization counts as a treaty violation and the suppression measure rises.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(consent_standard_indeterminacy, preference, 'The consent standard is under-determined between veto, consent-or-justify, and consultation.').

omega_variable(
    settler_population_seat_ambiguity,
    'Is the settler landholding population a beneficiary seat or a captured party of the treaty substrate?',
    'Distributional analysis of who holds the land base and receives resource rents, compared with the population''s actual political power over treaty policy.',
    'If the population is captured rather than benefiting, directionality for the moderate-power seat shifts toward the target end and the extraction appears more concentrated on the state and industry seats.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(settler_population_seat_ambiguity, empirical, 'Whether the settler population is a beneficiary seat or a captured party.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(historical_treaty_substrate__nation_to_nation_reading, 0, 75).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hist_tr_t0, historical_treaty_substrate__nation_to_nation_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(hist_tr_t15, historical_treaty_substrate__nation_to_nation_reading, theater_ratio, 15, 0.25).
narrative_ontology:measurement(hist_tr_t30, historical_treaty_substrate__nation_to_nation_reading, theater_ratio, 30, 0.34).
narrative_ontology:measurement(hist_tr_t45, historical_treaty_substrate__nation_to_nation_reading, theater_ratio, 45, 0.42).
narrative_ontology:measurement(hist_tr_t60, historical_treaty_substrate__nation_to_nation_reading, theater_ratio, 60, 0.48).
narrative_ontology:measurement(hist_tr_t75, historical_treaty_substrate__nation_to_nation_reading, theater_ratio, 75, 0.52).

% Extraction over time
narrative_ontology:measurement(hist_be_t0, historical_treaty_substrate__nation_to_nation_reading, base_extractiveness, 0, 0.88).
narrative_ontology:measurement(hist_be_t15, historical_treaty_substrate__nation_to_nation_reading, base_extractiveness, 15, 0.85).
narrative_ontology:measurement(hist_be_t30, historical_treaty_substrate__nation_to_nation_reading, base_extractiveness, 30, 0.81).
narrative_ontology:measurement(hist_be_t45, historical_treaty_substrate__nation_to_nation_reading, base_extractiveness, 45, 0.79).
narrative_ontology:measurement(hist_be_t60, historical_treaty_substrate__nation_to_nation_reading, base_extractiveness, 60, 0.78).
narrative_ontology:measurement(hist_be_t75, historical_treaty_substrate__nation_to_nation_reading, base_extractiveness, 75, 0.78).

% Suppression requirement over time
narrative_ontology:measurement(hist_su_t0, historical_treaty_substrate__nation_to_nation_reading, suppression_requirement, 0, 0.85).
narrative_ontology:measurement(hist_su_t15, historical_treaty_substrate__nation_to_nation_reading, suppression_requirement, 15, 0.72).
narrative_ontology:measurement(hist_su_t30, historical_treaty_substrate__nation_to_nation_reading, suppression_requirement, 30, 0.6).
narrative_ontology:measurement(hist_su_t45, historical_treaty_substrate__nation_to_nation_reading, suppression_requirement, 45, 0.55).
narrative_ontology:measurement(hist_su_t60, historical_treaty_substrate__nation_to_nation_reading, suppression_requirement, 60, 0.68).
narrative_ontology:measurement(hist_su_t75, historical_treaty_substrate__nation_to_nation_reading, suppression_requirement, 75, 0.84).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(historical_treaty_substrate__nation_to_nation_reading, resource_allocation).
narrative_ontology:affects_constraint(historical_treaty_substrate__nation_to_nation_reading, historical_treaty_substrate__extinguishment_reading).
narrative_ontology:affects_constraint(historical_treaty_substrate__nation_to_nation_reading, historical_treaty_substrate__stewardship_reading).

% DUAL FORMULATION NOTE:
% Constraint family for the historical treaty substrate. The three readings instantiate different constraints from the same kernel: extinguishment (cession complete), nation-to-nation (ongoing consent between sovereigns), stewardship (shared caretaking, no cession). They are linked rather than merged because their epsilon values and beneficiary structures differ: this reading keeps Indigenous nations as victims with retained sovereignty, extinguishment removes them from that structure, and stewardship retains sovereignty but shifts the obligation away from consent over territory.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
