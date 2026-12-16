% ============================================================================
% CONSTRAINT STORY: historical_treaty_substrate__extinguishment_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_historical_treaty_substrate__extinguishment_reading, []).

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
    narrative_ontology:cs_created_at/2,
    narrative_ontology:epsilon_provenance/5,
    narrative_ontology:human_readable/2,
    narrative_ontology:topic_domain/2.

/* ==========================================================================
   1. NARRATIVE CONTEXT
   ========================================================================== */

/**
 * CONSTRAINT IDENTIFICATION
 *   constraint_id: historical_treaty_substrate__extinguishment_reading
 *   human_readable: Historical Treaties as Completed Property Transactions (Extinguishment Reading)
 *   domain: legal/indigenous/comparative_constitutional
 *
 * SUMMARY:
 *   The historical treaty substrate is a standing arrangement of treaty
 *   texts, council records, Crown undertakings, and administrative practice.
 *   This constraint instantiates the extinguishment_reading: the treaties are
 *   read as completed property transactions in which the Indigenous
 *   signatories ceded territorial sovereignty and received defined reserves,
 *   annuities, and specified rights. On this reading the Crown is the sole
 *   legitimate authority over the ceded territory, treaty nations are
 *   beneficiaries of narrow treaty entitlements held under Crown legislation,
 *   and provinces and resource industries rely on the certainty this
 *   produces. The Îµ referent is the standing arrangement as it operates,
 *   assessed by this reading's own lights: a genuine exchange whose
 *   administration has been uneven (reserve shortfalls, annuities fixed in
 *   the nineteenth century, wardship over reserve life) and whose obligations
 *   remain enforceable.
 *
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(historical_treaty_substrate__extinguishment_reading, 0.64).
domain_priors:suppression_score(historical_treaty_substrate__extinguishment_reading, 0.54).
domain_priors:theater_ratio(historical_treaty_substrate__extinguishment_reading, 0.46).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(historical_treaty_substrate__extinguishment_reading, extractiveness, 0.64).
narrative_ontology:constraint_metric(historical_treaty_substrate__extinguishment_reading, suppression_requirement, 0.54).
narrative_ontology:constraint_metric(historical_treaty_substrate__extinguishment_reading, theater_ratio, 0.46).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(historical_treaty_substrate__extinguishment_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(historical_treaty_substrate__extinguishment_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(historical_treaty_substrate__extinguishment_reading, tangled_rope).
narrative_ontology:human_readable(historical_treaty_substrate__extinguishment_reading, "Historical Treaties as Completed Property Transactions (Extinguishment Reading)").
narrative_ontology:topic_domain(historical_treaty_substrate__extinguishment_reading, "legal/indigenous/comparative_constitutional").

domain_priors:requires_active_enforcement(historical_treaty_substrate__extinguishment_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(historical_treaty_substrate__extinguishment_reading, 'bd82238f-45b9-445e-b782-3f87264ba01d').
narrative_ontology:cs_kernel_codification('bd82238f-45b9-445e-b782-3f87264ba01d', fixed_text).
narrative_ontology:cs_authority_grounding('bd82238f-45b9-445e-b782-3f87264ba01d', lineage).
narrative_ontology:cs_interpretation_layer_present('bd82238f-45b9-445e-b782-3f87264ba01d').
narrative_ontology:cs_reading_relation('bd82238f-45b9-445e-b782-3f87264ba01d', historical_treaty_substrate__stewardship_reading, forecloses).
narrative_ontology:cs_reading_relation('bd82238f-45b9-445e-b782-3f87264ba01d', historical_treaty_substrate__nation_to_nation_reading, coexists_with).
narrative_ontology:cs_axiom('bd82238f-45b9-445e-b782-3f87264ba01d', foundational, cession_clauses_transfer_underlying_title).
narrative_ontology:cs_axiom_status(cession_clauses_transfer_underlying_title, holdable).
narrative_ontology:cs_axiom_grounding('bd82238f-45b9-445e-b782-3f87264ba01d', cession_clauses_transfer_underlying_title, conventional).
narrative_ontology:cs_axiom('bd82238f-45b9-445e-b782-3f87264ba01d', foundational, reserve_and_annuity_package_is_full_consideration).
narrative_ontology:cs_axiom_status(reserve_and_annuity_package_is_full_consideration, holdable).
narrative_ontology:cs_axiom_grounding('bd82238f-45b9-445e-b782-3f87264ba01d', reserve_and_annuity_package_is_full_consideration, conventional).
narrative_ontology:cs_axiom('bd82238f-45b9-445e-b782-3f87264ba01d', secondary, treaty_extinguishes_all_aboriginal_rights).
narrative_ontology:cs_axiom_status(treaty_extinguishes_all_aboriginal_rights, overridden).
narrative_ontology:cs_axiom_grounding('bd82238f-45b9-445e-b782-3f87264ba01d', treaty_extinguishes_all_aboriginal_rights, conventional).
narrative_ontology:cs_created_at('bd82238f-45b9-445e-b782-3f87264ba01d', '').
narrative_ontology:cs_kernel_id(historical_treaty_substrate__extinguishment_reading, historical_treaty_substrate).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__extinguishment_reading, settler_crown_state).
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__extinguishment_reading, treaty_indigenous_nations).
narrative_ontology:constraint_beneficiary(historical_treaty_substrate__extinguishment_reading, provincial_resource_interests).
narrative_ontology:constraint_victim(historical_treaty_substrate__extinguishment_reading, off_reserve_and_landless_members).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(historical_treaty_substrate__extinguishment_reading, treaty_indigenous_nations).
narrative_ontology:constraint_vindicates(historical_treaty_substrate__extinguishment_reading, crown_underlying_title).
narrative_ontology:constraint_vindicates(historical_treaty_substrate__extinguishment_reading, treaty_as_completed_conveyance).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds underlying title to the ceded territory and administers the treaty relationship: it pays annuities, sets and surveys reserve boundaries, legislates membership and reserve land use, and defends the completed-transaction reading in court. The jurisdiction over the territory is what the treaties are said to have transferred to it. It gives little in the exchange and gains land and authority. Its options are wide: it can legislate, litigate, negotiate, or reinterpret at will.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__extinguishment_reading, settler_crown_state, agenda_setter,
    institutional, generational, arbitrage, national).
narrative_ontology:stakeholder_secondary_role(historical_treaty_substrate__extinguishment_reading, settler_crown_state, beneficiary).

% Signatory nations that hold reserve lands, annuities, and specified harvesting rights under the treaties. They collect these entitlements but live under Crown legislation governing the reserve land base, membership, and land use, and they must litigate or negotiate to enforce the treaty terms. Reserve lands are a small fraction of the territory their ancestors used; annuities are fixed amounts set in the nineteenth century. Leaving the framework would abandon the treaty rights that are the basis of their recognized status.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__extinguishment_reading, treaty_indigenous_nations, beneficiary,
    organized, generational, constrained, regional).
narrative_ontology:stakeholder_secondary_role(historical_treaty_substrate__extinguishment_reading, treaty_indigenous_nations, payer).

% Band members who do not live on reserve or who lack recognized membership under band codes. The treaty package delivers little to them: no practical share of reserve land, no annuity access, no harvesting rights where they live. They carry the costs of displacement and of the reserve system's administration without the narrow benefits that attach to reserve residence. Their options are membership claims, litigation, or leaving the treaty framework entirely.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__extinguishment_reading, off_reserve_and_landless_members, payer,
    powerless, biographical, trapped, local).

% Provinces and resource companies whose tenures, licences, and projects rest on Crown title flowing from the treaties. They benefit from the certainty the completed-transaction reading supplies, and they participate in consultation processes whose scope is set by the treaty rights that survive. Their capital can move elsewhere, but the resource value is fixed in the territory.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__extinguishment_reading, provincial_resource_interests, beneficiary,
    organized, biographical, mobile, regional).

% Courts and specific-claims processes that interpret the treaty texts: what the words meant, whether rights were infringed, whether the Crown's honour requires compensation. They affirm both Crown title and surviving treaty rights, and they treat the treaties as their own interpretive domain. They are not party to the exchange, but they set its meaning.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__extinguishment_reading, treaty_courts_and_claims_processes, observer,
    institutional, generational, analytical, national).

% Indigenous organizers and movements that reject the premise that sovereignty was ever legitimately transferred and demand return of the land base. They have no seat at the tables that administer the treaties, and their position cannot be processed as a treaty right. They would argue that the completed-transaction reading is a legal fiction, but they are outside the conversation that defines the treaty relationship.
narrative_ontology:constraint_stakeholder(historical_treaty_substrate__extinguishment_reading, land_back_movement, excluded,
    moderate, civilizational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(historical_treaty_substrate__extinguishment_reading, settler_crown_state).
narrative_ontology:fixing_cost_class(historical_treaty_substrate__extinguishment_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes a single jural order over territory with multiple claimants: it fixes who governs, defines a reserve land base and annuities for the Indigenous signatories, and lets settlers, provinces, and industries rely on stable tenure instead of open conflict.
% TRANSFER_FUNCTION: Moves territorial jurisdiction and the great majority of the land base from Indigenous nations to the Crown in exchange for defined reserves, annuities, and specified rights; downstream it moves resource rents from the Crown to provinces and industry.
% ABSENT_VOICES: Off-reserve and landless band members, women excluded from the treaty councils and later from band membership decisions, future generations who never consented, and unceded nations whose position is worsened by the legitimation of Crown title. The land-back movement argues the settlement is illegitimate but has no seat at the table.
% DISAPPEARANCE_RATIONALE: If the completed-transaction reading vanished overnight, underlying title, the reserve land base, provincial resource tenures, and annuity obligations would all be open to reallocation: treaty nations would return to the territorial jurisdiction conversation, provinces and industries would lose the certainty their tenures rest on, and the courts' interpretive monopoly would end.
% FOUNDING_PROBLEM: How to make a settler society possible on lands already inhabited, without open war, while giving the Indigenous signatories a defined land base, subsistence assurance, and a recognized relationship with the Crown.
% FOUNDING_PROBLEM_CORROBORATION: The Crown attests that the founding problem was solved and the relationship remains honourable. Outside the beneficiary set, treaty historians, the Royal Commission on Aboriginal Peoples, the Truth and Reconciliation Commission, and the UN Declaration on the Rights of Indigenous Peoples attest either that the problem was never the one named (the treaties were not sales) or that it is settled and the arrangement is now administrative rather than relational.
narrative_ontology:disappearance_verdict(historical_treaty_substrate__extinguishment_reading, world_rearranges).
narrative_ontology:founding_problem_status(historical_treaty_substrate__extinguishment_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(historical_treaty_substrate__extinguishment_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(historical_treaty_substrate__extinguishment_reading, 'none', 1).
narrative_ontology:epsilon_provenance(historical_treaty_substrate__extinguishment_reading, 0.64, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(historical_treaty_substrate__extinguishment_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(historical_treaty_substrate__extinguishment_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(historical_treaty_substrate__extinguishment_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness ends at 0.64, below its 0.74 peak, because the reading's own lights record a real but uneven exchange: reserve land shortfalls, frozen annuities, and Crown wardship are extraction; enforceable harvesting rights, reserve land, and the payments are the coordination side. Suppression tracks the enforcement arc rather than a static picture: 0.42 at the first numbered treaties, rising to 0.70 with the consolidated Indian Act (pass system, ceremony bans, residential school enforcement, enfranchisement pressure), then falling to 0.54 after the 1951 amendments, the 1960 franchise, and Sparrow-era recognition of treaty rights. Theater rises monotonically from 0.18 to 0.46 as annuity ceremonies and honour-of-the-Crown language persist while implementation of treaty promises lags. All three series share one six-point grid (0, 30, 60, 90, 120, 150) so no metric is silently backfilled at a time point it was not authored for. claimed_type is my own structural read, not the reading's self-description, and was not tuned against the metrics.
 *
 * PERSPECTIVAL GAP:
 *   The Crown seat sees a settled, honourable arrangement it administers and defends. The treaty-nation seat sees a bargain whose consideration was fixed in the nineteenth century and whose administration is legislated by the other party: a constrained beneficiary position that pays in jurisdiction and wardship. The off-reserve seat sees the system's costs without its narrow benefits. The industry seat sees certainty it did not create but relies on. The courts see interpretive authority. The engine should compute these seats differently because their power, exit, and beneficiary/payer positions differ, not because the object differs.
 *
 * DIRECTIONALITY LOGIC:
 *   The Crown is agenda setter and beneficiary: it holds title, gains jurisdiction, and has arbitrage-grade room, so d should sit near 0. Treaty nations collect narrow treaty rights but are constrained by Crown legislation and a small land base, so d should land nearer the middle rather than at the pure beneficiary end. Off-reserve and landless members bear costs with no share of the entitlements: d near 1. Resource interests are secondary beneficiaries with mobile capital: d low. The courts are analytical: neither collecting nor paying. The land-back movement is excluded from the conversation and rejects the framework, so its relationship is opposition rather than exit.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem of the numbered treaties was to secure a settler society on Indigenous lands with a defined Indigenous land base and a peaceable relationship. On this reading's account the tenure problem is solved while the relationship persists as administration. The R5 fields record the founding problem's status as contested rather than dead: the Crown says the relationship is live and honourable, while treaty nations and outside historians say the problem the treaties addressed (subsistence assurance, coexistence) is unsolved. contested x world_rearranges is not the capture signature (dead x world_rearranges), so no zombie flag is warranted. The analysis separates coordination (a real jural order distributing land and jurisdiction) from extraction (the asymmetry between land ceded and reserve base, plus wardship), which is why tangled_rope is claimed rather than pure extraction: if the treaty rights delivered nothing and the only function were confinement, the extraction reading would be stronger.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading (extinguishment_reading) of the historical_treaty_substrate kernel: where exactly do the readings diverge structurally, and what would a sibling reading change?',
    'Cross-reading comparison over the same kernel: the stewardship reading denies cession and would keep Indigenous nations in the territorial authority/beneficiary seat; the nation-to-nation reading relocates the agreement to an international-law frame requiring ongoing consent. This reading fixes the sovereignty transfer as consummated and reassigns the Indigenous parties to defined treaty rights.',
    'If the cession element is not established, this reading''s beneficiary/victim assignment inverts: Indigenous nations return to the territorial victim set and the Crown loses its beneficiary seat over unceded jurisdiction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'One reading of the historical_treaty_substrate kernel; sibling readings would relocate territorial authority and beneficiary status.').

omega_variable(
    cession_intent_ambiguity,
    'Did the treaty councils and texts intend a cession of territorial sovereignty, or a peace-and-alliance relationship with shared use?',
    'Primary-record comparison: the cede-release-surrender clauses against council minutes, interpreters'' records, and oral histories transmitted by the signatory nations, and against the peace-and-friendship language of the same instruments.',
    'If the record supports shared use rather than cession, the completed-transaction reading mischaracterizes the instrument and the measured extraction is higher than the reading claims; the Crown''s sole-authority seat would lose its basis.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(cession_intent_ambiguity, empirical, 'Whether the treaties actually ceded sovereignty or established a shared-use relationship.').

omega_variable(
    consideration_adequacy,
    'Do the reserves, annuities, and specified rights constitute adequate consideration for the ceded territory, even on the reading''s own contractarian terms?',
    'Accounting of the land base ceded against the reserve land delivered (documented shortfalls), the real value of annuities fixed in the 1870s, and the market value of resource revenues from the ceded territory.',
    'If consideration fails, the completed transaction converts into an extractive one on its own terms (failure of consideration), strengthening the payer seat and the case for renegotiation rather than extinguishment.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(consideration_adequacy, empirical, 'Whether the treaty consideration was adequate even under the completed-transaction reading.').

omega_variable(
    interpretive_authority_asymmetry,
    'Can a contract count as completed and consensual when one party''s courts are the sole authoritative interpreter of its terms?',
    'Comparative analysis of bilateral treaty interpretation in international and domestic fora, and whether any independent forum exists that both parties accept.',
    'If one-party interpretation is decisive, the arrangement is better modeled as enforced interpretation than as a completed exchange, raising effective extraction for the treaty-nation seat.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(interpretive_authority_asymmetry, conceptual, 'Whether one-party interpretive authority undermines the completed-transaction characterization.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(historical_treaty_substrate__extinguishment_reading, 0, 150).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(hist_tr_t0, historical_treaty_substrate__extinguishment_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(hist_tr_t30, historical_treaty_substrate__extinguishment_reading, theater_ratio, 30, 0.26).
narrative_ontology:measurement(hist_tr_t60, historical_treaty_substrate__extinguishment_reading, theater_ratio, 60, 0.34).
narrative_ontology:measurement(hist_tr_t90, historical_treaty_substrate__extinguishment_reading, theater_ratio, 90, 0.4).
narrative_ontology:measurement(hist_tr_t120, historical_treaty_substrate__extinguishment_reading, theater_ratio, 120, 0.43).
narrative_ontology:measurement(hist_tr_t150, historical_treaty_substrate__extinguishment_reading, theater_ratio, 150, 0.46).

% Extraction over time
narrative_ontology:measurement(hist_be_t0, historical_treaty_substrate__extinguishment_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(hist_be_t30, historical_treaty_substrate__extinguishment_reading, base_extractiveness, 30, 0.64).
narrative_ontology:measurement(hist_be_t60, historical_treaty_substrate__extinguishment_reading, base_extractiveness, 60, 0.72).
narrative_ontology:measurement(hist_be_t90, historical_treaty_substrate__extinguishment_reading, base_extractiveness, 90, 0.74).
narrative_ontology:measurement(hist_be_t120, historical_treaty_substrate__extinguishment_reading, base_extractiveness, 120, 0.68).
narrative_ontology:measurement(hist_be_t150, historical_treaty_substrate__extinguishment_reading, base_extractiveness, 150, 0.64).

% Suppression requirement over time
narrative_ontology:measurement(hist_su_t0, historical_treaty_substrate__extinguishment_reading, suppression_requirement, 0, 0.42).
narrative_ontology:measurement(hist_su_t30, historical_treaty_substrate__extinguishment_reading, suppression_requirement, 30, 0.58).
narrative_ontology:measurement(hist_su_t60, historical_treaty_substrate__extinguishment_reading, suppression_requirement, 60, 0.7).
narrative_ontology:measurement(hist_su_t90, historical_treaty_substrate__extinguishment_reading, suppression_requirement, 90, 0.68).
narrative_ontology:measurement(hist_su_t120, historical_treaty_substrate__extinguishment_reading, suppression_requirement, 120, 0.58).
narrative_ontology:measurement(hist_su_t150, historical_treaty_substrate__extinguishment_reading, suppression_requirement, 150, 0.54).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(historical_treaty_substrate__extinguishment_reading, resource_allocation).
narrative_ontology:affects_constraint(historical_treaty_substrate__extinguishment_reading, historical_treaty_substrate__stewardship_reading).
narrative_ontology:affects_constraint(historical_treaty_substrate__extinguishment_reading, historical_treaty_substrate__nation_to_nation_reading).

% DUAL FORMULATION NOTE:
% The historical_treaty_substrate kernel decomposes into three constraints by Îµ-invariance: the extinguishment reading (treaties as completed conveyances), the stewardship reading (relational pacts, no cession), and the nation-to-nation reading (international agreements, ongoing consent). The readings share the treaty texts as referent but differ in what the instrument is taken to have done, which changes beneficiary/victim structure and therefore Îµ; they are linked as a family rather than modeled as one story with an interpretive parameter. This reading influences the siblings because it is the established legal-doctrinal position their claims must be made against.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
