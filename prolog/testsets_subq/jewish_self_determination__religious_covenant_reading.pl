% ============================================================================
% CONSTRAINT STORY: jewish_self_determination__religious_covenant_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_jewish_self_determination__religious_covenant_reading, []).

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
 *   constraint_id: jewish_self_determination__religious_covenant_reading
 *   human_readable: Covenantal Title Claim to the Land (Religious-Zionist Reading)
 *   domain: political/religious/nationalism
 *
 * SUMMARY:
 *   This story models one reading of the Jewish self-determination kernel:
 *   the claim that the land is held by divine covenant, so that territorial
 *   sovereignty is a religious obligation independent of secular political
 *   frameworks. The reading rests on a textual covenant (Genesis, Leviticus,
 *   Deuteronomy) interpreted through rabbinic tradition, but it became a
 *   state-entangled constraint only in the twentieth century and reached its
 *   maximal political form after 1967. Within the covenant framework the
 *   claim functions as an absolute: non-negotiable, admitting no degrees of
 *   freedom for the believer, and not dependent on enforcement for its
 *   validity. Operationally it is a tangled rope: rabbinic authorities and
 *   state institutions jointly administer it, a religious-nationalist
 *   movement and settlement communities collect its gains, and Palestinian
 *   residents, refugees, and secular Jewish constituencies bear its costs.
 *   The metrics describe the operational constraint; they do not adjudicate
 *   the theological truth of the covenant, which the framework treats as a
 *   claim of the reading rather than a fact it can certify.
 *
 * KEY AGENTS:
 *   - rabbinic_land_authorities: custodial interpreters ([institutional]/[identity_locked]) - administer the covenant reading and its land rulings
 *   - israeli_state_institutions: enforcing authority ([institutional]/[constrained]) - entangles the religious claim with sovereign power
 *   - religious_zionist_movement: primary beneficiary ([organized]/[identity_locked]) - collects the political gains
 *   - settler_communities: beneficiary and cost-bearer ([organized]/[constrained]) - holds the land, bears the security risk
 *   - palestinian_residents: primary target ([powerless]/[trapped]) - bear the arrangement's costs under military administration
 *   - palestinian_refugees: excluded target ([powerless]/[trapped]) - displaced, with return foreclosed by the territorial logic
 *   - secular_jewish_constituencies: displaced framework ([organized]/[constrained]) - lose the negotiation space
 *   - international_legal_institutions: analytical observer ([institutional]/[analytical]) - adjudicate status without enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(jewish_self_determination__religious_covenant_reading, 0.68).
domain_priors:suppression_score(jewish_self_determination__religious_covenant_reading, 0.62).
domain_priors:theater_ratio(jewish_self_determination__religious_covenant_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(jewish_self_determination__religious_covenant_reading, extractiveness, 0.68).
narrative_ontology:constraint_metric(jewish_self_determination__religious_covenant_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(jewish_self_determination__religious_covenant_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(jewish_self_determination__religious_covenant_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(jewish_self_determination__religious_covenant_reading, resistance, 0.6).

% --- Constraint claim ---
narrative_ontology:constraint_claim(jewish_self_determination__religious_covenant_reading, tangled_rope).
narrative_ontology:human_readable(jewish_self_determination__religious_covenant_reading, "Covenantal Title Claim to the Land (Religious-Zionist Reading)").
narrative_ontology:topic_domain(jewish_self_determination__religious_covenant_reading, "political/religious/nationalism").

domain_priors:requires_active_enforcement(jewish_self_determination__religious_covenant_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(jewish_self_determination__religious_covenant_reading, '32d15f9e-d3f3-42e8-8ea2-68129a42d537').
narrative_ontology:cs_kernel_codification('32d15f9e-d3f3-42e8-8ea2-68129a42d537', fixed_text).
narrative_ontology:cs_authority_grounding('32d15f9e-d3f3-42e8-8ea2-68129a42d537', lineage).
narrative_ontology:cs_interpretation_layer_present('32d15f9e-d3f3-42e8-8ea2-68129a42d537').
narrative_ontology:cs_reading_relation('32d15f9e-d3f3-42e8-8ea2-68129a42d537', jewish_self_determination__liberal_nationalist_reading, influences).
narrative_ontology:cs_reading_relation('32d15f9e-d3f3-42e8-8ea2-68129a42d537', jewish_self_determination__indigenous_return_reading, coexists_with).
narrative_ontology:cs_reading_relation('32d15f9e-d3f3-42e8-8ea2-68129a42d537', jewish_self_determination__settler_colonial_reading, forecloses).
narrative_ontology:cs_reading_relation('32d15f9e-d3f3-42e8-8ea2-68129a42d537', jewish_self_determination__diasporist_reading, coexists_with).
narrative_ontology:cs_axiom('32d15f9e-d3f3-42e8-8ea2-68129a42d537', foundational, covenant_confers_title_independent_of_secular_frameworks).
narrative_ontology:cs_axiom_status(covenant_confers_title_independent_of_secular_frameworks, holdable).
narrative_ontology:cs_axiom_grounding('32d15f9e-d3f3-42e8-8ea2-68129a42d537', covenant_confers_title_independent_of_secular_frameworks, theological).
narrative_ontology:cs_axiom('32d15f9e-d3f3-42e8-8ea2-68129a42d537', foundational, territorial_sovereignty_is_religious_obligation).
narrative_ontology:cs_axiom_status(territorial_sovereignty_is_religious_obligation, holdable).
narrative_ontology:cs_axiom_grounding('32d15f9e-d3f3-42e8-8ea2-68129a42d537', territorial_sovereignty_is_religious_obligation, theological).
narrative_ontology:cs_axiom('32d15f9e-d3f3-42e8-8ea2-68129a42d537', secondary, secular_state_is_instrument_of_redemption).
narrative_ontology:cs_axiom_status(secular_state_is_instrument_of_redemption, holdable).
narrative_ontology:cs_axiom_grounding('32d15f9e-d3f3-42e8-8ea2-68129a42d537', secular_state_is_instrument_of_redemption, instrumental).
narrative_ontology:cs_reference_frame('32d15f9e-d3f3-42e8-8ea2-68129a42d537', covenantal_title_as_normative_basis).
narrative_ontology:cs_drift_state('32d15f9e-d3f3-42e8-8ea2-68129a42d537', contemporary_secular_sovereignty, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('32d15f9e-d3f3-42e8-8ea2-68129a42d537', '').
narrative_ontology:cs_kernel_id(jewish_self_determination__religious_covenant_reading, jewish_self_determination).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(jewish_self_determination__religious_covenant_reading, religious_zionist_movement).
narrative_ontology:constraint_beneficiary(jewish_self_determination__religious_covenant_reading, settler_communities).
narrative_ontology:constraint_victim(jewish_self_determination__religious_covenant_reading, palestinian_residents).
narrative_ontology:constraint_victim(jewish_self_determination__religious_covenant_reading, palestinian_refugees).
narrative_ontology:constraint_victim(jewish_self_determination__religious_covenant_reading, secular_jewish_constituencies).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(jewish_self_determination__religious_covenant_reading, settler_communities).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interpret the covenant's territorial clauses and issue rulings that bind religious-Zionist communities on settlement, land sale, and the status of the territories. Their authority rests on a chain of transmission rather than on state office, though state ministries often defer to them on land questions. They administer the interpretive framework through which others claim land; the covenant is not something they can leave without dissolving the basis of their authority.
narrative_ontology:constraint_stakeholder(jewish_self_determination__religious_covenant_reading, rabbinic_land_authorities, agenda_setter,
    institutional, generational, identity_locked, regional).

% Hold sovereign power over land allocation, military administration, planning permits, and settlement budgets. They are entangled with the covenant reading: coalition arithmetic gives religious parties leverage over territorial policy while the state's legal foundations remain secular and internationally facing. The state gains legitimacy and strategic depth from the covenant's political force and is also constrained by it, since withdrawal becomes politically costly.
narrative_ontology:constraint_stakeholder(jewish_self_determination__religious_covenant_reading, israeli_state_institutions, agenda_setter,
    institutional, generational, constrained, national).

% Collects the covenant reading's political gains: settlement institutions, education networks, party representation, and a growing share of the officer corps and civil service. Its adherents experience the constraint as obligation and meaning rather than as advantage. Exit would mean abandoning the redemptive interpretation of the state, which is fused with identity for the committed core.
narrative_ontology:constraint_stakeholder(jewish_self_determination__religious_covenant_reading, religious_zionist_movement, beneficiary,
    organized, generational, identity_locked, national).

% Hold land, housing, and municipal services in the territories, with state security, subsidies, and infrastructure flowing to them. They also bear real costs: military service, security risk, and legal contestation. Their presence is where the covenant reading becomes concrete on the ground, and it is what makes the displacement of Palestinian land measurably occur.
narrative_ontology:constraint_stakeholder(jewish_self_determination__religious_covenant_reading, settler_communities, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__religious_covenant_reading, settler_communities, payer).

% Live under military administration amid settlement expansion, with land, water, and movement controlled by an authority whose territorial claim treats their presence as a demographic and political problem rather than as a title held by them. They cannot easily leave (borders, permits, status) and cannot vote in the state that governs them. They bear the arrangement's costs most directly.
narrative_ontology:constraint_stakeholder(jewish_self_determination__religious_covenant_reading, palestinian_residents, payer,
    powerless, biographical, trapped, local).

% Were displaced in 1948 and 1967 and hold claims of return that the covenant reading's territorial logic forecloses. They are outside the decision structures entirely; their claims are treated as a demand to be negotiated (or not) rather than as a title to be weighed. Their exclusion is structural, not incidental.
narrative_ontology:constraint_stakeholder(jewish_self_determination__religious_covenant_reading, palestinian_refugees, payer,
    powerless, generational, trapped, regional).
narrative_ontology:stakeholder_secondary_role(jewish_self_determination__religious_covenant_reading, palestinian_refugees, excluded).

% Hold citizenship and political voice in the state, but the covenant reading's territorial obligation crowds out the secular negotiation framework through which they would trade land for peace. They can emigrate, yet the constraint shapes their polity whether they stay or leave. Many also benefit from the state's general goods, which is why the seat carries cost rather than outright opposition.
narrative_ontology:constraint_stakeholder(jewish_self_determination__religious_covenant_reading, secular_jewish_constituencies, payer,
    organized, biographical, constrained, national).

% Adjudicate the legal status of the territories through courts, treaty bodies, and UN agencies, treating the covenant claim as a religious belief rather than as a title under international law. They can issue opinions and name violations but cannot enforce, so their analysis supplies the outside view without altering the arrangement.
narrative_ontology:constraint_stakeholder(jewish_self_determination__religious_covenant_reading, international_legal_institutions, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(jewish_self_determination__religious_covenant_reading, religious_zionist_movement).
narrative_ontology:fixing_cost_class(jewish_self_determination__religious_covenant_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Sustains a dispersed people's collective identity, ritual continuity, and mutual obligation by grounding them in a shared covenant with a land, and supplies a redemptive framework that gives political action religious meaning.
% TRANSFER_FUNCTION: Moves land, water, and political authority from Palestinian residents and refugees to the settlement enterprise and the institutions of religious Zionism, and moves the legitimating basis of territorial policy from secular negotiation to religious obligation.
% ABSENT_VOICES: Palestinian refugees, who are outside the polity entirely; secular Jewish and diaspora constituencies whose negotiation framework is crowded out; and rabbinic voices that read the same covenant as conditional or as reserving sovereignty to the messianic era. They would argue for shared sovereignty, withdrawal, or a religious prohibition on the state; they are absent from the coalition structures that administer the claim.
% DISAPPEARANCE_RATIONALE: Without this reading, the settlement enterprise would lose its strongest ideological engine and its coalition leverage, and the rabbinic land institutions, religious-Zionist party system, and settlement budgets that depend on it would reorganize. The underlying conflict would not necessarily disappear, because security and nationalist readings would persist, but the specific arrangement would rearrange.
% FOUNDING_PROBLEM: Exile and dispersion left the Jewish people without a sovereign center or the ability to fulfill the commandments tied to the land; the covenant promised return, and its realization was held to be a religious obligation rather than a political option.
% FOUNDING_PROBLEM_CORROBORATION: Within the movement, rabbinic authorities attest that the redemptive problem is live and incomplete, treating the state as the beginning of redemption. Outside the beneficiary set, historians and the secular, diaspora, and Palestinian seats attest that the exilic problem was resolved by sovereignty decades ago and that the reading now functions to justify settlement expansion. No authority outside the movement treats the founding problem as still explaining the arrangement's persistence.
narrative_ontology:disappearance_verdict(jewish_self_determination__religious_covenant_reading, world_rearranges).
narrative_ontology:founding_problem_status(jewish_self_determination__religious_covenant_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(jewish_self_determination__religious_covenant_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(jewish_self_determination__religious_covenant_reading, 'none', 1).
narrative_ontology:epsilon_provenance(jewish_self_determination__religious_covenant_reading, 0.68, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(jewish_self_determination__religious_covenant_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(jewish_self_determination__religious_covenant_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(jewish_self_determination__religious_covenant_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness 0.68: the arrangement converts a theological claim into sovereign control of land and political authority. The transfer runs from Palestinian residents and refugees to the settlement enterprise and the movement that administers the claim, and it forecloses the secular negotiation framework through which territory would otherwise be traded. It is not scored higher because the covenant also delivers genuine coordination goods to its adherents (identity continuity, mutual obligation, communal meaning) and because the state's territorial policy has security and nationalist drivers that this reading does not own. Suppression 0.62: enforcement is real (military administration, permits, settler security, planning restrictions), but it is not total, and dissent inside the Jewish and Israeli publics is vocal; the covenant itself is not enforced against Jews by coercion. Theater 0.30: ritual declarations around the land are partly performative while the settlement machinery is functional, so the theater ratio stays moderate. Accessibility collapse 0.55: withdrawal, shared sovereignty, and secular negotiation are politically blocked rather than unthinkable. Resistance 0.60: opposition comes from Palestinians, from secular Jewish constituencies, and from diaspora and religious dissenters who read the same covenant differently. The measurement series run on one shared time grid (1967, 1977, 1990, 2000, 2012, 2026) so every metric is authored at every examined point.
 *
 * PERSPECTIVAL GAP:
 *   From the covenant seat the constraint is a given: obligation, not extraction, since the land is not the negotiator's to trade. From the Palestinian seat the same structure is a one-sided arrangement enforced by military administration, with theological language functioning as justification for dispossession. From the secular Jewish seat it is a constraint that captures the polity's decision space, narrowing electable policy. From the state's seat it is both asset (legitimacy, coalition stability, territorial depth) and liability (international isolation, demographic entrapment). The engine computes per-seat classifications from these structural positions; the authored claim does not adjudicate them.
 *
 * DIRECTIONALITY LOGIC:
 *   The religious-Zionist movement and settler communities are declared beneficiaries and sit toward the beneficiary end (low d): the arrangement subsidizes their project with land, budgets, and legitimacy. Palestinian residents and refugees are declared victims and sit toward the full-target end (high d), amplified by trapped exit. Secular Jewish constituencies are a specific kind of victim: citizens of the enforcing state who nevertheless lose the negotiation framework, so their d sits nearer the symmetric middle than the Palestinian seats'. The state and the rabbinate are agenda-setters, neither declared beneficiaries nor victims; their directionality falls to the derivation's default because they both enforce the claim and are shaped by it. gain_flow names the religious-Zionist movement because the constraint's political gains demonstrably accrue there, with settlement communities as the operative arm; fixing_cost is prohibitive because reversal would require de-legitimating a theological claim, dissolving a governing coalition, and undoing settlement facts, while the benefit of fixing is diffuse and deferred.
 *
 * MANDATROPHY ANALYSIS:
 *   The question is whether the covenant reading is a live coordination constraint or a mandatrophic shell whose founding problem (exile and powerlessness) was solved while the arrangement continues to extract. The framework does not answer this by assertion: the R5 check reads only the mismatch between founding_problem_status and disappearance_verdict, and here both are authored as contested (contested status, world_rearranges verdict), so no capture flag is claimed. Within the movement the problem is held live because redemption is incomplete; outside it the problem is held dead. Theater 0.30 and moderate accessibility collapse keep the constraint away from the inertial profile: it is actively maintained by beneficiaries who profit from it, which places it on the tangled-rope/snare side rather than the piton side.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_contest,
    'How does this reading''s beneficiary and victim structure change under the sibling readings of the same kernel?',
    'Compare the family members, which are joined by network.affects_constraints: the settler_colonial_reading assigns Palestinians as the principal victim class and holds the project to lack valid title; the indigenous_return_reading treats Jewish return as decolonization and denies the colonial framing; the liberal_nationalist_reading treats both peoples as national claimants with reciprocal rights; the diasporist_reading treats the state project itself as the constraint that endangers Jews.',
    'Under the settler_colonial reading, effective extractiveness rises and the beneficiary set narrows to the state and the settlement enterprise; under indigenous_return, it falls; under diasporist, the Jewish seats that this reading marks as beneficiaries become cost-bearers. The disagreement is located in the title question, not in the factual record of settlement.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_contest, conceptual, 'Committer structure: one reading of the jewish_self_determination kernel, with sibling readings reallocating the beneficiary and victim seats.').

omega_variable(
    divine_command_vs_political_administration,
    'Is the covenant claim an immutable given with no human degrees of freedom, or a politically administered arrangement with identifiable human beneficiaries?',
    'Within the framework the claim is non-negotiable by definition. From outside, observe that its scope, conditions, and political application are settled by human authorities (rabbinic rulings, coalition politics, settlement institutions), which implies administration rather than natural law.',
    'If it is a given, the measured extractiveness is a category error and the constraint is a fact of the world; if administered, the authored metrics stand and the beneficiaries are real.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(divine_command_vs_political_administration, conceptual, 'Natural-law status versus administered arrangement of the covenant claim.').

omega_variable(
    covenant_scope_and_conditionality,
    'What does the covenant cover, and is it conditional? Rabbinic traditions differ on whether the promise is unconditional title, conditional on observance, or a spiritual rather than territorial inheritance.',
    'Exegetical and historical comparison of textual sources (Genesis 15 and 17, Leviticus 26, Deuteronomy 30), Talmudic passages on dwelling in the land and on the oaths, and the range of rabbinic positions from Nahmanides to the Satmar Rebbe and Rav Kook.',
    'A conditional or spiritual reading shrinks the constraint''s spatial scope and changes the victim set; an unconditional title reading maximizes both.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(covenant_scope_and_conditionality, conceptual, 'The covenant''s scope and conditionality are interpretive rather than settled.').

omega_variable(
    gain_incidence,
    'Do the arrangement''s gains accrue to the religious-Zionist movement, to settlement communities, or to the state?',
    'Budgetary, land-registry, and institutional analysis of who receives settlement land, subsidies, and political authority.',
    'If the state captures most of the gains, gain_flow should name israeli_state_institutions and the constraint reads more as state legitimation; if the movement and settlers capture them, the authored gain_flow stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gain_incidence, empirical, 'Where the covenant-derived gains actually land.').

omega_variable(
    secular_framework_victim_status,
    'Can a framework for territorial negotiation be a victim, or must victims be agents?',
    'Model the framework''s holders as constituencies (authored as secular_jewish_constituencies) and compare whether their cost is better described as displacement or as harm.',
    'If only agents can be victims, the victim set shrinks to Palestinians and the secular constituencies become excluded or observer seats, lowering the authored extractiveness.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(secular_framework_victim_status, conceptual, 'Agent-hood of the displaced secular negotiation framework.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(jewish_self_determination__religious_covenant_reading, 1967, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(jewi_tr_t1967, jewish_self_determination__religious_covenant_reading, theater_ratio, 1967, 0.12).
narrative_ontology:measurement(jewi_tr_t1977, jewish_self_determination__religious_covenant_reading, theater_ratio, 1977, 0.16).
narrative_ontology:measurement(jewi_tr_t1990, jewish_self_determination__religious_covenant_reading, theater_ratio, 1990, 0.2).
narrative_ontology:measurement(jewi_tr_t2000, jewish_self_determination__religious_covenant_reading, theater_ratio, 2000, 0.24).
narrative_ontology:measurement(jewi_tr_t2012, jewish_self_determination__religious_covenant_reading, theater_ratio, 2012, 0.27).
narrative_ontology:measurement(jewi_tr_t2026, jewish_self_determination__religious_covenant_reading, theater_ratio, 2026, 0.3).

% Extraction over time
narrative_ontology:measurement(jewi_be_t1967, jewish_self_determination__religious_covenant_reading, base_extractiveness, 1967, 0.3).
narrative_ontology:measurement(jewi_be_t1977, jewish_self_determination__religious_covenant_reading, base_extractiveness, 1977, 0.42).
narrative_ontology:measurement(jewi_be_t1990, jewish_self_determination__religious_covenant_reading, base_extractiveness, 1990, 0.5).
narrative_ontology:measurement(jewi_be_t2000, jewish_self_determination__religious_covenant_reading, base_extractiveness, 2000, 0.56).
narrative_ontology:measurement(jewi_be_t2012, jewish_self_determination__religious_covenant_reading, base_extractiveness, 2012, 0.62).
narrative_ontology:measurement(jewi_be_t2026, jewish_self_determination__religious_covenant_reading, base_extractiveness, 2026, 0.68).

% Suppression requirement over time
narrative_ontology:measurement(jewi_su_t1967, jewish_self_determination__religious_covenant_reading, suppression_requirement, 1967, 0.3).
narrative_ontology:measurement(jewi_su_t1977, jewish_self_determination__religious_covenant_reading, suppression_requirement, 1977, 0.38).
narrative_ontology:measurement(jewi_su_t1990, jewish_self_determination__religious_covenant_reading, suppression_requirement, 1990, 0.46).
narrative_ontology:measurement(jewi_su_t2000, jewish_self_determination__religious_covenant_reading, suppression_requirement, 2000, 0.54).
narrative_ontology:measurement(jewi_su_t2012, jewish_self_determination__religious_covenant_reading, suppression_requirement, 2012, 0.58).
narrative_ontology:measurement(jewi_su_t2026, jewish_self_determination__religious_covenant_reading, suppression_requirement, 2026, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(jewish_self_determination__religious_covenant_reading, identity_coordination).
narrative_ontology:affects_constraint(jewish_self_determination__religious_covenant_reading, jewish_self_determination__liberal_nationalist_reading).
narrative_ontology:affects_constraint(jewish_self_determination__religious_covenant_reading, jewish_self_determination__indigenous_return_reading).
narrative_ontology:affects_constraint(jewish_self_determination__religious_covenant_reading, jewish_self_determination__settler_colonial_reading).
narrative_ontology:affects_constraint(jewish_self_determination__religious_covenant_reading, jewish_self_determination__diasporist_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the jewish_self_determination kernel. The family members share a kernel (a persisting commitment to Jewish self-determination) and instantiate different constraints, each with its own extractiveness, beneficiary set, and type. The readings are joined as separate stories rather than averaged into one, because averaging would let the observable change the measured extraction (epsilon-invariance).

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
