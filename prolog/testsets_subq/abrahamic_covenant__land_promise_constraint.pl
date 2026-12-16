% ============================================================================
% CONSTRAINT STORY: abrahamic_covenant__land_promise_constraint
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-04
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_abrahamic_covenant__land_promise_constraint, []).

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
 *   constraint_id: abrahamic_covenant__land_promise_constraint
 *   human_readable: Covenant Land Grant as Territorial Title (Abrahamic Covenant, Land-Promise Reading)
 *   domain: religious/institutional/territorial
 *
 * SUMMARY:
 *   The land-promise constraint is the territorial clause of the Abrahamic
 *   covenant treated as a present title claim: Genesis grants Canaan to
 *   Abraham's seed, and this reading holds the grant operative for
 *   contemporary sovereignty rather than fulfilled in antiquity or suspended
 *   until a messianic age. The reading is internally divided over whether the
 *   grant is conditional on covenant fidelity, already realized, or ongoing
 *   and still expanding - a division that matters because conditionality
 *   would bound the title by covenant obligations (including the treatment of
 *   the stranger) while an unconditional reading bounds it by nothing.
 *   Structurally the constraint coordinates a dispersed people's identity -
 *   calendar, ethics, language, mutual aid - with remarkable durability, and
 *   simultaneously transfers land, water, and jurisdiction away from
 *   Palestinian holders under a title they cannot contest from within the
 *   framework. The enforcement apparatus (military administration, permits,
 *   settlement infrastructure, archaeological authority) is what makes the
 *   transfer persist, and the interpretive institutions that certify the
 *   title are divided. The metrics describe that dual operation; the claimed
 *   type is snare for the territorial-title constraint specifically.
 *
 * KEY AGENTS:
 *   - - israeli_state_territorial_authorities: Primary administrator and beneficiary (institutional/constrained) - converts covenant legitimacy into jurisdiction
 *   - - religious_zionist_settler_movement: Primary beneficiary (organized/identity_locked) - receives land and ideological authority
 *   - - rabbinic_land_promise_interpreters: Agenda setter (organized/constrained) - certifies or withholds legitimacy
 *   - - christian_zionist_advocacy_organizations: Beneficiary (powerful/mobile) - supplies diplomatic and financial amplification
 *   - - jewish_diaspora_communities: Beneficiary of identity coordination (moderate/mobile) - bears distal costs
 *   - - palestinian_refugee_descendants: Primary target (powerless/trapped) - bears dispossession without standing
 *   - - west_bank_palestinian_landholders: Target (powerless/constrained) - bears land and water transfer
 *   - - palestinian_national_leadership: Target and co-administrator (organized/constrained) - loses jurisdiction while policing
 *   - - haredi_non_zionist_communities: Excluded theological dissenter (moderate/constrained) - rejects the sovereign reading
 *   - - international_legal_and_humanitarian_bodies: Analytical observer (institutional/analytical) - adjudicates legitimacy without enforcement
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(abrahamic_covenant__land_promise_constraint, 0.82).
domain_priors:suppression_score(abrahamic_covenant__land_promise_constraint, 0.78).
domain_priors:theater_ratio(abrahamic_covenant__land_promise_constraint, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(abrahamic_covenant__land_promise_constraint, extractiveness, 0.82).
narrative_ontology:constraint_metric(abrahamic_covenant__land_promise_constraint, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(abrahamic_covenant__land_promise_constraint, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(abrahamic_covenant__land_promise_constraint, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(abrahamic_covenant__land_promise_constraint, resistance, 0.72).

% --- Constraint claim ---
narrative_ontology:constraint_claim(abrahamic_covenant__land_promise_constraint, snare).
narrative_ontology:human_readable(abrahamic_covenant__land_promise_constraint, "Covenant Land Grant as Territorial Title (Abrahamic Covenant, Land-Promise Reading)").
narrative_ontology:topic_domain(abrahamic_covenant__land_promise_constraint, "religious/institutional/territorial").

domain_priors:requires_active_enforcement(abrahamic_covenant__land_promise_constraint).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(abrahamic_covenant__land_promise_constraint, '893c1752-640a-4343-a4fe-f0449f492cbc').
narrative_ontology:cs_kernel_codification('893c1752-640a-4343-a4fe-f0449f492cbc', fixed_text).
narrative_ontology:cs_authority_grounding('893c1752-640a-4343-a4fe-f0449f492cbc', lineage).
narrative_ontology:cs_interpretation_layer_present('893c1752-640a-4343-a4fe-f0449f492cbc').
narrative_ontology:cs_reading_relation('893c1752-640a-4343-a4fe-f0449f492cbc', abrahamic_covenant__isaac_covenant_reading, influences).
narrative_ontology:cs_reading_relation('893c1752-640a-4343-a4fe-f0449f492cbc', abrahamic_covenant__ishmael_covenant_reading, coexists_with).
narrative_ontology:cs_axiom('893c1752-640a-4343-a4fe-f0449f492cbc', foundational, territorial_grant_is_operative_covenant_clause).
narrative_ontology:cs_axiom_status(territorial_grant_is_operative_covenant_clause, holdable).
narrative_ontology:cs_axiom_grounding('893c1752-640a-4343-a4fe-f0449f492cbc', territorial_grant_is_operative_covenant_clause, theological).
narrative_ontology:cs_axiom('893c1752-640a-4343-a4fe-f0449f492cbc', foundational, return_by_human_agency_is_theologically_permitted).
narrative_ontology:cs_axiom_status(return_by_human_agency_is_theologically_permitted, holdable).
narrative_ontology:cs_axiom_grounding('893c1752-640a-4343-a4fe-f0449f492cbc', return_by_human_agency_is_theologically_permitted, theological).
narrative_ontology:cs_axiom('893c1752-640a-4343-a4fe-f0449f492cbc', secondary, exilic_restraint_pending_messiah).
narrative_ontology:cs_axiom_status(exilic_restraint_pending_messiah, overridden).
narrative_ontology:cs_axiom_grounding('893c1752-640a-4343-a4fe-f0449f492cbc', exilic_restraint_pending_messiah, theological).
narrative_ontology:cs_reference_frame('893c1752-640a-4343-a4fe-f0449f492cbc', conditional_grant_held_in_trust).
narrative_ontology:cs_drift_state('893c1752-640a-4343-a4fe-f0449f492cbc', sovereign_state_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('893c1752-640a-4343-a4fe-f0449f492cbc', '').
narrative_ontology:cs_kernel_id(abrahamic_covenant__land_promise_constraint, abrahamic_covenant).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(abrahamic_covenant__land_promise_constraint, israeli_state_territorial_authorities).
narrative_ontology:constraint_beneficiary(abrahamic_covenant__land_promise_constraint, religious_zionist_settler_movement).
narrative_ontology:constraint_beneficiary(abrahamic_covenant__land_promise_constraint, christian_zionist_advocacy_organizations).
narrative_ontology:constraint_beneficiary(abrahamic_covenant__land_promise_constraint, jewish_diaspora_communities).
narrative_ontology:constraint_victim(abrahamic_covenant__land_promise_constraint, palestinian_refugee_descendants).
narrative_ontology:constraint_victim(abrahamic_covenant__land_promise_constraint, west_bank_palestinian_landholders).
narrative_ontology:constraint_victim(abrahamic_covenant__land_promise_constraint, palestinian_national_leadership).
narrative_ontology:constraint_vindicates(abrahamic_covenant__land_promise_constraint, covenantal_land_title_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers land allocation, planning permits, military law, water, and archaeological authority across the territories, and invokes covenant-derived title in coalition politics and diplomacy. It converts religious legitimacy into jurisdiction and collects strategic depth, water, and ideological mobilization, while bearing defense, legal, and diplomatic costs. Exit would mean repudiating a founding narrative that large domestic coalitions and allied movements treat as non-negotiable.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, israeli_state_territorial_authorities, agenda_setter,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(abrahamic_covenant__land_promise_constraint, israeli_state_territorial_authorities, beneficiary).

% Receives land allocations, housing and agricultural subsidies, municipal services, and religious prestige from the covenant reading, and supplies the ideological manpower that makes settlement politically durable. It frames residence as fulfillment rather than policy preference. Exit is construed as covenant abandonment, so the lock is ideological rather than economic: many members live modestly while the movement as a whole receives the territorial gains that the state apparatus converts into jurisdiction.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, religious_zionist_settler_movement, beneficiary,
    organized, generational, identity_locked, national).

% Rulings and responsa adjudicate what the covenant requires: whether the grant is conditional on observance, whether the secular state is the beginning of redemption or a usurpation, and whether non-Jews may hold the land. Their rulings supply or withhold legitimacy to the state and the settlement enterprise. They are divided among those who endorse the sovereign reading, those who hold the land in trust pending messianic fulfillment, and those who reject the state theologically, and their authority is contested by the state's own legal order.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, rabbinic_land_promise_interpreters, agenda_setter,
    organized, generational, constrained, national).

% Provide lobbying, pilgrimage tourism, media amplification, and donations, grounded in a theology in which the return to the land is a prerequisite for eschatological events. They collect eschatological meaning, institutional growth, and political influence from the arrangement without bearing its security costs. Their reading treats the promise as live prophecy, which reinforces the state's claim while assigning the ultimate beneficiary role to a different theological community.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, christian_zionist_advocacy_organizations, beneficiary,
    powerful, generational, mobile, global).

% Inherit the covenant's identity coordination - liturgy, calendar, ethics, Hebrew literacy, and mutual aid - which has sustained peoplehood across exile. They are also exposed to the arrangement's distal costs: antisemitic reprisal, internal moral division, and identification with a state they neither control nor uniformly endorse. Assimilation is a real exit that most decline, which makes their exit more available than their attachment suggests.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, jewish_diaspora_communities, beneficiary,
    moderate, generational, mobile, global).

% Hold recorded claims to villages and property lost in 1948-49 which the covenant-title framework treats as superseded by the grant. Live in camps and diaspora across several states, where return is conditioned on an agreement the land reading denies in principle. Their claim rests on residence, ownership, and international law rather than covenant, so they have no standing inside the framework that allocates the land. They bear the costs without access to the institutions that distribute them.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, palestinian_refugee_descendants, payer,
    powerless, generational, trapped, regional).

% Farm and hold land subject to settlement expansion, planning restrictions, permit denials, water allocation disparities, and settler violence. They must document continuous cultivation to retain title while the covenant reading treats underlying title as not theirs. Some work in settlement industrial zones or Israeli labor markets, which entangles them in the extraction they bear. Emigration is possible but means abandoning land, kin, and community.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, west_bank_palestinian_landholders, payer,
    powerless, biographical, constrained, local).

% Negotiates for a territorial unit but is administratively fragmented between Ramallah, Gaza (under Hamas since 2007), and diaspora institutions. Its claim invokes international law, UN resolutions, and residence rather than covenant, so it cannot contest the covenant reading on its own terms. It bears the loss of jurisdiction and land while administering a population whose security coordination with Israel is criticized by many of its own constituents; donor funding and public employment complicate its position.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, palestinian_national_leadership, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(abrahamic_covenant__land_promise_constraint, palestinian_national_leadership, agenda_setter).

% Reject or sharply limit the sovereign reading: some hold that return must await the Messiah and that a secular state is a human usurpation, while others treat the state instrumentally. They are demographically rising but marginal to the interpretive apparatus that deploys covenant title, and their military-service exemptions are a source of public contention. They would contest the theological premise if they sat in the room where it is used.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, haredi_non_zionist_communities, excluded,
    moderate, generational, constrained, national).

% Document and adjudicate the territorial arrangement through UN resolutions, ICJ advisory opinions, ICC proceedings, and humanitarian reporting. They treat the covenant as a religious claim outside their competence and evaluate conduct under the law of occupation and self-determination. They shape legitimacy but cannot enforce, and the state disputes their jurisdiction and impartiality while complying selectively.
narrative_ontology:constraint_stakeholder(abrahamic_covenant__land_promise_constraint, international_legal_and_humanitarian_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(abrahamic_covenant__land_promise_constraint, israeli_state_territorial_authorities).
narrative_ontology:fixing_cost_class(abrahamic_covenant__land_promise_constraint, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains a trans-generational identity, calendar, legal-ethical code, language, and mutual-aid network for a people that has repeatedly lost territory, coordinating continuity in exile and return without a single administrative center.
% TRANSFER_FUNCTION: Moves land, water, and jurisdictional authority from Palestinian residents and their descendants to Israeli state organs and settlement institutions, and moves interpretive authority (who may read the covenant for the community) from rabbinic courts toward state and movement institutions.
% ABSENT_VOICES: Palestinian refugees outside the territories who hold recorded claims but sit outside the negotiating table; haredi and diaspora dissenters inside the Jewish body politic who reject the sovereign reading; future generations of both peoples who inherit the arrangement without consent.
% DISAPPEARANCE_RATIONALE: If the covenant-derived title claim vanished overnight, the legitimacy vocabulary of settlement, the coalition structure supporting it, and much of the international legal framing would reorganize. Material drivers (security, demography, water, nationalism) would persist and re-articulate under other titles, but the allocation of the land and the identity of the claimants would change substantially.
% FOUNDING_PROBLEM: A landless, repeatedly dispersed people needed a durable title story and identity mechanism that could sustain return and continuity across exile, persecution, and the loss of sovereignty.
% FOUNDING_PROBLEM_CORROBORATION: Religious Zionist institutions and the state attest the problem is live and the return is its resolution; critical biblical historians outside the benefiting parties attest the promise as a compositional theological claim of the exilic and post-exilic period; Palestinian and Muslim authorities attest that the problem was solved by residence and self-determination rather than covenant title; international courts have examined the territorial application without endorsing the covenant premise.
narrative_ontology:disappearance_verdict(abrahamic_covenant__land_promise_constraint, world_rearranges).
narrative_ontology:founding_problem_status(abrahamic_covenant__land_promise_constraint, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(abrahamic_covenant__land_promise_constraint, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(abrahamic_covenant__land_promise_constraint, 'none', 1).
narrative_ontology:epsilon_provenance(abrahamic_covenant__land_promise_constraint, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(abrahamic_covenant__land_promise_constraint_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(abrahamic_covenant__land_promise_constraint, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(abrahamic_covenant__land_promise_constraint_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Metrics are authored independently of the claim. Extractiveness is high (0.62 in 1948 rising to 0.82 by 2026) because the covenant-title regime transfers land, water, and jurisdiction away from Palestinian holders and because the title claim is absolute in principle. Suppression is high (0.58 to 0.78) because persistence depends on military administration, permits, and movement restrictions rather than on the willing compliance of the governed. Theater is moderate (0.20 to 0.42): the liturgical and communal apparatus is genuine, but the share of activity devoted to ceremonial sovereignty claims and archaeological legitimation grows with the settlement project. Accessibility collapse (0.6) is moderate-high: negotiated alternatives narrowed over the interval but are not exhausted. Resistance (0.72) is substantial and comes from the paying population, international legal actors, and dissenters inside the beneficiary population. All three tracked metrics are authored on one shared time grid (1948, 1967, 1977, 1987, 1993, 2005, 2014, 2026) so no metric's end-state is substituted at earlier time points. I claim snare for the territorial-title constraint because the coordination story, though real, does not require the land transfer; the omega on separability records that this is contestable.
 *
 * PERSPECTIVAL GAP:
 *   From the state and movement seats the arrangement is return and defense: the covenant explains why the land is theirs and the security apparatus is a response to rejection. From the refugee and landholder seats the same structure is an enforced title claim that treats recorded ownership as subordinate, administered by institutions they cannot petition. Rabbinic and diaspora seats sit between and split internally: some read the state as redemption, some as premature, some as secular usurpation. The engine computes this divergence from the declared directions; the claim does not settle it.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations (state authorities, settler movement, Christian Zionist organizations, diaspora communities) put those seats near the beneficiary end (low d) with exit modulation: the diaspora has mobile exit and sits nearer the beneficiary pole than the settler movement, whose identity_lock would push it toward the target pole if it were a payer. Victim declarations (refugee descendants, West Bank landholders, national leadership) put those seats near the target end (high d): refugee descendants are trapped, which pushes d toward 1; landholders are constrained at local scope; the national leadership is constrained but organized, which moderates its d. The state's seat is genuinely dual (agenda_setter plus beneficiary) and its derived d should be low but not zero. No directionality overrides are authored: the override is keyed to a power atom, and 'organized' covers both the settler movement (beneficiary) and the national leadership (payer), so an override there would flatten exactly the asymmetry the story is about.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem - sustaining a people's identity and title across exile - is contested in status: the identity-coordination function remains live (liturgy, community, mutual aid), while the territorial-title function may have outlived the conditions that made it a survival mechanism and become an administered sovereignty project. Classification matters here: if the covenant's coordination and its territorial enforcement are separable (see omega), then the territorial constraint is snare-like and the identity coordination rope-like, and one label for both would misdescribe each. I did not declare the mandate dead, because the parties dispute whether the return resolved the founding problem or perpetuates it; the mismatch consumer should not read a dead-mandate flag from this story, though the possibility is recorded. The identity_coordination coordination type is declared deliberately: identity framing is a common cover story for extraction, so the authored coupling should be read against the declared extraction rather than excused by the complexity offset.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    grant_conditionality_under_determination,
    'Is the territorial grant conditional on covenant fidelity (Leviticus 26, Deuteronomy 28) or unconditional (the unilateral rite of Genesis 15)?',
    'Close reading of the covenant texts together with comparative ancient Near Eastern treaty forms, and the tradition''s own legal homilies on the grant - especially whether exile is treated as suspension of title or as punishment within it.',
    'If conditional, present title requires demonstrating fidelity and is bounded by covenant duties toward the stranger; if unconditional, title is independent of conduct and the extraction is unconstrained from within the reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(grant_conditionality_under_determination, conceptual, 'Whether the land grant carries conditions that bound the modern title claim.').

omega_variable(
    fulfillment_timing_dispute,
    'Is the promise fulfilled by contemporary sovereignty, ongoing and still expanding, or deferred to a messianic fulfillment that makes the current state theologically premature?',
    'Examine the rulings of the recognizing authorities on the status of the state (beginning of redemption, ordinary sovereignty, or rebellion) and the evidence they treat as fulfillment criteria.',
    'Affects whether the current state belongs in the beneficiary set at all, and therefore whether territorial expansion is continuous with the reading or a departure from it.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(fulfillment_timing_dispute, conceptual, 'Whether sovereignty closes, continues, or misses the promise.').

omega_variable(
    kernel_reading_position,
    'How would the classification change under sibling readings of the same Abrahamic covenant kernel?',
    'Compare this story with the sibling constraints abrahamic_covenant__isaac_covenant_reading and abrahamic_covenant__ishmael_covenant_reading: the former narrows the beneficiary set genealogically, the latter relocates or shares it with Muslim claimants.',
    'The metrics for the territorial operation would not change, but the beneficiary and victim sets would: the Isaac reading tightens exclusivity, while the Ishmael reading would contest the title and could move the Israeli state from beneficiary toward target of an alternative covenant claim.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'This is one reading of the abrahamic_covenant kernel; sibling readings change the beneficiary set, not this reading''s epsilon.').

omega_variable(
    coordination_extraction_separability,
    'Is the covenant''s identity-coordination function separable from its territorial enforcement?',
    'Compare covenant frameworks that retain liturgy and ethics but drop territorial title (exilic and non-Zionist religious communities) with the title-bearing framework: if identity coordination persists without the land transfer, the functions are separable.',
    'If separable, the territorial constraint is snare-like and part of the measured extraction is not the price of coordination; if inseparable, some extraction is the cost of maintaining the identity structure.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_separability, conceptual, 'Whether the religious coordination and the land transfer are structurally distinct.').

omega_variable(
    causal_attribution_of_dispossession,
    'How much of Palestinian dispossession is attributable to the covenant reading rather than to secular nationalism, security competition, and demography?',
    'Historical comparison of settlement and land transfer in periods when religious legitimation was central versus marginal (pre-1967 secular Labor Zionism versus post-1967 religious Zionist settlement), plus counterfactual analysis of a secular title regime.',
    'If the covenant reading is an amplifier rather than the generator, the effective extraction attributable to this constraint is lower than aggregate dispossession suggests, and the classification would shift toward the secular-nationalist constraint rather than this one.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(causal_attribution_of_dispossession, empirical, 'Causal share of the covenant reading in the material extraction.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(abrahamic_covenant__land_promise_constraint, 1948, 2026).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(abra_tr_t1948, abrahamic_covenant__land_promise_constraint, theater_ratio, 1948, 0.2).
narrative_ontology:measurement(abra_tr_t1967, abrahamic_covenant__land_promise_constraint, theater_ratio, 1967, 0.26).
narrative_ontology:measurement(abra_tr_t1977, abrahamic_covenant__land_promise_constraint, theater_ratio, 1977, 0.3).
narrative_ontology:measurement(abra_tr_t1987, abrahamic_covenant__land_promise_constraint, theater_ratio, 1987, 0.34).
narrative_ontology:measurement(abra_tr_t1993, abrahamic_covenant__land_promise_constraint, theater_ratio, 1993, 0.31).
narrative_ontology:measurement(abra_tr_t2005, abrahamic_covenant__land_promise_constraint, theater_ratio, 2005, 0.36).
narrative_ontology:measurement(abra_tr_t2014, abrahamic_covenant__land_promise_constraint, theater_ratio, 2014, 0.39).
narrative_ontology:measurement(abra_tr_t2026, abrahamic_covenant__land_promise_constraint, theater_ratio, 2026, 0.42).

% Extraction over time
narrative_ontology:measurement(abra_be_t1948, abrahamic_covenant__land_promise_constraint, base_extractiveness, 1948, 0.62).
narrative_ontology:measurement(abra_be_t1967, abrahamic_covenant__land_promise_constraint, base_extractiveness, 1967, 0.7).
narrative_ontology:measurement(abra_be_t1977, abrahamic_covenant__land_promise_constraint, base_extractiveness, 1977, 0.73).
narrative_ontology:measurement(abra_be_t1987, abrahamic_covenant__land_promise_constraint, base_extractiveness, 1987, 0.76).
narrative_ontology:measurement(abra_be_t1993, abrahamic_covenant__land_promise_constraint, base_extractiveness, 1993, 0.73).
narrative_ontology:measurement(abra_be_t2005, abrahamic_covenant__land_promise_constraint, base_extractiveness, 2005, 0.76).
narrative_ontology:measurement(abra_be_t2014, abrahamic_covenant__land_promise_constraint, base_extractiveness, 2014, 0.79).
narrative_ontology:measurement(abra_be_t2026, abrahamic_covenant__land_promise_constraint, base_extractiveness, 2026, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(abra_su_t1948, abrahamic_covenant__land_promise_constraint, suppression_requirement, 1948, 0.58).
narrative_ontology:measurement(abra_su_t1967, abrahamic_covenant__land_promise_constraint, suppression_requirement, 1967, 0.68).
narrative_ontology:measurement(abra_su_t1977, abrahamic_covenant__land_promise_constraint, suppression_requirement, 1977, 0.69).
narrative_ontology:measurement(abra_su_t1987, abrahamic_covenant__land_promise_constraint, suppression_requirement, 1987, 0.74).
narrative_ontology:measurement(abra_su_t1993, abrahamic_covenant__land_promise_constraint, suppression_requirement, 1993, 0.7).
narrative_ontology:measurement(abra_su_t2005, abrahamic_covenant__land_promise_constraint, suppression_requirement, 2005, 0.74).
narrative_ontology:measurement(abra_su_t2014, abrahamic_covenant__land_promise_constraint, suppression_requirement, 2014, 0.77).
narrative_ontology:measurement(abra_su_t2026, abrahamic_covenant__land_promise_constraint, suppression_requirement, 2026, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(abrahamic_covenant__land_promise_constraint, identity_coordination).
narrative_ontology:affects_constraint(abrahamic_covenant__land_promise_constraint, abrahamic_covenant__isaac_covenant_reading).
narrative_ontology:affects_constraint(abrahamic_covenant__land_promise_constraint, abrahamic_covenant__ishmael_covenant_reading).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the abrahamic_covenant kernel. This story is the territorial-clause reading; the sibling IDs follow the constraint_id__reading_id convention and should be retargeted at load time if the sibling files use different identifiers. The Isaac and Ishmael readings address the covenant's beneficiary set while this reading addresses its land grant - different epsilon values, different victim sets, same source text.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
