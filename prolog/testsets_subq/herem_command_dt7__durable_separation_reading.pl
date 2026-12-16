% ============================================================================
% CONSTRAINT STORY: herem_command_dt7__durable_separation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_herem_command_dt7__durable_separation_reading, []).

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
 *   constraint_id: herem_command_dt7__durable_separation_reading
 *   human_readable: Herem Separation Mandate (Durable Separation Reading)
 *   domain: religious/ethical/legal
 *
 * SUMMARY:
 *   Deuteronomy 7 authorizes the dispossession of the peoples of the land,
 *   forbids treaty and intermarriage with them, and grounds the prohibition
 *   in election and holiness. The durable_separation_reading takes this as a
 *   standing, trans-temporal mandate: the covenant community preserves its
 *   identity through bounded membership and categorical separation from
 *   designated outsiders, and the command's authority does not lapse with the
 *   settlement period. This story measures the reading's operation as a
 *   commitment system: a fixed text, a lineage-based interpretive authority,
 *   genuine coordination work (identity maintenance for a community without a
 *   state), and substantial asymmetric extraction from those it designates as
 *   contamination. The claim and the metrics are authored independently. The
 *   reading's own seat presents the mandate as an unchangeable divine given,
 *   while the descriptive metrics record active enforcement, named
 *   beneficiaries, and named targets; the divergence between the
 *   mountain-shaped self-presentation and the measured extraction is the
 *   datum, not an error to reconcile.
 *
 * KEY AGENTS:
 *   - levitical_priesthood: interpretive authority and institutional beneficiary (institutional/constrained) - administers the boundary and collects the cultic share
 *   - israelite_householders: beneficiary and bearer of military costs (organized/constrained) - receive land and captive labor, restricted in marriage
 *   - covenant_assembly_elders: agenda setter in adjudication and muster (organized/constrained)
 *   - canaanite_nations: primary target of the ban (organized/trapped) - dispossessed without standing
 *   - foreign_captive_women: target of the marriage prohibition (powerless/trapped) - expelled with their children
 *   - israelites_taking_foreign_wives: target of the intermarriage prohibition (moderate/constrained) - required to divorce
 *   - internal_apostates: target of the apostasy sanctions (powerless/trapped) - denounced by kin and executed
 *   - resident_aliens: excluded from covenant membership (powerless/constrained) - protected economically, barred from the boundary
 *   - comparative_ethics_scholarship: analytical observer (analytical/analytical)
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(herem_command_dt7__durable_separation_reading, 0.76).
domain_priors:suppression_score(herem_command_dt7__durable_separation_reading, 0.82).
domain_priors:theater_ratio(herem_command_dt7__durable_separation_reading, 0.44).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(herem_command_dt7__durable_separation_reading, extractiveness, 0.76).
narrative_ontology:constraint_metric(herem_command_dt7__durable_separation_reading, suppression_requirement, 0.82).
narrative_ontology:constraint_metric(herem_command_dt7__durable_separation_reading, theater_ratio, 0.44).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(herem_command_dt7__durable_separation_reading, accessibility_collapse, 0.72).
narrative_ontology:constraint_metric(herem_command_dt7__durable_separation_reading, resistance, 0.5).

% --- Constraint claim ---
narrative_ontology:constraint_claim(herem_command_dt7__durable_separation_reading, tangled_rope).
narrative_ontology:human_readable(herem_command_dt7__durable_separation_reading, "Herem Separation Mandate (Durable Separation Reading)").
narrative_ontology:topic_domain(herem_command_dt7__durable_separation_reading, "religious/ethical/legal").

domain_priors:requires_active_enforcement(herem_command_dt7__durable_separation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(herem_command_dt7__durable_separation_reading, '58348875-cf72-4379-a43d-8b9c22259f05').
narrative_ontology:cs_kernel_codification('58348875-cf72-4379-a43d-8b9c22259f05', fixed_text).
narrative_ontology:cs_authority_grounding('58348875-cf72-4379-a43d-8b9c22259f05', lineage).
narrative_ontology:cs_interpretation_layer_present('58348875-cf72-4379-a43d-8b9c22259f05').
narrative_ontology:cs_reading_relation('58348875-cf72-4379-a43d-8b9c22259f05', herem_command_dt7__contextual_supersession_reading, forecloses).
narrative_ontology:cs_reading_relation('58348875-cf72-4379-a43d-8b9c22259f05', herem_command_dt7__allegorical_displacement_reading, coexists_with).
narrative_ontology:cs_axiom('58348875-cf72-4379-a43d-8b9c22259f05', foundational, separation_mandate_binds_across_generations).
narrative_ontology:cs_axiom_status(separation_mandate_binds_across_generations, holdable).
narrative_ontology:cs_axiom_grounding('58348875-cf72-4379-a43d-8b9c22259f05', separation_mandate_binds_across_generations, theological).
narrative_ontology:cs_axiom('58348875-cf72-4379-a43d-8b9c22259f05', foundational, covenant_boundary_constitutes_covenant_identity).
narrative_ontology:cs_axiom_status(covenant_boundary_constitutes_covenant_identity, holdable).
narrative_ontology:cs_axiom_grounding('58348875-cf72-4379-a43d-8b9c22259f05', covenant_boundary_constitutes_covenant_identity, deontological).
narrative_ontology:cs_created_at('58348875-cf72-4379-a43d-8b9c22259f05', '').
narrative_ontology:cs_kernel_id(herem_command_dt7__durable_separation_reading, herem_command_dt7).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(herem_command_dt7__durable_separation_reading, levitical_priesthood).
narrative_ontology:constraint_beneficiary(herem_command_dt7__durable_separation_reading, israelite_householders).
narrative_ontology:constraint_victim(herem_command_dt7__durable_separation_reading, canaanite_nations).
narrative_ontology:constraint_victim(herem_command_dt7__durable_separation_reading, foreign_captive_women).
narrative_ontology:constraint_victim(herem_command_dt7__durable_separation_reading, israelites_taking_foreign_wives).
narrative_ontology:constraint_victim(herem_command_dt7__durable_separation_reading, internal_apostates).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(herem_command_dt7__durable_separation_reading, israelite_householders).
narrative_ontology:constraint_vindicates(herem_command_dt7__durable_separation_reading, divine_command_obedience).
narrative_ontology:constraint_vindicates(herem_command_dt7__durable_separation_reading, covenant_identity_preservation).
narrative_ontology:constraint_vindicates(herem_command_dt7__durable_separation_reading, categorical_separation_doctrine).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Interprets and administers the separation mandate: rules on who may marry, who is inside the camp, who must be expelled, and when the ban applies. Receives tithes, firstfruits, and sanctuary offerings, and its standing depends on the boundary remaining meaningful. Its own position is hereditary and inseparable from the mandate it administers, so leaving the role means leaving the authority that defines it.
narrative_ontology:constraint_stakeholder(herem_command_dt7__durable_separation_reading, levitical_priesthood, beneficiary,
    institutional, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(herem_command_dt7__durable_separation_reading, levitical_priesthood, agenda_setter).

% Free male heads of household in the covenant assembly. They receive allotments of land from the dispossessed peoples and claim the labor and reproductive capacity of captives. They also bear military service in the ban campaigns and the restriction on whom they may marry, and their standing in the assembly depends on maintaining the boundary they did not write.
narrative_ontology:constraint_stakeholder(herem_command_dt7__durable_separation_reading, israelite_householders, beneficiary,
    organized, biographical, constrained, local).
narrative_ontology:stakeholder_secondary_role(herem_command_dt7__durable_separation_reading, israelite_householders, payer).

% Elders and judges who hear cases, adjudicate accusations of apostasy, and muster the warriors. They administer the mandate but are bound by it: a misjudged acquittal exposes them to the same charge they are judging, and their authority rests on the text they apply rather than on any discretion over its terms.
narrative_ontology:constraint_stakeholder(herem_command_dt7__durable_separation_reading, covenant_assembly_elders, agenda_setter,
    organized, generational, constrained, local).

% The peoples of the land designated for the ban. Their cities, fields, and cult sites are the object of dispossession; no treaty, intermarriage, or coexistence is offered, and their survival depends on flight or on being absorbed into a subordinate position. They have no standing in the mandate's procedure and are described as a contamination risk rather than as parties.
narrative_ontology:constraint_stakeholder(herem_command_dt7__durable_separation_reading, canaanite_nations, payer,
    organized, generational, trapped, regional).

% Women taken in war or attached to households as foreign wives. Their marriages are annulled and their children are expelled with them; they cannot testify in their own case and their status is decided entirely by the men who adjudicate it. Exit means losing the household, the children's standing, and often residence.
narrative_ontology:constraint_stakeholder(herem_command_dt7__durable_separation_reading, foreign_captive_women, payer,
    powerless, biographical, trapped, local).

% Covenant members, including priests and officials, who contracted marriages with non-covenant women. Their marriage autonomy is removed: they are required to divorce, and refusal is treated as apostasy. Standing is restored only through compliance, and the cost falls on the whole household rather than on the individual alone.
narrative_ontology:constraint_stakeholder(herem_command_dt7__durable_separation_reading, israelites_taking_foreign_wives, payer,
    moderate, biographical, constrained, local).

% Covenant members who adopt outsider worship or openly dissent. The law obliges the nearest kin to denounce them and the assembly to execute them; there is no appeal, and flight is treated as confirmation of the charge. Their only exit is death or disappearance.
narrative_ontology:constraint_stakeholder(herem_command_dt7__durable_separation_reading, internal_apostates, payer,
    powerless, biographical, trapped, local).

% The ger living within the gates. They receive some legal protection and economic participation such as gleaning and the third-year tithe, but they are outside the covenant boundary, cannot marry into it, and their standing depends on the goodwill of the assembly they cannot address.
narrative_ontology:constraint_stakeholder(herem_command_dt7__durable_separation_reading, resident_aliens, excluded,
    powerless, biographical, constrained, local).

% Academic interpreters who reconstruct the mandate's historical setting, compare it with other ancient Near Eastern war and purity practices, and assess its reception. They neither collect from nor bear the mandate, but their classifications feed public and religious debate about how the text should be used.
narrative_ontology:constraint_stakeholder(herem_command_dt7__durable_separation_reading, comparative_ethics_scholarship, observer,
    analytical, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(herem_command_dt7__durable_separation_reading, levitical_priesthood).
narrative_ontology:fixing_cost_class(herem_command_dt7__durable_separation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Defines and maintains membership in a covenant community that has no state of its own: a shared rule of who is inside, who is outside, what obligations follow, and how disputes are adjudicated. It addresses the collective-action problem of sustaining a small community's distinct identity, internal trust, and mutual aid against assimilation into a dominant imperial culture.
% TRANSFER_FUNCTION: Moves land, labor, and reproductive capacity from designated outsiders to covenant households; moves interpretive authority and material support (tithes, firstfruits, offerings, judicial fees) from the assembly to the priesthood; and moves autonomy over marriage, worship, and residence from individuals to the boundary authorities.
% ABSENT_VOICES: The Canaanite nations, who have no standing in the mandate's procedure; captive women and foreign wives, who cannot testify in their own case; apostates, silenced by capital sanction and by the rule requiring kin to denounce them; and resident aliens, who live within the gates but cannot speak in the assembly. Their objection is not merely unheard but structurally disallowed by the mandate's own rules of standing.
% DISAPPEARANCE_RATIONALE: The community's boundary institutions, the priesthood's interpretive monopoly, the marriage and conversion rules, and the identity of those who hold the reading all depend on the mandate. Were it to vanish overnight, membership criteria would have to be reconstructed from other sources, the priesthood would lose its defining function, and households would lose the claim on land and status that the boundary secures.
% FOUNDING_PROBLEM: How does a small, often landless or exiled community preserve its identity, internal solidarity, and welfare obligations against assimilation into a dominant culture, without a state apparatus to enforce membership?
% FOUNDING_PROBLEM_CORROBORATION: The reading's advocates attest the problem from inside the covenant community and treat it as ongoing. Outside the beneficiary set, comparative sociology of diaspora and sectarian identity maintenance corroborates that some such coordination problem is real, while archaeological and epigraphic work on Israelite-Judean origins finds extensive cultural continuity with neighboring populations and no evidence of a wholesale herem conquest; inner-biblical voices (Ruth's Moabite ancestress, Deutero-Isaiah's universalism, Jonah, Ezra-Nehemiah's opponents) attest that the problem was disputed within the tradition itself. No attestation exists from the designated outsiders, who left none.
narrative_ontology:disappearance_verdict(herem_command_dt7__durable_separation_reading, world_rearranges).
narrative_ontology:founding_problem_status(herem_command_dt7__durable_separation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(herem_command_dt7__durable_separation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(herem_command_dt7__durable_separation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(herem_command_dt7__durable_separation_reading, 0.76, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(herem_command_dt7__durable_separation_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(herem_command_dt7__durable_separation_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(herem_command_dt7__durable_separation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness (0.76) is high because the mandate's demands are total: dispossession, capital sanctions for apostasy, and the removal of marriage autonomy. Suppression (0.82) is higher still because there is no licit exit from the covenant: departure is apostasy and apostasy is a capital offense, so the constraint governs by foreclosing alternatives rather than by preference. Theater (0.44) is moderate: boundary markers such as diet, dress, calendar, and purity do real identity work, but a growing share of activity is boundary display rather than the coordination the display is meant to serve. Accessibility collapse (0.72) records that once the mandate is understood, the alternatives it forbids are framed as impossible rather than merely prohibited. Resistance (0.50) records the real counter-pressure: intermarriage occurred repeatedly, prophets disputed the cult, and modern critique is substantial. The measurement series runs on one shared grid across the reception history: extractiveness and suppression peak at t=20 (post-exilic consolidation, when the community had a temple and a legal apparatus but no sovereignty), decline after the loss of jurisdiction (t=40, 60), bottom out under emancipation (t=80), and rise again at t=100 as the reading is reasserted within bounded communities and in public political theology even where legal enforcement is absent.
 *
 * PERSPECTIVAL GAP:
 *   From the priesthood's seat the mandate is a trust: the boundary protects the community and the cultic share is the cost of maintaining it. From the householder's seat it is inheritance and obligation at once: land and status in exchange for military service and restricted marriage. From the foreign wife's seat it is the annulment of her marriage and the expulsion of her children, with no standing to contest the judgment. From the apostate's seat it is the family table turned into a tribunal. From the Canaanite's seat it is dispossession and death under a claim of contamination. These differences follow from power and exit, and the engine computes them per seat rather than averaging them into one perspective.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are the levitical priesthood and the Israelite householders, who collect interpretive authority, material support, land, labor, and reproductive access. Targets are the Canaanite nations, foreign captive women, intermarrying Israelites, and internal apostates, whose marriage, worship, residence, and life are held at the boundary authorities' discretion. Resident aliens sit in exclusion rather than in either group: they receive limited protection but no standing. The asymmetry is structural rather than incidental - the same rule that protects insiders by excluding outsiders requires the outsiders' exclusion to be enforceable, which is what the suppression and enforcement metrics record.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification keeps two errors apart. Reading the mandate as pure extraction would discard the real coordination work: bounded communities genuinely do sustain trust, welfare, and identity without a state, and members genuinely benefit. Reading it as pure coordination would discard the extraction: the ban authorizes dispossession and killing, the marriage rules remove individual autonomy, and the apostasy sanctions turn kin into informers. Tangled rope names the hybrid: the same boundary that coordinates also extracts, and the extraction requires active enforcement because exits such as assimilation, intermarriage, and apostasy remain available and attractive. The mandatrophy question is deliberately unresolved: founding_problem_status is contested, so the mismatch consumer does not fire a capture flag, which is correct - whether the mandate has outlived its problem is precisely what the readings disagree about.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where does the durable_separation_reading locate the disagreement within the herem_command_dt7 kernel?',
    'Compare the readings'' treatment of the mandate''s temporal scope and of the referent of the nations: durable separation reads the command as a standing mandate whose object is any contaminating outsider; contextual supersession reads it as bounded to the settlement period; allegorical displacement reads the nations as figures for interior vice.',
    'Temporal-scope resolution changes whether the constraint carries a sunset or persists as a standing identity structure; referent resolution changes the victim set from ethnic outsiders to interior dispositions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Location of the kernel disagreement: temporal scope and referent of the herem command.').

omega_variable(
    sibling_reading_structural_delta,
    'What would change structurally if the kernel were instantiated as contextual_supersession_reading or allegorical_displacement_reading instead of durable_separation_reading?',
    'Author the sibling stories and compare their base properties: victim sets, sunset clauses, enforcement requirements, and extractiveness.',
    'Under contextual supersession the constraint acquires a sunset clause and its present-tense extractiveness collapses toward the historical record; under allegorical displacement the victim set shifts to interior dispositions and the war-ban enforcement disappears, lowering suppression.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sibling_reading_structural_delta, conceptual, 'Structural delta a sibling reading would produce.').

omega_variable(
    mandate_naturalness,
    'Is the separation mandate a timeless divine given, as the reading holds, or a human-instituted covenant policy reflecting ancient Near Eastern boundary practices?',
    'Comparative ancient Near Eastern law and war inscriptions, redaction-critical dating of Deuteronomy 7, and the archaeology of Israelite-Judean origins.',
    'If constructed, the constraint is a human commitment system whose persistence requires enforcement and whose unchangeable-mandate self-presentation is a false summit; if genuinely given, the natural-law classification stands.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(mandate_naturalness, empirical, 'Divine mandate versus human covenant policy.').

omega_variable(
    herem_historicity,
    'Were the herem campaigns carried out as described, or are the accounts Deuteronomistic ideology retrojected onto the settlement period?',
    'Archaeological survey of destruction layers at the relevant sites, plus epigraphic and demographic evidence of Israelite-Judean continuity with Canaanite populations.',
    'If largely ideological, the material extraction from the Canaanite nations was smaller than the text demands, though the mandate''s normative force and its later application stand; if executed, the magnitude of the victim set is as described.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(herem_historicity, empirical, 'Historicity of the herem campaigns.').

omega_variable(
    coordination_extraction_boundary,
    'Is categorical separation structurally necessary for the community''s survival, or is the coordination function separable from the extraction it carries?',
    'Compare community-survival outcomes across bounded and assimilating communities, and identify which functions (identity, solidarity, welfare) actually require exclusion.',
    'If separable, the exclusion is extraction riding on a genuine coordination function; if inseparable, part of the measured extraction is the price of the coordination itself.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(coordination_extraction_boundary, conceptual, 'Whether separation''s coordination and extraction components are separable.').

omega_variable(
    collective_identity_justification,
    'Can a collective identity claim justify coercion over individuals, and at what threshold?',
    'Normative inquiry rather than empirical test; the answer depends on the weight assigned to collective continuity relative to individual autonomy.',
    'Determines whether the constraint counts as a defensible coordination mechanism or as extraction regardless of its identity function.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(collective_identity_justification, preference, 'Normative threshold for collective identity claims over individuals.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(herem_command_dt7__durable_separation_reading, 0, 100).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(here_tr_t0, herem_command_dt7__durable_separation_reading, theater_ratio, 0, 0.16).
narrative_ontology:measurement(here_tr_t20, herem_command_dt7__durable_separation_reading, theater_ratio, 20, 0.22).
narrative_ontology:measurement(here_tr_t40, herem_command_dt7__durable_separation_reading, theater_ratio, 40, 0.3).
narrative_ontology:measurement(here_tr_t60, herem_command_dt7__durable_separation_reading, theater_ratio, 60, 0.36).
narrative_ontology:measurement(here_tr_t80, herem_command_dt7__durable_separation_reading, theater_ratio, 80, 0.4).
narrative_ontology:measurement(here_tr_t100, herem_command_dt7__durable_separation_reading, theater_ratio, 100, 0.44).

% Extraction over time
narrative_ontology:measurement(here_be_t0, herem_command_dt7__durable_separation_reading, base_extractiveness, 0, 0.7).
narrative_ontology:measurement(here_be_t20, herem_command_dt7__durable_separation_reading, base_extractiveness, 20, 0.8).
narrative_ontology:measurement(here_be_t40, herem_command_dt7__durable_separation_reading, base_extractiveness, 40, 0.74).
narrative_ontology:measurement(here_be_t60, herem_command_dt7__durable_separation_reading, base_extractiveness, 60, 0.72).
narrative_ontology:measurement(here_be_t80, herem_command_dt7__durable_separation_reading, base_extractiveness, 80, 0.66).
narrative_ontology:measurement(here_be_t100, herem_command_dt7__durable_separation_reading, base_extractiveness, 100, 0.76).

% Suppression requirement over time
narrative_ontology:measurement(here_su_t0, herem_command_dt7__durable_separation_reading, suppression_requirement, 0, 0.72).
narrative_ontology:measurement(here_su_t20, herem_command_dt7__durable_separation_reading, suppression_requirement, 20, 0.88).
narrative_ontology:measurement(here_su_t40, herem_command_dt7__durable_separation_reading, suppression_requirement, 40, 0.8).
narrative_ontology:measurement(here_su_t60, herem_command_dt7__durable_separation_reading, suppression_requirement, 60, 0.76).
narrative_ontology:measurement(here_su_t80, herem_command_dt7__durable_separation_reading, suppression_requirement, 80, 0.62).
narrative_ontology:measurement(here_su_t100, herem_command_dt7__durable_separation_reading, suppression_requirement, 100, 0.82).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(herem_command_dt7__durable_separation_reading, identity_coordination).
narrative_ontology:affects_constraint(herem_command_dt7__durable_separation_reading, herem_command_dt7__contextual_supersession_reading).
narrative_ontology:affects_constraint(herem_command_dt7__durable_separation_reading, herem_command_dt7__allegorical_displacement_reading).

% DUAL FORMULATION NOTE:
% One reading of the herem_command_dt7 kernel. This story instantiates durable_separation (the mandate as a standing identity boundary); sibling stories instantiate contextual_supersession (historically bounded, superseded) and allegorical_displacement (typological referent). The readings share a kernel text but differ in extractiveness, victim set, enforcement requirement, and sunset status, so they are separate constraints linked here rather than one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
