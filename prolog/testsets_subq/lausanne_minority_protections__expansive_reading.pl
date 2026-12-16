% ============================================================================
% CONSTRAINT STORY: lausanne_minority_protections__expansive_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_lausanne_minority_protections__expansive_reading, []).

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
 *   constraint_id: lausanne_minority_protections__expansive_reading
 *   human_readable: Lausanne Minority Protection Regime (Expansive Reading)
 *   domain: international_law/religious_governance/minority_rights
 *
 * SUMMARY:
 *   The Lausanne settlement of 1923 fixed the legal status of the non-Muslim
 *   communities remaining in the Turkish Republic, and its Articles 37 to 45
 *   promised these minorities full protection of their religious
 *   establishments, all permission necessary for religious and charitable
 *   institutions, and equality before the law. This story is the expansive
 *   reading of that commitment: the protections preserve the functional
 *   continuity of pre-1923 corporate religious governance, including
 *   institutional self-administration, communal property, and clergy
 *   formation in theological schools. On the ground the arrangement is
 *   administered by the Turkish state's foundations authority, religious
 *   affairs directorate, courts, and citizenship rules. The minority
 *   institutions live inside that administration, dependent on treaty
 *   compliance for their legal standing while the state's apparatus controls
 *   property registration, clerical appointments, and educational permission.
 *   The Halki Theological School has been closed since 1971; the Ecumenical
 *   Patriarchate must elect Turkish citizens as metropolitans; foundation
 *   properties were lost under the 1936 declaration regime and partially
 *   restored after 2011; the Greek community has shrunk from over a hundred
 *   thousand to a few thousand. The arrangement is therefore modeled as a
 *   hybrid: a genuine coordination function, corporate legal personality and
 *   worship protection for religious pluralism, fused with asymmetric
 *   administrative transfer, actively enforced, the minorities bearing the
 *   costs while the state captures control and property.
 *
 * KEY AGENTS:
 *   - - turkey_state_administration: agenda setter and beneficiary (institutional/arbitrage) â administers the treaty's guarantees and captures control and property
 *   - - greek_orthodox_patriarchate: primary target (organized/identity_locked) â bears clergy and property restrictions
 *   - - armenian_patriarchate_community: target (organized/constrained) â same foundation regime, smaller base
 *   - - minority_foundation_trustees: target (moderate/constrained) â carry the property supervision burden
 *   - - clergy_candidates: target (powerless/constrained) â cannot train in Turkey
 *   - - jewish_community_hahambasi: beneficiary and secondary target (moderate/constrained) â protected worship, shared foundation regime
 *   - - treaty_signatory_diplomats: analytical observer (organized/analytical) â diplomatic channel
 *   - - european_court_of_human_rights: analytical observer (institutional/analytical) â property and religious-freedom adjudication
 *   - - expelled_greek_citizens: excluded (powerless/trapped) â expelled after 1964, no standing
 *   - - alevi_communities: excluded (organized/constrained) â outside the Lausanne framework entirely
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(lausanne_minority_protections__expansive_reading, 0.52).
domain_priors:suppression_score(lausanne_minority_protections__expansive_reading, 0.6).
domain_priors:theater_ratio(lausanne_minority_protections__expansive_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(lausanne_minority_protections__expansive_reading, extractiveness, 0.52).
narrative_ontology:constraint_metric(lausanne_minority_protections__expansive_reading, suppression_requirement, 0.6).
narrative_ontology:constraint_metric(lausanne_minority_protections__expansive_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(lausanne_minority_protections__expansive_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(lausanne_minority_protections__expansive_reading, resistance, 0.55).

% --- Constraint claim ---
narrative_ontology:constraint_claim(lausanne_minority_protections__expansive_reading, tangled_rope).
narrative_ontology:human_readable(lausanne_minority_protections__expansive_reading, "Lausanne Minority Protection Regime (Expansive Reading)").
narrative_ontology:topic_domain(lausanne_minority_protections__expansive_reading, "international_law/religious_governance/minority_rights").

domain_priors:requires_active_enforcement(lausanne_minority_protections__expansive_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(lausanne_minority_protections__expansive_reading, '68869f34-7eff-4af7-b40f-43c48b30e047').
narrative_ontology:cs_kernel_codification('68869f34-7eff-4af7-b40f-43c48b30e047', fixed_text).
narrative_ontology:cs_authority_grounding('68869f34-7eff-4af7-b40f-43c48b30e047', distributed).
narrative_ontology:cs_reading_relation('68869f34-7eff-4af7-b40f-43c48b30e047', lausanne_minority_protections__restrictive_reading, forecloses).
narrative_ontology:cs_reading_relation('68869f34-7eff-4af7-b40f-43c48b30e047', lausanne_minority_protections__guarantor_reading, coexists_with).
narrative_ontology:cs_axiom('68869f34-7eff-4af7-b40f-43c48b30e047', foundational, institutional_self_administration_within_treaty_scope).
narrative_ontology:cs_axiom_status(institutional_self_administration_within_treaty_scope, holdable).
narrative_ontology:cs_axiom_grounding('68869f34-7eff-4af7-b40f-43c48b30e047', institutional_self_administration_within_treaty_scope, conventional).
narrative_ontology:cs_axiom('68869f34-7eff-4af7-b40f-43c48b30e047', foundational, clergy_formation_integral_to_religious_freedom).
narrative_ontology:cs_axiom_status(clergy_formation_integral_to_religious_freedom, holdable).
narrative_ontology:cs_axiom_grounding('68869f34-7eff-4af7-b40f-43c48b30e047', clergy_formation_integral_to_religious_freedom, deontological).
narrative_ontology:cs_axiom('68869f34-7eff-4af7-b40f-43c48b30e047', secondary, foundation_property_protected_against_confiscation).
narrative_ontology:cs_axiom_status(foundation_property_protected_against_confiscation, holdable).
narrative_ontology:cs_axiom_grounding('68869f34-7eff-4af7-b40f-43c48b30e047', foundation_property_protected_against_confiscation, conventional).
narrative_ontology:cs_reference_frame('68869f34-7eff-4af7-b40f-43c48b30e047', pre_1923_corporate_governance_continuity).
narrative_ontology:cs_drift_state('68869f34-7eff-4af7-b40f-43c48b30e047', centenary_administration_era, gap(practice_drift, substantial, false)).
narrative_ontology:cs_created_at('68869f34-7eff-4af7-b40f-43c48b30e047', '').
narrative_ontology:cs_kernel_id(lausanne_minority_protections__expansive_reading, lausanne_minority_protections).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(lausanne_minority_protections__expansive_reading, turkey_state_administration).
narrative_ontology:constraint_beneficiary(lausanne_minority_protections__expansive_reading, jewish_community_hahambasi).
narrative_ontology:constraint_victim(lausanne_minority_protections__expansive_reading, greek_orthodox_patriarchate).
narrative_ontology:constraint_victim(lausanne_minority_protections__expansive_reading, armenian_patriarchate_community).
narrative_ontology:constraint_victim(lausanne_minority_protections__expansive_reading, minority_foundation_trustees).
narrative_ontology:constraint_victim(lausanne_minority_protections__expansive_reading, clergy_candidates).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_beneficiary(lausanne_minority_protections__expansive_reading, greek_orthodox_patriarchate).
narrative_ontology:constraint_victim(lausanne_minority_protections__expansive_reading, jewish_community_hahambasi).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Administers the treaty's guarantees through the General Directorate of Foundations, the Religious Affairs Directorate, the courts, and citizenship rules. It registers and supervises communal property, reviews clergy elections, decides whether religious schools may operate, and has returned some confiscated properties while retaining others. Its officials describe the arrangement as full compliance with Lausanne and the Patriarchate as an ordinary Turkish religious body, while in practice it holds discretion over every permission the communities need.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, turkey_state_administration, agenda_setter,
    institutional, generational, arbitrage, national).

% Holds the patriarchal seat at Phanar and the worship life of the Greek Orthodox minority. Its metropolitans must be Turkish citizens, its theological school at Halki has been closed since 1971, and its foundation properties are registered and supervised by the state. It survives on treaty standing, diaspora money, and international advocacy; moving the seat would dissolve the institution's identity, so it stays and negotiates.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, greek_orthodox_patriarchate, payer,
    organized, civilizational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(lausanne_minority_protections__expansive_reading, greek_orthodox_patriarchate, beneficiary).

% The Armenian Patriarchate and the community's churches, schools, and foundations operate under the same foundation supervision. Clergy are trained abroad, in Jerusalem and elsewhere. The community is a small fraction of its 1923 size, and its institutions depend on diaspora philanthropy and on permissions granted in Ankara.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, armenian_patriarchate_community, payer,
    organized, generational, constrained, national).

% Lay trustees of the communal foundations. They file property declarations, answer to the foundations directorate for every sale, repair, or acquisition, and could not register properties acquired after 1936 until the post-2011 decrees; court rulings had treated such properties as ineligible. They carry the daily paperwork of keeping communal property legal.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, minority_foundation_trustees, payer,
    moderate, biographical, constrained, national).

% People who would become priests, rabbis, or metropolitans cannot train inside Turkey: the theological school is closed, so they study in Thessaloniki, Athens, Jerusalem, or other diaspora institutions. Those who return find that only a small number of offices are open to Turkish citizens, and the pool of eligible citizens in the community is very small.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, clergy_candidates, payer,
    powerless, biographical, constrained, national).

% The Chief Rabbinate and the Jewish community hold the same Lausanne standing and answer to the same foundation rules. Synagogue life is relatively little obstructed, but communal property and schools remain under supervision, and emigration has left the institutions dependent on a shrinking base.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, jewish_community_hahambasi, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(lausanne_minority_protections__expansive_reading, jewish_community_hahambasi, payer).

% The British, French, Italian, and Japanese missions connected to the Lausanne settlement, together with the Greek government as kin state, monitor the Patriarchate's situation, lodge protests, and negotiate over the seminary and clergy conditions. Their leverage is diplomatic; they can raise issues in European frameworks and bilateral relations, but they cannot change Turkish administrative practice.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, treaty_signatory_diplomats, observer,
    organized, generational, analytical, continental).

% Adjudicates property and religious-freedom complaints brought by the Patriarchate and the foundations, has ordered restitution or compensation in some cases, including the 2008 judgment on Patriarchate property, and cannot alter the domestic administrative regime. Its judgments reach execution slowly.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, european_court_of_human_rights, observer,
    institutional, generational, analytical, continental).

% Ethnic Greeks whom Turkey expelled after 1964 or whose residence permits were revoked; their property was frozen or confiscated. Their descendants live in Greece and elsewhere and have no standing in the foundations that once served them. They would have claims about restoration and return, but they are not in the conversation.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, expelled_greek_citizens, excluded,
    powerless, generational, trapped, global).

% Muslim but not Sunni, they fall outside the Lausanne minority framework, and their cemevi are not recognized as places of worship or funded like mosques; the state's religious budget goes to the Sunni directorate. They would argue that the settlement grants religious legal status to non-Muslim minorities and to the Sunni establishment while leaving them with no corporate standing.
narrative_ontology:constraint_stakeholder(lausanne_minority_protections__expansive_reading, alevi_communities, excluded,
    organized, generational, constrained, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(lausanne_minority_protections__expansive_reading, turkey_state_administration).
narrative_ontology:fixing_cost_class(lausanne_minority_protections__expansive_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Gives non-Muslim religious communities corporate legal existence in a secular nation-state: one recognized legal person per community can hold property, run schools, appoint clergy, and keep worship going, instead of each congregation being individually chartered; it also coordinates the state's relations with these communities and the international recognition of the settlement.
% TRANSFER_FUNCTION: Moves legal standing, property control, and educational capacity. Foundation property titles and revenues pass under the supervision of the state foundations directorate; clergy-formation capacity moves abroad to Thessaloniki, Athens, Jerusalem, and diaspora institutions; the communities transfer legitimacy to the state as a treaty-compliant sovereign, and the state transfers selective permissions back to them.
% ABSENT_VOICES: The expelled 1964 Greek citizens and their descendants, whose property and standing were extinguished and who have no seat in the foundations; the diaspora parishes that fund the Patriarchate but cannot participate in its governance; Alevi and other non-Sunni Muslim communities, who receive no corporate religious status from the settlement at all; and the Halki seminary's students, who cannot exist as a body.
% DISAPPEARANCE_RATIONALE: If the Lausanne protections vanished, the Patriarchates would lose the treaty footing that keeps them from being ordinary associations under Turkish law, communal property would fall entirely under general foundation and property law, and the institutions would probably relocate or dissolve within a generation; the state's administrative apparatus would reorganize around associations law and the communities would lose the legal personality the settlement gives them.
% FOUNDING_PROBLEM: How to define the legal status of non-Muslim religious corporations after the Ottoman empire became a secular nation-state: the millet system's civil authority had to be ended or carried forward while the new Republic sought international recognition and the surviving communities sought continuity.
% FOUNDING_PROBLEM_CORROBORATION: The Turkish state attests that Lausanne settled the matter and that the communities are ordinary domestic religious bodies under secular law; the Patriarchates attest that the problem of institutional continuity is live; independent historians of the Lausanne settlement and the European Court of Human Rights, including the 2008 Fener Rum PatrikliÄi property judgment, corroborate from outside the benefiting parties that the settlement's implementation is contested and incomplete.
narrative_ontology:disappearance_verdict(lausanne_minority_protections__expansive_reading, world_rearranges).
narrative_ontology:founding_problem_status(lausanne_minority_protections__expansive_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(lausanne_minority_protections__expansive_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(lausanne_minority_protections__expansive_reading, 'none', 1).
narrative_ontology:epsilon_provenance(lausanne_minority_protections__expansive_reading, 0.52, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(lausanne_minority_protections__expansive_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(lausanne_minority_protections__expansive_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(lausanne_minority_protections__expansive_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   The claimed type is tangled_rope on the structural judgment that the operative Lausanne arrangement does two things at once: it delivers genuine coordination (corporate religious personality, worship protection, a treaty footing that keeps the institutions legally alive) and it transfers control and property from the minority institutions to the state administration that supervises them. The metrics are authored independently of the claim: extractiveness 0.52 (the institutions keep existence and worship but lose self-administration, property, and clergy formation), suppression 0.60 (registration refusals, seminary closure, citizenship conditions on the clergy, the 1964 expulsions), theater 0.45 (treaty-compliance performance by the state alongside both real protective and real restrictive activity), accessibility collapse 0.55 (emigration, litigation, and diaspora financing remain partial alternatives), resistance 0.55 (ECtHR cases, patriarchal diplomacy, Halki campaigns). All three temporal series are authored on one shared grid (1923, 1936, 1955, 1964, 1971, 2011, 2023) so no metric is sampled at a point where another is missing. The reversal after 1971 records the 2011 restitution decrees and ECtHR pressure, not a change of the underlying administrative regime.
 *
 * PERSPECTIVAL GAP:
 *   From the state administration's seat the arrangement is a settled domestic administrative regime that happens to implement a treaty: foundation supervision, school permission, and citizenship rules for clergy are ordinary sovereignty. From the Patriarchate's seat the same arrangement is a guarantee denied: an institution kept alive on paper while its seminary is closed and its property registered by the state. From the expelled Greeks' seat it is expropriation and exclusion with no legal remedy. From the treaty signatories' seat it is an international obligation with weak enforcement. The engine computes these per-seat classifications from power, exit, and scope; the divergence is structural, not a disagreement about facts.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiary declarations: the Turkish state administration collects control, property, and treaty legitimacy (low d, pushed further toward the beneficiary end by arbitrage exit); the Jewish community collects protection while sharing the foundation regime (low-to-mid d, constrained exit). Victim declarations: the Greek Orthodox Patriarchate (identity-locked: the seat at Phanar is constitutive), the Armenian Patriarchate and community (constrained), the foundation trustees (constrained), and clergy candidates (constrained, powerless) bear the costs (high d). The expelled Greek citizens sit outside the directionality set as excluded: their costs are historical and their claims have no seat. The European Court and the signatory missions sit at analytical d.
 *
 * MANDATROPHY ANALYSIS:
 *   The framework's job here is to keep the coordination story and the transfer story from collapsing into each other. Read only the treaty text, and the arrangement looks like pure protection coordinating religious pluralism. Read only the administrative practice, and it looks like a supervision regime that takes property and control. The tangled_rope claim holds both: the same articles that give the institutions legal life are the articles through which the state administers them. The R5 genealogy is authored as contested on purpose: the state attests that the founding problem, the millet legacy in a secular republic, is dead and settled, while the minorities attest it is live; because the disappearance verdict is world_rearranges, a status of dead could not be authored honestly without registering a capture mismatch, and the mismatch-free answer that matches the evidence is contested.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_position,
    'This constraint is the expansive reading of the lausanne_minority_protections kernel; how would the sibling readings, restrictive and guarantor, change the structure if adopted?',
    'Comparative reading of the three stories: the restrictive reading narrows the protected content to individual worship and moves institutional matters into general Turkish law; the guarantor reading leaves the content disputed but routes enforcement to international supervision. Comparing their extractiveness on the same referent separates content disputes from enforcement disputes.',
    'If the restrictive reading prevails, institutional autonomy, foundation property, and theological education fall outside the treaty and this constraint''s coordination component collapses toward pure state administration, raising extractiveness for the minorities. If the guarantor reading prevails, the domestic suppression component falls while the interpretive contest moves to international fora.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_position, conceptual, 'Position of this reading within the Lausanne kernel and the structural effect of sibling readings.').

omega_variable(
    pre_1923_governance_scope_boundary,
    'What does functional continuity of pre-1923 religious governance include: personal-status legal authority abolished in 1926, schools and hospitals, foundation property, clergy formation, or only corporate religious personality?',
    'Historical analysis of the millet system''s competences as of 1923 and of the Lausanne travaux prÃ©paratoires; Articles 40 to 42 enumerate some competences, including family law, schools, and charitable institutions.',
    'A narrow scope lowers extractiveness and moves the reading closer to the restrictive one; a broad scope including personal status raises it and makes the current operation look more impaired.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(pre_1923_governance_scope_boundary, conceptual, 'The unresolved boundary of pre-1923 governance in the expansive reading.').

omega_variable(
    property_loss_quantification,
    'How much communal property was lost under the 1936 declaration regime and the acquired-property rulings, and how much was restored after 2011?',
    'Foundation records from the General Directorate of Foundations compared with the 1936 declarations and the post-2011 return decrees, plus independent valuation.',
    'Large unreturned losses support a higher extractiveness and a capture reading; near-complete restoration would support lower extractiveness and a pure-protection reading.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(property_loss_quantification, empirical, 'Scale of communal property loss and restitution.').

omega_variable(
    supervision_coordination_separability,
    'Is the state''s supervision of minority foundations a necessary coordination function, preventing fraud and preserving trust property, or is it transfer dressed as supervision?',
    'Comparison with the governance of other religious endowments, including the Sunni vakÄ±f system and Diyanet-run mosques, and with the European Court''s findings on the supervision''s effects.',
    'If supervision is separable from protection, the measured extractiveness is pure overhead and the constraint is closer to a snare; if inseparable, part of it is the cost of coordination.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(supervision_coordination_separability, conceptual, 'Whether foundation supervision coordinates or extracts.').

omega_variable(
    halki_reciprocity_linkage,
    'Is the closure of the Halki seminary a legitimate reciprocity response to the treatment of the Muslim minority in Greece, or an unrelated restriction?',
    'Legal analysis of Lausanne''s reciprocal articles, 37 to 45 applying to Turkey''s non-Muslims and Greece''s Muslims, and of the actual position of the Western Thrace minority.',
    'If reciprocity is legitimate, part of the suppression is responsive rather than extractive; if not, the seminary closure is a direct transfer from clergy formation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(halki_reciprocity_linkage, preference, 'Legitimacy of the reciprocity linkage for the seminary closure.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(lausanne_minority_protections__expansive_reading, 1923, 2023).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(laus_tr_t1923, lausanne_minority_protections__expansive_reading, theater_ratio, 1923, 0.1).
narrative_ontology:measurement(laus_tr_t1936, lausanne_minority_protections__expansive_reading, theater_ratio, 1936, 0.18).
narrative_ontology:measurement(laus_tr_t1955, lausanne_minority_protections__expansive_reading, theater_ratio, 1955, 0.25).
narrative_ontology:measurement(laus_tr_t1964, lausanne_minority_protections__expansive_reading, theater_ratio, 1964, 0.32).
narrative_ontology:measurement(laus_tr_t1971, lausanne_minority_protections__expansive_reading, theater_ratio, 1971, 0.38).
narrative_ontology:measurement(laus_tr_t2011, lausanne_minority_protections__expansive_reading, theater_ratio, 2011, 0.42).
narrative_ontology:measurement(laus_tr_t2023, lausanne_minority_protections__expansive_reading, theater_ratio, 2023, 0.45).

% Extraction over time
narrative_ontology:measurement(laus_be_t1923, lausanne_minority_protections__expansive_reading, base_extractiveness, 1923, 0.3).
narrative_ontology:measurement(laus_be_t1936, lausanne_minority_protections__expansive_reading, base_extractiveness, 1936, 0.42).
narrative_ontology:measurement(laus_be_t1955, lausanne_minority_protections__expansive_reading, base_extractiveness, 1955, 0.58).
narrative_ontology:measurement(laus_be_t1964, lausanne_minority_protections__expansive_reading, base_extractiveness, 1964, 0.7).
narrative_ontology:measurement(laus_be_t1971, lausanne_minority_protections__expansive_reading, base_extractiveness, 1971, 0.72).
narrative_ontology:measurement(laus_be_t2011, lausanne_minority_protections__expansive_reading, base_extractiveness, 2011, 0.58).
narrative_ontology:measurement(laus_be_t2023, lausanne_minority_protections__expansive_reading, base_extractiveness, 2023, 0.52).

% Suppression requirement over time
narrative_ontology:measurement(laus_su_t1923, lausanne_minority_protections__expansive_reading, suppression_requirement, 1923, 0.35).
narrative_ontology:measurement(laus_su_t1936, lausanne_minority_protections__expansive_reading, suppression_requirement, 1936, 0.45).
narrative_ontology:measurement(laus_su_t1955, lausanne_minority_protections__expansive_reading, suppression_requirement, 1955, 0.55).
narrative_ontology:measurement(laus_su_t1964, lausanne_minority_protections__expansive_reading, suppression_requirement, 1964, 0.68).
narrative_ontology:measurement(laus_su_t1971, lausanne_minority_protections__expansive_reading, suppression_requirement, 1971, 0.7).
narrative_ontology:measurement(laus_su_t2011, lausanne_minority_protections__expansive_reading, suppression_requirement, 2011, 0.62).
narrative_ontology:measurement(laus_su_t2023, lausanne_minority_protections__expansive_reading, suppression_requirement, 2023, 0.6).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(lausanne_minority_protections__expansive_reading, identity_coordination).
narrative_ontology:affects_constraint(lausanne_minority_protections__expansive_reading, lausanne_minority_protections__restrictive_reading).
narrative_ontology:affects_constraint(lausanne_minority_protections__expansive_reading, lausanne_minority_protections__guarantor_reading).

% DUAL FORMULATION NOTE:
% The Lausanne minority-protections kernel decomposes into three readings with distinct extractiveness: expansive (functional continuity of pre-1923 governance), restrictive (individual worship only, institutional matters domestic), and guarantor (internationally supervised obligations). The readings share one referent, the standing protection arrangement, but differ in protected content and enforcement locus, so they are authored as separate constraints rather than one story with a measurement parameter.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
