% ============================================================================
% CONSTRAINT STORY: july_charter_sovereign_legitimacy__guided_nationalism_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-06-19
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_july_charter_sovereign_legitimacy__guided_nationalism_reading, []).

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
 *   constraint_id: july_charter_sovereign_legitimacy__guided_nationalism_reading
 *   human_readable: July Charter Sovereign Legitimacy (Guided Nationalism Reading)
 *   domain: political/constitutional/religious
 *
 * SUMMARY:
 *   The July Charter grounds sovereign legitimacy in religious identity and
 *   establishes clerical custodianship over constitutional interpretation.
 *   This story is the guided-nationalism reading: it takes the charter's
 *   Islamic-nationalist framework as the legitimate constitutional order,
 *   with religious law as the sovereign ground rather than one source among
 *   several. The reading's adherents present it as coordination around a
 *   shared moral-national identity; the authored metrics describe an order
 *   that also constrains secular institutions, excludes religious minorities
 *   from equal legal standing, and requires active enforcement. The claimed
 *   type and the metrics are authored independently: the claim is a
 *   structural judgment that the order is a hybrid of coordination and
 *   asymmetric extraction, and the metrics are descriptive judgments about
 *   its actual operation.
 *
 * KEY AGENTS:
 *   - clerical_establishment: agenda setter and primary beneficiary (institutional/arbitrage) â holds interpretive authority and controls office certification
 *   - revolutionary_guard_corps: organized beneficiary and enforcer (organized/constrained) â secures the order and collects economic privileges
 *   - secular_civil_society: primary target (moderate/constrained) â bears exclusion from office, licensing, and voice
 *   - religious_minorities: primary target (powerless/trapped) â bears legal inequality and property insecurity
 *   - women_under_guardianship: primary target (powerless/constrained) â bears family-law and dress-code enforcement
 *   - reformist_clergy: excluded interpreter (moderate/constrained) â would contest the custodianship claim
 *   - diaspora_opposition: excluded voice (moderate/mobile) â speaks internationally without domestic standing
 *   - international_human_rights_bodies: analytical observer (institutional/analytical) â documents but cannot enforce
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(july_charter_sovereign_legitimacy__guided_nationalism_reading, 0.62).
domain_priors:suppression_score(july_charter_sovereign_legitimacy__guided_nationalism_reading, 0.7).
domain_priors:theater_ratio(july_charter_sovereign_legitimacy__guided_nationalism_reading, 0.4).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__guided_nationalism_reading, extractiveness, 0.62).
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__guided_nationalism_reading, suppression_requirement, 0.7).
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__guided_nationalism_reading, theater_ratio, 0.4).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__guided_nationalism_reading, accessibility_collapse, 0.55).
narrative_ontology:constraint_metric(july_charter_sovereign_legitimacy__guided_nationalism_reading, resistance, 0.48).

% --- Constraint claim ---
narrative_ontology:constraint_claim(july_charter_sovereign_legitimacy__guided_nationalism_reading, tangled_rope).
narrative_ontology:human_readable(july_charter_sovereign_legitimacy__guided_nationalism_reading, "July Charter Sovereign Legitimacy (Guided Nationalism Reading)").
narrative_ontology:topic_domain(july_charter_sovereign_legitimacy__guided_nationalism_reading, "political/constitutional/religious").

domain_priors:requires_active_enforcement(july_charter_sovereign_legitimacy__guided_nationalism_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(july_charter_sovereign_legitimacy__guided_nationalism_reading, 'dcf4a4cc-6b56-47a2-9321-4d702b15364f').
narrative_ontology:cs_kernel_codification('dcf4a4cc-6b56-47a2-9321-4d702b15364f', fixed_text).
narrative_ontology:cs_authority_grounding('dcf4a4cc-6b56-47a2-9321-4d702b15364f', lineage).
narrative_ontology:cs_interpretation_layer_present('dcf4a4cc-6b56-47a2-9321-4d702b15364f').
narrative_ontology:cs_reading_relation('dcf4a4cc-6b56-47a2-9321-4d702b15364f', july_charter_sovereign_legitimacy__secular_democratic_reading, forecloses).
narrative_ontology:cs_reading_relation('dcf4a4cc-6b56-47a2-9321-4d702b15364f', july_charter_sovereign_legitimacy__military_custodian_reading, influences).
narrative_ontology:cs_axiom('dcf4a4cc-6b56-47a2-9321-4d702b15364f', foundational, divine_sovereignty_over_popular_will).
narrative_ontology:cs_axiom_status(divine_sovereignty_over_popular_will, holdable).
narrative_ontology:cs_axiom_grounding('dcf4a4cc-6b56-47a2-9321-4d702b15364f', divine_sovereignty_over_popular_will, theological).
narrative_ontology:cs_axiom('dcf4a4cc-6b56-47a2-9321-4d702b15364f', foundational, clerical_custodianship_of_interpretation).
narrative_ontology:cs_axiom_status(clerical_custodianship_of_interpretation, holdable).
narrative_ontology:cs_axiom_grounding('dcf4a4cc-6b56-47a2-9321-4d702b15364f', clerical_custodianship_of_interpretation, conventional).
narrative_ontology:cs_reference_frame('dcf4a4cc-6b56-47a2-9321-4d702b15364f', religious_national_compact).
narrative_ontology:cs_drift_state('dcf4a4cc-6b56-47a2-9321-4d702b15364f', contemporary_succession_era, gap(authority_erosion, substantial, false)).
narrative_ontology:cs_created_at('dcf4a4cc-6b56-47a2-9321-4d702b15364f', '').
narrative_ontology:cs_kernel_id(july_charter_sovereign_legitimacy__guided_nationalism_reading, july_charter_sovereign_legitimacy).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(july_charter_sovereign_legitimacy__guided_nationalism_reading, clerical_establishment).
narrative_ontology:constraint_beneficiary(july_charter_sovereign_legitimacy__guided_nationalism_reading, revolutionary_guard_corps).
narrative_ontology:constraint_victim(july_charter_sovereign_legitimacy__guided_nationalism_reading, secular_civil_society).
narrative_ontology:constraint_victim(july_charter_sovereign_legitimacy__guided_nationalism_reading, religious_minorities).
narrative_ontology:constraint_victim(july_charter_sovereign_legitimacy__guided_nationalism_reading, women_under_guardianship).
narrative_ontology:constraint_vindicates(july_charter_sovereign_legitimacy__guided_nationalism_reading, divine_sovereignty_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds constitutional authority to interpret the charter, certifies candidates for office, staffs the guardian bodies and clerical courts, and controls much of the judiciary and broadcast media. Its senior members move between religious institutions, state offices, and international seminaries. The charter's legitimacy is expressed as fidelity to divine law, and the establishment's standing depends on that formulation remaining authoritative.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__guided_nationalism_reading, clerical_establishment, agenda_setter,
    institutional, generational, arbitrage, national).

% An armed force created during the revolution that the charter seats in the security architecture and that has accumulated major economic holdings in construction, energy, and imports. It enforces morality codes and suppresses organized dissent while also bearing the costs of sanctions, foreign confrontation, and rivalry with the regular military. Its privileges depend on clerical authorization even as clerical authority depends on its coercive capability.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__guided_nationalism_reading, revolutionary_guard_corps, beneficiary,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(july_charter_sovereign_legitimacy__guided_nationalism_reading, revolutionary_guard_corps, agenda_setter).

% Lawyers, journalists, student groups, and civic associations pressing for equal citizenship, free assembly, and an end to religious tests for office. They face licensing denials, prosecution, travel bans, and surveillance. Some emigrate or work quietly inside permitted NGOs, but open advocacy carries career and criminal risk.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__guided_nationalism_reading, secular_civil_society, payer,
    moderate, biographical, constrained, national).

% Members of non-recognized or second-class faith communities, including Baha'is, Sufi orders, Christians, Jews, and Sunni Muslims outside the dominant school, who face unequal rules on testimony, inheritance, compensation, office-holding, and property. Conversion and emigration are the only real exits, both costly and sometimes criminalized. Their legal status is set by the same charter provisions that ground the state's legitimacy.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__guided_nationalism_reading, religious_minorities, payer,
    powerless, biographical, trapped, national).

% Women subject to mandatory dress codes, male guardianship in marriage, travel, and some employment, and unequal family-law provisions on custody and inheritance. Enforcement is daily and local, through morality patrols, family courts, and workplace committees. Negotiation within families sometimes creates room to maneuver, but formal exit from marriage is difficult and costly.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__guided_nationalism_reading, women_under_guardianship, payer,
    powerless, biographical, constrained, local).

% Clerics and seminary teachers who argue the charter can be read as compatible with popular sovereignty, women's equality, and minority rights. They are barred from senior office, occasionally prosecuted, and often silenced by seminary disciplinary bodies. They would participate in constitutional revision if admitted, but the guardian bodies control who is admitted.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__guided_nationalism_reading, reformist_clergy, excluded,
    moderate, biographical, constrained, national).

% Exiled parties, student networks, and individual activists who contest the charter from abroad. They are mobile and can speak in international media, but have no standing inside the charter's institutions and are divided over whether to seek reform, replacement, or a secular constitution. Their proposals are heard internationally and largely ignored domestically.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__guided_nationalism_reading, diaspora_opposition, excluded,
    moderate, biographical, mobile, global).

% UN special rapporteurs, treaty bodies, and transnational rights organizations that document compliance with human-rights obligations. They can issue reports, resolutions, and legal opinions, and occasionally visit under negotiated conditions, but they have no enforcement power inside the charter and their assessments are dismissed by the state as external interference.
narrative_ontology:constraint_stakeholder(july_charter_sovereign_legitimacy__guided_nationalism_reading, international_human_rights_bodies, observer,
    institutional, generational, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(july_charter_sovereign_legitimacy__guided_nationalism_reading, clerical_establishment).
narrative_ontology:fixing_cost_class(july_charter_sovereign_legitimacy__guided_nationalism_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: After the monarchy's collapse, the charter supplies a single legal order, a single chain of interpretive authority, and a shared national identity, coordinating adjudication, defense, and membership claims that would otherwise fragment among competing revolutionary committees.
% TRANSFER_FUNCTION: Moves sovereign authority from a hereditary monarch and a plural citizenry to a clerical-nationalist interpretive hierarchy, and moves legal standing, office eligibility, and public voice from secular and minority citizens toward the clerical establishment and its security auxiliaries.
% ABSENT_VOICES: Secular civil society, religious minorities, women's organizations, and reformist clergy were excluded from the charter's drafting and ratification. They would contest the location of sovereignty and the guardian bodies' veto power, and some already do so from prison or exile.
% DISAPPEARANCE_RATIONALE: The guardian bodies, clerical courts, and security-economic privileges are the organizing center of the state. Their removal would require reallocating constitutional authority, re-staffing the judiciary, and renegotiating the military's role, not merely repealing a statute.
% FOUNDING_PROBLEM: The revolution destroyed monarchical legitimacy and left a sovereign-authority vacuum amid foreign pressure and competing armed factions. The charter was written to ground the new state in a legitimacy source that could not be dismissed as foreign-imposed or merely provisional.
% FOUNDING_PROBLEM_CORROBORATION: The clerical establishment attests that the founding problem remains live, citing external hostility and cultural erosion. Secular opposition parties, religious-minority bodies, and academic historians outside the beneficiary set attest that the legitimacy vacuum was substantially resolved by the charter's republican and electoral provisions, and that the theocratic provisions now entrench a clerical faction rather than secure national independence.
narrative_ontology:disappearance_verdict(july_charter_sovereign_legitimacy__guided_nationalism_reading, world_rearranges).
narrative_ontology:founding_problem_status(july_charter_sovereign_legitimacy__guided_nationalism_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(july_charter_sovereign_legitimacy__guided_nationalism_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(july_charter_sovereign_legitimacy__guided_nationalism_reading, 'none', 1).
narrative_ontology:epsilon_provenance(july_charter_sovereign_legitimacy__guided_nationalism_reading, 0.62, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(july_charter_sovereign_legitimacy__guided_nationalism_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(july_charter_sovereign_legitimacy__guided_nationalism_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(july_charter_sovereign_legitimacy__guided_nationalism_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is moderate-high because the order combines a genuine legal and identity coordination function with concentrated benefits for the clerical establishment and its security auxiliaries. Suppression is high because the charter's persistence under generational challenge depends on candidate vetting, morality enforcement, and prosecution rather than on voluntary compliance alone. Theater is moderate: religious adjudication is real, but a growing share of enforcement activity is ritual maintenance of authority rather than resolution of disputes. The measurement series share one time grid (0, 9, 18, 27, 36, 45) so every tracked metric is authored at every examined point; the final values match the base properties. Extraction rises as the revolutionary coalition consolidates and then plateaus; suppression peaks as enforcement capacity saturates and slightly declines as the state trades repression for managed participation; theater rises as performative enforcement substitutes for declining legitimacy.
 *
 * PERSPECTIVAL GAP:
 *   From the clerical seat the arrangement is legitimate coordination: a moral community receiving its law from a competent interpretive authority. From the secular, minority, and women's seats the same structure is an enforced hierarchy that allocates legal standing by religious identity. The engine computes each seat's classification from power, exit options, and role declarations; this commentary does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   The clerical establishment and the revolutionary guard corps are beneficiaries: the charter allocates them interpretive authority, office control, and material privileges, and their exit options are comparatively good. Secular civil society is a constrained target: it bears exclusion and prosecution but can emigrate or work within permitted spaces. Religious minorities are the nearest to full targets: powerless, trapped, and legally unequal with no realistic exit short of conversion or exile. Women under guardianship sit between: constrained locally with some room for negotiation but high enforcement exposure. Reformist clergy and diaspora opposition are excluded rather than directly extracted; their directionality is closer to symmetric because they neither collect from the order nor bear its full legal burden. Human-rights bodies are analytical observers with no structural stake.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding revolutionary mandate was to end monarchical dependence and establish an independent, religiously grounded sovereignty. That problem is plausibly resolved, while the charter's theocratic provisions persist and expand. Whether this is mandatrophy depends on the contested status of the founding problem: if dead, persistence is better explained by beneficiary capture; if live, the order still answers an external-security and cultural-reproduction problem. The classification does not resolve this. It records that the order contains real coordination and real extraction simultaneously, so neither the pure-coordination nor the pure-extraction story is adequate. The `founding_problem_status` is therefore contested, and the mismatch consumer should read it against the world-rearranges verdict rather than as a self-asserted genealogy.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_commitment,
    'This constraint is one reading (guided_nationalism_reading) of the july_charter_sovereign_legitimacy kernel; which structural elements would sibling readings change?',
    'Compare against the sibling constraints on the same kernel. The disagreement is located in the location of sovereign authority (divine law versus popular will) and in the custodian of interpretation (clerical bodies versus elected legislature versus military command), which changes the beneficiary and victim sets.',
    'Under a secular-democratic reading the clerical establishment becomes a constrained minority and secular civil society the beneficiary; under a military-custodian reading the security forces become the primary beneficiary. This story''s metrics are authored only for the guided-nationalism reading of the standing arrangement.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_commitment, conceptual, 'Committer-frame under-determination: this is one reading of a contested constitutional kernel.').

omega_variable(
    religious_law_constitutional_status,
    'Does the charter make religious law one constitutional source among several, or the supreme source whose clerical interpreters can veto any legislation?',
    'Textual analysis of the charter plus the record of guardian-body vetoes, candidate disqualifications, and court rulings that override statutes.',
    'If religious law is merely one source, the arrangement contains genuine bargaining and its extractiveness is lower; if supreme and veto-bearing, suppression is structural and the victim set widens.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(religious_law_constitutional_status, empirical, 'Whether constitutional religious authority is supreme or one source among several.').

omega_variable(
    suppression_internalization,
    'Is the suppression borne by women and religious minorities structural (enforcement, legal barriers) or internalized (belief in the order''s legitimacy, isolation from alternatives)?',
    'Post-exit trajectory and survey evidence: if compliance and self-censorship persist after enforcement relaxes, the suppression is partly internalized; if behavior shifts quickly with enforcement, it is structural.',
    'If internalized, the effective suppression is higher than the structural measure suggests and liberalization of enforcement would not by itself change the targets'' situation.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_internalization, empirical, 'Structural versus internalized suppression mechanism.').

omega_variable(
    electoral_channel_genuineness,
    'Are the charter''s elections a genuine coordination channel or a safety valve that legitimates pre-selected authority?',
    'Candidate-vetting records: the share of applicants disqualified by guardian bodies, the policy divergence of elected officials from the clerical line, and turnout patterns under varying restrictions.',
    'If genuine, the arrangement has a substantial coordination component and part of the beneficiaries'' position is earned legitimacy; if a safety valve, the coordination story is cover for a narrower extraction.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(electoral_channel_genuineness, empirical, 'Whether electoral institutions carry real voice or only legitimation.').

omega_variable(
    founding_problem_obsolescence,
    'Is the founding problem (sovereign legitimacy after monarchy) still live, or has it been solved while the theocratic provisions persist for other reasons?',
    'Counterfactual analysis of alternative legitimacy sources and comparison with other post-revolutionary states that replaced clerical authority with electoral institutions.',
    'If dead, the arrangement is a mandatrophy candidate and the persistence of clerical authority is better explained by beneficiary capture than by founding necessity.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(founding_problem_obsolescence, empirical, 'Whether the charter''s founding mandate has outlived its function.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(july_charter_sovereign_legitimacy__guided_nationalism_reading, 0, 45).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(july_tr_t0, july_charter_sovereign_legitimacy__guided_nationalism_reading, theater_ratio, 0, 0.15).
narrative_ontology:measurement(july_tr_t9, july_charter_sovereign_legitimacy__guided_nationalism_reading, theater_ratio, 9, 0.22).
narrative_ontology:measurement(july_tr_t18, july_charter_sovereign_legitimacy__guided_nationalism_reading, theater_ratio, 18, 0.28).
narrative_ontology:measurement(july_tr_t27, july_charter_sovereign_legitimacy__guided_nationalism_reading, theater_ratio, 27, 0.33).
narrative_ontology:measurement(july_tr_t36, july_charter_sovereign_legitimacy__guided_nationalism_reading, theater_ratio, 36, 0.38).
narrative_ontology:measurement(july_tr_t45, july_charter_sovereign_legitimacy__guided_nationalism_reading, theater_ratio, 45, 0.4).

% Extraction over time
narrative_ontology:measurement(july_be_t0, july_charter_sovereign_legitimacy__guided_nationalism_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(july_be_t9, july_charter_sovereign_legitimacy__guided_nationalism_reading, base_extractiveness, 9, 0.44).
narrative_ontology:measurement(july_be_t18, july_charter_sovereign_legitimacy__guided_nationalism_reading, base_extractiveness, 18, 0.54).
narrative_ontology:measurement(july_be_t27, july_charter_sovereign_legitimacy__guided_nationalism_reading, base_extractiveness, 27, 0.6).
narrative_ontology:measurement(july_be_t36, july_charter_sovereign_legitimacy__guided_nationalism_reading, base_extractiveness, 36, 0.63).
narrative_ontology:measurement(july_be_t45, july_charter_sovereign_legitimacy__guided_nationalism_reading, base_extractiveness, 45, 0.62).

% Suppression requirement over time
narrative_ontology:measurement(july_su_t0, july_charter_sovereign_legitimacy__guided_nationalism_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(july_su_t9, july_charter_sovereign_legitimacy__guided_nationalism_reading, suppression_requirement, 9, 0.45).
narrative_ontology:measurement(july_su_t18, july_charter_sovereign_legitimacy__guided_nationalism_reading, suppression_requirement, 18, 0.58).
narrative_ontology:measurement(july_su_t27, july_charter_sovereign_legitimacy__guided_nationalism_reading, suppression_requirement, 27, 0.68).
narrative_ontology:measurement(july_su_t36, july_charter_sovereign_legitimacy__guided_nationalism_reading, suppression_requirement, 36, 0.72).
narrative_ontology:measurement(july_su_t45, july_charter_sovereign_legitimacy__guided_nationalism_reading, suppression_requirement, 45, 0.7).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(july_charter_sovereign_legitimacy__guided_nationalism_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(july_charter_sovereign_legitimacy__guided_nationalism_reading, july_charter_sovereign_legitimacy__secular_democratic_reading).
narrative_ontology:affects_constraint(july_charter_sovereign_legitimacy__guided_nationalism_reading, july_charter_sovereign_legitimacy__military_custodian_reading).

% DUAL FORMULATION NOTE:
% This constraint is one reading of the july_charter_sovereign_legitimacy kernel. Sibling readings are separate constraints linked here, not alternatives folded into this one's metrics.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
