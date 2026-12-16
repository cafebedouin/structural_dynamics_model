% ============================================================================
% CONSTRAINT STORY: eternal_marriage_covenant__prophetic_override_reading
% ============================================================================
% Version: 1.1 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_eternal_marriage_covenant__prophetic_override_reading, []).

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
 *   constraint_id: eternal_marriage_covenant__prophetic_override_reading
 *   human_readable: Prophetic Supersession Authority over the Eternal Marriage Covenant
 *   domain: religious/political_theology
 *
 * SUMMARY:
 *   The eternal marriage covenant is a single canonized commitment read in
 *   incompatible ways. This story instantiates the
 *   prophetic_override_reading: a living prophet holds the same keys as the
 *   founding prophet, so a later revelation can supersede an earlier one when
 *   circumstances require, and the 1890 declaration is a positive act of
 *   supersession rather than a mere concession to civil law. The arrangement
 *   under contest is the authority structure that makes this move: an
 *   institution that can change the practice of a covenant while retaining
 *   the covenant itself, and the people whose lives are organized by
 *   whichever version is currently in force. In the interval modeled here
 *   (1882-1910) the arrangement passes through two enforcement phases:
 *   federal criminal and corporate coercion peaking with the Edmunds-Tucker
 *   disincorporation, then a transfer of enforcement to the church itself
 *   after the Second Manifesto of 1904. The claimed type and the metrics are
 *   authored independently: the claim is tangled_rope because a real
 *   coordination problem (a community with two contradictory canonized
 *   commitments needs one authoritative way to resolve them without
 *   splitting) sits in the same structure as asymmetric costs borne by plural
 *   wives, children, and the practitioners who obeyed one authority and were
 *   condemned by its successor.
 *
 * KEY AGENTS:
 *   - lds_church_institution: administers the covenant and collects the continuity; institutional power, identity_locked, global scope
 *   - living_prophet_president: exercises the supersession authority; institutional power, biographical horizon, identity_locked
 *   - us_federal_polygamy_enforcement: applies coercion and collects compliance; institutional power, arbitrage-grade optionality, national scope
 *   - mainstream_member_generations: inherit the settled account; organized, constrained exit, global scope
 *   - plural_wives_and_children: bear the material and status costs; powerless, trapped, regional scope
 *   - post_manifesto_practitioners: sanctioned then condemned; moderate power, constrained exit, regional scope
 *   - doctrinal_absolutists_excommunicated: removed objectors; powerless, identity_locked, regional scope
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(eternal_marriage_covenant__prophetic_override_reading, 0.55).
domain_priors:suppression_score(eternal_marriage_covenant__prophetic_override_reading, 0.62).
domain_priors:theater_ratio(eternal_marriage_covenant__prophetic_override_reading, 0.45).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(eternal_marriage_covenant__prophetic_override_reading, extractiveness, 0.55).
narrative_ontology:constraint_metric(eternal_marriage_covenant__prophetic_override_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(eternal_marriage_covenant__prophetic_override_reading, theater_ratio, 0.45).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(eternal_marriage_covenant__prophetic_override_reading, accessibility_collapse, 0.6).
narrative_ontology:constraint_metric(eternal_marriage_covenant__prophetic_override_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(eternal_marriage_covenant__prophetic_override_reading, tangled_rope).
narrative_ontology:human_readable(eternal_marriage_covenant__prophetic_override_reading, "Prophetic Supersession Authority over the Eternal Marriage Covenant").
narrative_ontology:topic_domain(eternal_marriage_covenant__prophetic_override_reading, "religious/political_theology").

domain_priors:requires_active_enforcement(eternal_marriage_covenant__prophetic_override_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(eternal_marriage_covenant__prophetic_override_reading, '5b33e426-6ffc-447c-8b7a-c10b497063bd').
narrative_ontology:cs_kernel_codification('5b33e426-6ffc-447c-8b7a-c10b497063bd', fixed_text).
narrative_ontology:cs_authority_grounding('5b33e426-6ffc-447c-8b7a-c10b497063bd', lineage).
narrative_ontology:cs_interpretation_layer_present('5b33e426-6ffc-447c-8b7a-c10b497063bd').
narrative_ontology:cs_reading_relation('5b33e426-6ffc-447c-8b7a-c10b497063bd', eternal_marriage_covenant__immutable_commandment_reading, forecloses).
narrative_ontology:cs_reading_relation('5b33e426-6ffc-447c-8b7a-c10b497063bd', eternal_marriage_covenant__temporal_accommodation_reading, coexists_with).
narrative_ontology:cs_axiom('5b33e426-6ffc-447c-8b7a-c10b497063bd', foundational, successor_prophet_holds_equal_keys_to_founder).
narrative_ontology:cs_axiom_status(successor_prophet_holds_equal_keys_to_founder, holdable).
narrative_ontology:cs_axiom_grounding('5b33e426-6ffc-447c-8b7a-c10b497063bd', successor_prophet_holds_equal_keys_to_founder, theological).
narrative_ontology:cs_axiom('5b33e426-6ffc-447c-8b7a-c10b497063bd', foundational, canonical_text_remains_revisable_by_living_authority).
narrative_ontology:cs_axiom_status(canonical_text_remains_revisable_by_living_authority, holdable).
narrative_ontology:cs_axiom_grounding('5b33e426-6ffc-447c-8b7a-c10b497063bd', canonical_text_remains_revisable_by_living_authority, conventional).
narrative_ontology:cs_reference_frame('5b33e426-6ffc-447c-8b7a-c10b497063bd', continuing_revelation_framework).
narrative_ontology:cs_drift_state('5b33e426-6ffc-447c-8b7a-c10b497063bd', contemporary, gap(practice_drift, minor, false)).
narrative_ontology:cs_created_at('5b33e426-6ffc-447c-8b7a-c10b497063bd', '').
narrative_ontology:cs_kernel_id(eternal_marriage_covenant__prophetic_override_reading, eternal_marriage_covenant).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(eternal_marriage_covenant__prophetic_override_reading, lds_church_institution).
narrative_ontology:constraint_beneficiary(eternal_marriage_covenant__prophetic_override_reading, mainstream_member_generations).
narrative_ontology:constraint_beneficiary(eternal_marriage_covenant__prophetic_override_reading, us_federal_polygamy_enforcement).
narrative_ontology:constraint_victim(eternal_marriage_covenant__prophetic_override_reading, plural_wives_and_children).
narrative_ontology:constraint_victim(eternal_marriage_covenant__prophetic_override_reading, post_manifesto_practitioners).
narrative_ontology:constraint_vindicates(eternal_marriage_covenant__prophetic_override_reading, living_prophetic_authority).
narrative_ontology:constraint_vindicates(eternal_marriage_covenant__prophetic_override_reading, canonical_status_of_official_declaration_1).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Holds the canonized texts (D&C 132 and Official Declaration 1), the temple sealing authority, and the property. It ended new plural sealings publicly in 1890 while keeping the doctrine unaltered, absorbed federal disincorporation and the seizure of assets in the 1880s, recovered them in the 1890s, and then spent two decades managing the gap between the public declaration and continuing private sealings. Its standing depends on maintaining that the prophetic office does not contradict itself in principle, only in practice.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__prophetic_override_reading, lds_church_institution, agenda_setter,
    institutional, generational, identity_locked, global).
narrative_ontology:stakeholder_secondary_role(eternal_marriage_covenant__prophetic_override_reading, lds_church_institution, beneficiary).

% Wilford Woodruff and his successors hold the keys that make the covenant binding and the authority to declare what God now requires. The 1890 declaration was issued in his name as new guidance, and the office is held for life, so a decision made in one man's remaining years binds a community that outlives him. His authority rests on being as authoritative as Joseph Smith, who first set out the covenant, which is why he cannot simply say the earlier revelation was wrong.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__prophetic_override_reading, living_prophet_president, agenda_setter,
    institutional, biographical, identity_locked, global).

% Congress, the federal courts, Utah territorial officials, and after 1904 the Senate applied the Edmunds Act's criminal penalties, disincorporated the church and seized its property under Edmunds-Tucker (upheld 1890), excluded polygamists and women from the polls, and policed the arrangement through the Reed Smoot hearings. It obtained formal abandonment of the practice and Utah statehood. Its enforcement cost is low and it can intensify or relax at will.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__prophetic_override_reading, us_federal_polygamy_enforcement, beneficiary,
    institutional, generational, arbitrage, national).

% Members who accepted the eventual public position inherit a church that survived politically and legally, with temples, sealings, and a workable account of why the doctrine and the practice diverged. They also carry costs: they are bound by covenant claims they cannot audit, their standing and their family sealings depend on leadership discretion, and the unresolved status of the doctrine is something they navigate privately. Leaving is possible but forfeits community, family claims, and the sealing promises they were raised on.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__prophetic_override_reading, mainstream_member_generations, beneficiary,
    organized, generational, constrained, global).

% Women sealed in plural marriages, and their children, had no legal standing as wives or heirs under American law. After 1890 many households lost public acknowledgment or support; husbands were sometimes told to separate or live apart, and family status had to be kept quiet. They had little voice in the decision, and their material support, reputation, and family claims depended on the leaders who made it.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__prophetic_override_reading, plural_wives_and_children, payer,
    powerless, biographical, trapped, regional).

% Men and women who entered or continued plural sealings between 1890 and 1904 did so in places and cases where leadership sanctioned it, in Utah, Canada, and Mexico. After the Second Manifesto they were told the practice had ended, and some were excommunicated or called as witnesses against each other. They had believed they were obeying the same authority that later condemned them; the remaining options were silence, renunciation, or removal.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__prophetic_override_reading, post_manifesto_practitioners, payer,
    moderate, biographical, constrained, regional).

% Members who held that the covenant was permanent and not subject to prophetic change objected publicly or practiced privately; after 1904 they were excommunicated, and their descendants formed separate fundamentalist congregations. They were removed from the body that decides, and they remain outside it because their reading treats the 1890 declaration as a betrayal of the founding revelation rather than a legitimate development of it.
narrative_ontology:constraint_stakeholder(eternal_marriage_covenant__prophetic_override_reading, doctrinal_absolutists_excommunicated, excluded,
    powerless, civilizational, identity_locked, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(eternal_marriage_covenant__prophetic_override_reading, lds_church_institution).
narrative_ontology:fixing_cost_class(eternal_marriage_covenant__prophetic_override_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides one authoritative way for a community holding two contradictory canonized commitments (an eternal requirement of plural marriage and a declaration ending it) to resolve which one governs without splitting into rival claimants to the founding revelation.
% TRANSFER_FUNCTION: Moves interpretive authority over the covenant, and the legitimacy that rides on it, from a canonized record to the living office-holder; shifts the costs of the resulting practice change onto the households organized around the earlier mandate; and delivers formal legal compliance to the federal government.
% ABSENT_VOICES: Plural wives, post-manifesto practitioners, and absolutists who held the earlier reading were not in the deliberative room. They are governed by the decision, and after 1904 the last group is subject to removal from membership. The federal government was present as a coercive force, not as a participant in the covenant; the people the covenant governed were the ones absent from its revision.
% DISAPPEARANCE_RATIONALE: Without an authority able to supersede a canonized revelation, the community would face two incompatible canonized commitments with no legitimate adjudicator. The likely outcome is the one that actually occurred among those who rejected the override: schism into rival groups each claiming the founding revelation, which is what the arrangement exists to prevent.
% FOUNDING_PROBLEM: How a community claiming continuous divine authority reconciles a canonized command with conditions that make continued obedience unsustainable, without conceding that the earlier revelation was false.
% FOUNDING_PROBLEM_CORROBORATION: Historians of American religion and legal historians date the 1890 declaration against the Edmunds-Tucker disincorporation upheld months earlier, attesting that the external problem was legal and political rather than purely doctrinal. The church's own canon attests the recurrence: continuing revelation has been invoked since for other practice changes (Official Declaration 2, 1978). Fundamentalist dissenters attest from the other side that the problem was deferred rather than solved, since the doctrine remains canonized. No source outside the benefiting parties attests that the 1890 problem was fully resolved.
narrative_ontology:disappearance_verdict(eternal_marriage_covenant__prophetic_override_reading, world_rearranges).
narrative_ontology:founding_problem_status(eternal_marriage_covenant__prophetic_override_reading, live).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(eternal_marriage_covenant__prophetic_override_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(eternal_marriage_covenant__prophetic_override_reading, 'none', 1).
narrative_ontology:epsilon_provenance(eternal_marriage_covenant__prophetic_override_reading, 0.55, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(eternal_marriage_covenant__prophetic_override_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(eternal_marriage_covenant__prophetic_override_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(eternal_marriage_covenant__prophetic_override_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Base extractiveness is 0.55: the arrangement is genuinely hybrid, converting the costs of a doctrinal reversal into institutional continuity while also resolving a real collective-action problem. Suppression is 0.62 because persistence depended on active enforcement in both phases, federal before 1890 and internal afterward. Theater is 0.45 because for fourteen years the public declaration and the sanctioned private practice diverged while the canon stayed unchanged. Accessibility collapse is 0.6: exit existed but forfeited family sealing, community, and standing, so alternatives were costly rather than absent. Resistance is 0.45: federal prosecution before 1890, absolutist dissent, and post-manifesto continuation after it. The temporal series uses one shared grid (1882, 1887, 1890, 1893, 1896, 1904, 1910) so every metric is authored at every examined point. The pattern is not cyclical but two-phased: suppression_requirement peaks in 1887 with disincorporation and receivership and peaks again in 1904 with internal enforcement, while theater_ratio rises from 1890 to 1904 as declaration diverged from practice and falls only slightly as enforcement made the public position real. base_extractiveness does not track suppression: it stays high through the 1890s because the costs of the change fell on households regardless of who was enforcing. The declared coordination type is identity_coordination, and the identity framing here is not merely a cover story, since the community genuinely needs a boundary between those who hold the covenant and those who do not; but the coupling between institutional power and universal scope is exactly where a cover story would hide, so the omega set keeps the sincerity question open.
 *
 * PERSPECTIVAL GAP:
 *   The institutional-power seat is not homogeneous. The federal enforcement seat has arbitrage-grade optionality: it can intensify or relax and bears almost none of the costs, so it sits near the pure-beneficiary end. The church institution shares the same power atom and nominal scope but was itself the object of prosecution, disincorporation, and property seizure before 1893; it is simultaneously a beneficiary of the override and a target of the coercion that occasioned it. The living prophet holds institutional power with a biographical horizon: his decisions are made within one lifetime while their costs run through generations of the membership. The payer seats have no horizon beyond their own lives and no exit at all: plural wives were legally invisible and materially dependent. The schema's override surface keys on power atom, so it cannot separate the church from the federal enforcer; that difference is recorded in the seat descriptions and in the suppression_source omega rather than forced into one d value.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries: the institutional church (retains property, corporate existence, and the authority to define the covenant), mainstream member generations (inherit a coherent church and workable standing), and federal enforcement (collects formal compliance). Victims: plural wives and children (bear the costs with trapped exit), post-manifesto practitioners (sanctioned then condemned, constrained exit). The agenda-setter seat is dual: it collects and it administers. The excluded seat would object but was removed from the conversation, so its directionality is high while its voice is zero. The federal seat's gain is derivative of the church's: the state collected the policy outcome, while the church collected the authority and property that the policy outcome made survivable, which is why gain_flow names the church rather than the state or 'diffuse'. Scope matters here: payer seats are regional (Utah, the surrounding states, and the colonies) while the institution and the membership are global, so the same decision has very different reach from different seats.
 *
 * MANDATROPHY ANALYSIS:
 *   The mandate of the 1890 declaration was to end the practice; by 1904 the practice had not ended, and by 1910 it had. A reading that took only the public declaration would call this a voluntary community solving a legal problem. A reading that took only the costs to wives and to practitioners later excommunicated would call it a pure extraction. The tangled_rope claim keeps both: the coordination function is real (the alternative is schism in which rival claimants each hold part of the canon), and the asymmetric transfer is real (institutional continuity was purchased with the households' standing and with the religious standing of those who obeyed the earlier mandate). The mandatrophy question is whether the coordination function still justifies the arrangement now that the legal pressure is gone; the founding problem is declared live because the mechanism has been used again since (1978), while the specific problem it addressed in 1890 is dead.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_underdetermination,
    'This constraint is one reading of the eternal_marriage_covenant kernel: where is the disagreement among readings located, and what would a sibling reading change structurally?',
    'Compare against the sibling readings. The disagreement is located in the premise about what D&C 132 states: an immutable requirement, an administered practice, or a doctrine preserved while practice yields to law. Adopting a sibling''s premise changes which agents are beneficiaries and which are payers.',
    'Under immutable_commandment_reading the beneficiary/victim structure inverts: the leadership that suspended the practice becomes the party imposing costs on the faithful, and effective extractiveness rises toward the snare end. Under temporal_accommodation_reading extraction is lower because the doctrine is explicitly preserved and the change is framed as obedience to law rather than supersession.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Kernel-reading under-determination: this is the prophetic_override_reading among three readings.').

omega_variable(
    sincerity_of_the_supersession,
    'Was the 1890 declaration received by the leadership as genuine revelation, or was it a political decision later given doctrinal framing?',
    'Archival comparison of Woodruff''s diaries and the September-October 1890 council minutes against the timing of the Supreme Court''s upholding of the Edmunds-Tucker disincorporation.',
    'If instrumental, the coordination account is a cover and effective extractiveness against the practitioners rises; if sincere, the coordination function (resolving canonical conflict) is real and the tangled structure holds. Most likely both are partly true, which is what the reading''s own account has to accommodate.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(sincerity_of_the_supersession, empirical, 'Sincerity versus instrumentality of the supersession decision.').

omega_variable(
    manifesto_scope_ambiguity,
    'Did the 1890 declaration end plural marriage or only pledge obedience to law, and what did leadership intend between 1890 and 1904?',
    'Count post-1890 plural sealings in church records and compare with leadership statements and the 1904 Second Manifesto.',
    'If the practice continued under sanction, theater_ratio and the costs borne by post_manifesto_practitioners are higher than the public account suggests, and the supersession was staged rather than immediate.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(manifesto_scope_ambiguity, empirical, 'Whether the supersession was immediate or staged over fourteen years.').

omega_variable(
    payer_population_denominator,
    'How many plural wives and children were left without legal standing or support after 1890, and how did they fare materially?',
    'Census linkage, probate records, and family genealogies for Utah and the surrounding states and colonies.',
    'Changes the weight of the payer seats relative to the institutional beneficiary: a small and well-supported population would lower measured extractiveness, a large and impoverished one would raise it.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(payer_population_denominator, empirical, 'Size and condition of the cost-bearing population.').

omega_variable(
    suppression_source,
    'After 1890, is the suppression of plural marriage primarily federal coercion or internal church discipline?',
    'Compare federal prosecution rates 1890-1904 with excommunication and disciplinary records 1904-1910.',
    'If internal, the constraint is largely self-administered and the institution''s role as agenda-setter grows; if federal, the institution was mainly a target and its directionality moves toward the target end. The measurements show the handoff, not a resolution of the proportions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_source, empirical, 'Who enforces the covenant after the public declaration.').

omega_variable(
    survival_as_justification,
    'Is the preservation of the institution a sufficient reason to override a command the institution had taught as eternal?',
    'Normative argument; not settleable by data. It is settled by what one takes the purpose of a church to be: a vehicle for eternal requirements, or a community whose survival is itself a good.',
    'If yes, this reading is a coordination mechanism and leans toward rope; if no, the override is a transfer from the faithful to the institution and leans toward snare. The claimed type sits between the two positions.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(survival_as_justification, preference, 'Whether institutional survival justifies supersession.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(eternal_marriage_covenant__prophetic_override_reading, 1882, 1910).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(eter_tr_t1882, eternal_marriage_covenant__prophetic_override_reading, theater_ratio, 1882, 0.18).
narrative_ontology:measurement(eter_tr_t1887, eternal_marriage_covenant__prophetic_override_reading, theater_ratio, 1887, 0.22).
narrative_ontology:measurement(eter_tr_t1890, eternal_marriage_covenant__prophetic_override_reading, theater_ratio, 1890, 0.32).
narrative_ontology:measurement(eter_tr_t1893, eternal_marriage_covenant__prophetic_override_reading, theater_ratio, 1893, 0.38).
narrative_ontology:measurement(eter_tr_t1896, eternal_marriage_covenant__prophetic_override_reading, theater_ratio, 1896, 0.44).
narrative_ontology:measurement(eter_tr_t1904, eternal_marriage_covenant__prophetic_override_reading, theater_ratio, 1904, 0.5).
narrative_ontology:measurement(eter_tr_t1910, eternal_marriage_covenant__prophetic_override_reading, theater_ratio, 1910, 0.45).

% Extraction over time
narrative_ontology:measurement(eter_be_t1882, eternal_marriage_covenant__prophetic_override_reading, base_extractiveness, 1882, 0.42).
narrative_ontology:measurement(eter_be_t1887, eternal_marriage_covenant__prophetic_override_reading, base_extractiveness, 1887, 0.5).
narrative_ontology:measurement(eter_be_t1890, eternal_marriage_covenant__prophetic_override_reading, base_extractiveness, 1890, 0.58).
narrative_ontology:measurement(eter_be_t1893, eternal_marriage_covenant__prophetic_override_reading, base_extractiveness, 1893, 0.55).
narrative_ontology:measurement(eter_be_t1896, eternal_marriage_covenant__prophetic_override_reading, base_extractiveness, 1896, 0.51).
narrative_ontology:measurement(eter_be_t1904, eternal_marriage_covenant__prophetic_override_reading, base_extractiveness, 1904, 0.57).
narrative_ontology:measurement(eter_be_t1910, eternal_marriage_covenant__prophetic_override_reading, base_extractiveness, 1910, 0.55).

% Suppression requirement over time
narrative_ontology:measurement(eter_su_t1882, eternal_marriage_covenant__prophetic_override_reading, suppression_requirement, 1882, 0.5).
narrative_ontology:measurement(eter_su_t1887, eternal_marriage_covenant__prophetic_override_reading, suppression_requirement, 1887, 0.78).
narrative_ontology:measurement(eter_su_t1890, eternal_marriage_covenant__prophetic_override_reading, suppression_requirement, 1890, 0.72).
narrative_ontology:measurement(eter_su_t1893, eternal_marriage_covenant__prophetic_override_reading, suppression_requirement, 1893, 0.55).
narrative_ontology:measurement(eter_su_t1896, eternal_marriage_covenant__prophetic_override_reading, suppression_requirement, 1896, 0.42).
narrative_ontology:measurement(eter_su_t1904, eternal_marriage_covenant__prophetic_override_reading, suppression_requirement, 1904, 0.66).
narrative_ontology:measurement(eter_su_t1910, eternal_marriage_covenant__prophetic_override_reading, suppression_requirement, 1910, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(eternal_marriage_covenant__prophetic_override_reading, identity_coordination).
narrative_ontology:affects_constraint(eternal_marriage_covenant__prophetic_override_reading, eternal_marriage_covenant__immutable_commandment_reading).
narrative_ontology:affects_constraint(eternal_marriage_covenant__prophetic_override_reading, eternal_marriage_covenant__temporal_accommodation_reading).

% DUAL FORMULATION NOTE:
% Family of readings over one kernel: the eternal_marriage_covenant is a single stabilized commitment (D&C 132 plus the 1890 declaration) that different parties read differently. Each reading is a separate constraint with its own epsilon, beneficiary/victim structure, and stakeholders; they are linked here rather than averaged into one story. The epsilon values differ because the standing arrangement looks different under each reading's own account: this reading sees an administered practice with a real coordination function, the immutable_commandment_reading sees a suspended requirement imposed on the faithful, and the temporal_accommodation_reading sees a doctrine preserved while practice yields to law.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
