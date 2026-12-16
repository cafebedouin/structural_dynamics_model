% ============================================================================
% CONSTRAINT STORY: derivative_work_statutory_boundary__enclosure_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-07-26
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_derivative_work_statutory_boundary__enclosure_reading, []).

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
 *   constraint_id: derivative_work_statutory_boundary__enclosure_reading
 *   human_readable: Derivative-Work Enclosure Reading: Any Incorporation of Protected Expression Requires Pre-Creation Authorization
 *   domain: legal/intellectual_property
 *
 * SUMMARY:
 *   The derivative-work right is a kernel: one statutory commitment (17
 *   U.S.C. 106(2), with 'derivative work' defined in 101) that different
 *   parties read differently. This story is the enclosure reading: any use of
 *   copyrighted expression in creating new work constitutes preparation of a
 *   derivative work, so downstream creation requires authorization before it
 *   happens. The referent of epsilon is the standing arrangement under this
 *   reading (pre-creation licensing enforced by injunction, statutory
 *   damages, and platform takedown), not some alternative the reading would
 *   prefer. Sibling readings instantiate different constraints from the same
 *   text: the coordination reading (only fixed recastings substantially
 *   incorporating original expression count; transformative intermediate uses
 *   are non-infringing) and the hybrid carveout reading (non-commercial
 *   transformative use permitted; commercial use requires authorization).
 *   Because the governed use spaces differ, each reading is authored as its
 *   own epsilon-invariant constraint and linked through
 *   network.affects_constraints rather than averaged into one.
 *
 * KEY AGENTS:
 *   - incumbent_rights_holders: primary beneficiary (institutional/arbitrage) - collects licensing revenue and controls adaptation markets
 *   - licensing_collectives: beneficiary (organized/constrained) - administers the licensing pool the boundary creates
 *   - platform_intermediaries: agenda setter (institutional/constrained) - enforces the boundary at scale through takedown and content deals
 *   - statutory_authority_and_courts: agenda setter (institutional/constrained) - enacts and interprets the boundary under treaty and precedent
 *   - independent_creators: primary target (powerless/constrained) - must clear rights before creating, cannot litigate
 *   - downstream_innovators: target (organized/constrained) - faces hold-up pricing after product commitment
 *   - research_and_ai_developers: target (organized/constrained) - pipelines treat copies as derivative preparations
 *   - library_and_education_consortium: target and excluded seat (organized/constrained) - presumptively licensing-dependent, absent from negotiations
 *   - remix_and_fan_communities: excluded (powerless/constrained) - create entirely from existing expression, no representation
 *   - ip_scholars_and_economists: analytical observer (analytical/analytical) - measures substitution versus rent
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(derivative_work_statutory_boundary__enclosure_reading, 0.82).
domain_priors:suppression_score(derivative_work_statutory_boundary__enclosure_reading, 0.78).
domain_priors:theater_ratio(derivative_work_statutory_boundary__enclosure_reading, 0.42).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__enclosure_reading, extractiveness, 0.82).
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__enclosure_reading, suppression_requirement, 0.78).
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__enclosure_reading, theater_ratio, 0.42).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__enclosure_reading, accessibility_collapse, 0.62).
narrative_ontology:constraint_metric(derivative_work_statutory_boundary__enclosure_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(derivative_work_statutory_boundary__enclosure_reading, snare).
narrative_ontology:human_readable(derivative_work_statutory_boundary__enclosure_reading, "Derivative-Work Enclosure Reading: Any Incorporation of Protected Expression Requires Pre-Creation Authorization").
narrative_ontology:topic_domain(derivative_work_statutory_boundary__enclosure_reading, "legal/intellectual_property").

domain_priors:requires_active_enforcement(derivative_work_statutory_boundary__enclosure_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(derivative_work_statutory_boundary__enclosure_reading, '173d39ed-825c-4fc0-be50-1f8fd818dbd7').
narrative_ontology:cs_kernel_codification('173d39ed-825c-4fc0-be50-1f8fd818dbd7', fixed_text).
narrative_ontology:cs_authority_grounding('173d39ed-825c-4fc0-be50-1f8fd818dbd7', lineage).
narrative_ontology:cs_interpretation_layer_present('173d39ed-825c-4fc0-be50-1f8fd818dbd7').
narrative_ontology:cs_reading_relation('173d39ed-825c-4fc0-be50-1f8fd818dbd7', derivative_work_statutory_boundary__coordination_reading, forecloses).
narrative_ontology:cs_reading_relation('173d39ed-825c-4fc0-be50-1f8fd818dbd7', derivative_work_statutory_boundary__hybrid_carveout_reading, influences).
narrative_ontology:cs_axiom('173d39ed-825c-4fc0-be50-1f8fd818dbd7', foundational, any_incorporation_of_expression_prepares_derivative_work).
narrative_ontology:cs_axiom_status(any_incorporation_of_expression_prepares_derivative_work, holdable).
narrative_ontology:cs_axiom_grounding('173d39ed-825c-4fc0-be50-1f8fd818dbd7', any_incorporation_of_expression_prepares_derivative_work, conventional).
narrative_ontology:cs_axiom('173d39ed-825c-4fc0-be50-1f8fd818dbd7', secondary, pre_creation_authorization_is_the_only_adequate_remedy).
narrative_ontology:cs_axiom_status(pre_creation_authorization_is_the_only_adequate_remedy, holdable).
narrative_ontology:cs_axiom_grounding('173d39ed-825c-4fc0-be50-1f8fd818dbd7', pre_creation_authorization_is_the_only_adequate_remedy, instrumental).
narrative_ontology:cs_created_at('173d39ed-825c-4fc0-be50-1f8fd818dbd7', '').
narrative_ontology:cs_kernel_id(derivative_work_statutory_boundary__enclosure_reading, derivative_work_statutory_boundary).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__enclosure_reading, incumbent_rights_holders).
narrative_ontology:constraint_beneficiary(derivative_work_statutory_boundary__enclosure_reading, licensing_collectives).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__enclosure_reading, independent_creators).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__enclosure_reading, downstream_innovators).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__enclosure_reading, research_and_ai_developers).
narrative_ontology:constraint_victim(derivative_work_statutory_boundary__enclosure_reading, library_and_education_consortium).
narrative_ontology:constraint_vindicates(derivative_work_statutory_boundary__enclosure_reading, authorial_adaptation_control_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Studios, publishers, labels, software vendors, and estate-controlled catalogs that own the exclusive right to prepare derivative works. The enclosure reading maximizes the reach of their catalogs: every downstream use of protected expression becomes a licensing event they can price, refuse, or trade. They choose jurisdictions and forums for enforcement, so exit from any particular legal regime costs them little while exit from the right itself would cost them a great deal.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, incumbent_rights_holders, beneficiary,
    institutional, generational, arbitrage, global).

% Collecting societies, reproduction-rights organizations, and transactional clearinghouses that administer licenses on behalf of right holders. The wider the derivative-work boundary, the larger the set of uses inside their mandate and the larger the pool whose administration they take a share of. Their organizational existence is defined by the scope of the right, so they are structurally committed to the enclosure reading and cannot exit the position without exiting the institution.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, licensing_collectives, beneficiary,
    organized, generational, constrained, national).

% Hosting, distribution, and app-store platforms that run notice-and-takedown machinery and negotiate blanket content deals. They adjudicate the boundary in practice, thousands of times a day, by removing material on notice before any court sees it. Enforcement costs fall on them, but so do licensed catalog access and the safe harbor that rewards compliance; exiting the role would mean losing safe harbor and the user base that depends on content availability.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, platform_intermediaries, agenda_setter,
    institutional, generational, constrained, global).

% Congress, which enacted the derivative-work right, and the courts, which interpret it case by case. They are bound by treaty obligations and by accumulated precedent, so the boundary moves incrementally. Under the enclosure reading, courts certify the boundary right holders assert, treating any incorporation as preparation of a derivative work unless a statutory exception applies.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, statutory_authority_and_courts, agenda_setter,
    institutional, generational, constrained, national).

% Individual artists, writers, musicians, and remixers. Under the enclosure reading they must clear rights before making anything that quotes or builds on existing expression, or face injunction and statutory damages. They usually cannot afford clearance negotiations or litigation, so their practical choice is to avoid protected expression, create in the shadow of unenforced infringement, or stop. Leaving the field is the only exit they can actually exercise.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, independent_creators, payer,
    powerless, biographical, constrained, national).

% Software firms, media companies, and generative-AI developers whose products incorporate protected expression. They can afford licenses and lawyers, but they face hold-up pricing set after they have committed to a product, and pre-creation uncertainty about what a court will call derivative. They can relocate development or narrow product lines, but the catalogs they need are controlled by the incumbent right holders.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, downstream_innovators, payer,
    organized, biographical, constrained, global).

% Academic and industrial researchers whose pipelines copy, transform, and reproduce expression at scale. The enclosure reading treats intermediate copies and model outputs as derivative preparations, so they cannot proceed without authorization. They pay in licensing negotiations, legal uncertainty, dataset restrictions, and compliance overhead; they can change datasets or jurisdictions, but the scientific returns depend on the material the boundary covers.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, research_and_ai_developers, payer,
    organized, generational, constrained, global).

% Libraries, archives, museums, and educational institutions that digitize, preserve, and teach from protected works. Under the enclosure reading their activities are presumptively derivative preparations requiring authorization, and they are routinely absent from the licensing negotiations that set terms. They can rely on statutory exceptions only at the margins, and exiting digitization would mean abandoning their mission.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, library_and_education_consortium, payer,
    organized, generational, constrained, national).
narrative_ontology:stakeholder_secondary_role(derivative_work_statutory_boundary__enclosure_reading, library_and_education_consortium, excluded).

% Fan fiction writers, video editors, modders, and meme cultures whose work is built entirely out of existing expression. They are not represented at the licensing table and cannot absorb the transaction costs of clearance even where they would be willing to pay. Their only options are informal non-commercial distribution, platform takedowns, and abandonment.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, remix_and_fan_communities, excluded,
    powerless, biographical, constrained, global).

% Empirical legal scholars and economists who study how derivative-work scope affects follow-on creation, licensing markets, and substitution harms. They neither collect rents nor bear the injunction, but their evidence about which incorporations substitute for originals is what the boundary disputes turn on.
narrative_ontology:constraint_stakeholder(derivative_work_statutory_boundary__enclosure_reading, ip_scholars_and_economists, observer,
    analytical, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(derivative_work_statutory_boundary__enclosure_reading, incumbent_rights_holders).
narrative_ontology:fixing_cost_class(derivative_work_statutory_boundary__enclosure_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Establishes who may authorize reuse of an expression and how attribution and market segmentation are handled: a single right-holder gate replaces bilateral negotiation over every quotation, adaptation, and translation. The enclosure reading extends that gate to every incorporation of expression, on the argument that pre-clearance is what makes the coordination reliable.
% TRANSFER_FUNCTION: Moves licensing fees, control over adaptation and sequel markets, and the option value of unreleased reuse from downstream creators, researchers, and cultural institutions to rights holders and the collectives that administer their catalogs; it also moves enforcement costs onto platforms and the public purse.
% ABSENT_VOICES: Remix and fan communities, libraries and educators, independent creators without counsel, and researchers in low-resource institutions would object that most incorporation is non-substitutive and that pre-clearance is unattainable at their scale. They are absent from the licensing table and from the legislative drafting process, which is dominated by rights holders and platforms; their objections surface only in fair-use litigation, where they must defend after the fact.
% DISAPPEARANCE_RATIONALE: If the enclosure reading vanished overnight, licensing markets for quotation, adaptation, and training data would shrink sharply, platforms would stop removing material on notice at current volumes, and downstream product and research pipelines could proceed without pre-clearance. Rights holders would lose a major revenue stream and adaptation control, and courts would be flooded with the boundary questions the reading currently forecloses.
% FOUNDING_PROBLEM: Unauthorized adaptation and translation could substitute for the original work in its own market: a rival could retell the same story, port the same characters, or sell a competing version of the same expression, dividing the market for the original and undermining the incentive to create it.
% FOUNDING_PROBLEM_CORROBORATION: Rights holders attest that substitution harms are live, pointing to piracy and unauthorized sequels. Outside the beneficiary set, empirical legal scholars and the Copyright Office's fair-use studies show that many derivative uses (remix, interoperability, research) do not substitute for the original; library and education associations and economists studying follow-on markets attest the substitution problem is largely addressed while the enclosure reading reaches uses it never covered. The two attestations do not converge, which is why the status is contested.
narrative_ontology:disappearance_verdict(derivative_work_statutory_boundary__enclosure_reading, world_rearranges).
narrative_ontology:founding_problem_status(derivative_work_statutory_boundary__enclosure_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(derivative_work_statutory_boundary__enclosure_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(derivative_work_statutory_boundary__enclosure_reading, 'none', 1).
narrative_ontology:epsilon_provenance(derivative_work_statutory_boundary__enclosure_reading, 0.82, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(derivative_work_statutory_boundary__enclosure_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(derivative_work_statutory_boundary__enclosure_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(derivative_work_statutory_boundary__enclosure_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is high (0.82 at the end of the interval) because under the enclosure reading the license is owed for any incorporation, not only for market-substituting adaptation; the price is set by bargaining power rather than by the marginal cost of the use. Suppression is high (0.78): persistence depends on pre-creation enforcement (injunctions, statutory damages up to the statutory maximum per work, criminal liability for willful commercial use, platform account termination) rather than on users' preference for the boundary. Theater is moderate (0.42): adaptation-market protection is real for novels-to-film, translations, and sequels, but a growing share of enforcement is aimed at non-substitutive uses (research copies, remix, interoperability), where what is being defended is the licensing boundary rather than the founding function. Accessibility collapse is moderate (0.62): alternatives persist (fair use, independent creation, public domain, open licenses, foreign jurisdictions, non-expressive use) but are narrowed by the reading. Resistance is substantial (0.58): fair-use advocacy, AI developers, remix communities, libraries, and a significant minority of courts push back. The temporal series track rising extraction and rising suppression requirements as digital reproduction and takedown machinery made enforcement cheaper and licensing markets expanded; theater rises more slowly because the substitution rationale represents a shrinking share of actual enforcement. All three metrics are authored on one shared time grid so no point is backfilled.
 *
 * PERSPECTIVAL GAP:
 *   The same arrangement computes differently by seat. From incumbent_rights_holders and licensing_collectives, the constraint is the mechanism that makes their catalogs valuable and negotiable: authorization is a service, and the boundary is what they are owed. From independent_creators, research_and_ai_developers, and library_and_education_consortium, the identical structure is a gate that must be cleared before creation, priced by parties who control the underlying material, with remedies exceeding any individual's capacity to litigate. Platforms sit between: they administer the gate and bear its costs, and their safe harbor depends on administering it. The divergence is structural - it follows from power, exit options, and role - not from disagreement about facts.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries (incumbent_rights_holders, licensing_collectives) sit near the beneficiary end: the constraint subsidizes them by converting downstream use into licensable events. Victims (independent_creators, downstream_innovators, research_and_ai_developers, library_and_education_consortium) sit toward the target end: they bear both the transfer and the injunction. Exit modulation differentiates the victims: downstream innovators have some mobility (license, relocate, narrow products) while independent creators are effectively trapped by clearance and litigation costs. Platforms and statutory authorities are agenda setters rather than targets, though platforms also absorb enforcement costs.
 *
 * MANDATROPHY ANALYSIS:
 *   The reading is not pure rope: the adaptation-market coordination is genuine, but the enclosure reading extends the right far past the substitution problem that justified it, so the licensing apparatus keeps extracting for uses the founding problem never covered. Nor is it pure snare without residue: for translations, sequels, and adaptations that substitute in the same market, some authorization gate is doing real work. The snare classification is the claim that the coordination story now serves as cover for a pre-creation licensing regime whose gains concentrate on incumbents; the omega on substitution versus incorporation harm records the empirical question that would move the classification if resolved.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'Where is the structural disagreement among the enclosure, coordination, and hybrid readings located?',
    'Score the three readings against a common set of use cases (translation, sequel, remix, interoperability, training copy, commercial versus non-commercial) and identify which cases flip between readings.',
    'If the readings differ mainly on the commercial/non-commercial axis, the hybrid is the residual position; if they differ on the incorporation test itself, enclosure and coordination are the poles and the hybrid is unstable.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'This constraint is one reading of the derivative-work kernel; the omega records the committer structure.').

omega_variable(
    intermediate_copy_scope,
    'Does ''any use of copyrighted expression'' cover intermediate, non-expressive copies made in processing (training, caching, format shifting), or only fixed recastings in the produced work?',
    'Case law on intermediate copying and AI training, plus any statutory clarification of non-expressive use.',
    'If intermediate copies count, extraction reaches every computational use of protected data and epsilon sits near the top of its range; if only final fixed works count, the enclosure reading converges on the coordination reading for research uses and extraction drops substantially for those seats.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(intermediate_copy_scope, conceptual, 'Whether the enclosure extends to intermediate copies or only final recastings.').

omega_variable(
    substitution_vs_incorporation_harm,
    'Do non-substitutive incorporations (remix, interoperability, research) cause the market harm the derivative-work right was created to address?',
    'Empirical studies of follow-on markets, decomposition of licensing revenue, and comparison of substitution losses with clearance revenue.',
    'If harm is confined to substitution, most measured extraction is rent rather than coordination cost and the snare classification strengthens; if harm is broad, part of the extraction is the price of a genuine coordination function and the tangled-rope reading gains support.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(substitution_vs_incorporation_harm, empirical, 'Whether the extraction protects the founding problem or runs past it.').

omega_variable(
    enforcement_locus,
    'Is the measured suppression primarily statutory (courts, injunctions, statutory damages) or platform-contractual (takedown, terms of service, demonetization)?',
    'Compare takedown volumes and account terminations with infringement filings and damage awards.',
    'If suppression is mostly platform-contractual, the effective boundary is set by private intermediaries rather than courts, the accessible remedy is competition or contract law rather than copyright reform, and the operative agenda-setter seat shifts from statutory_authority_and_courts to platform_intermediaries.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(enforcement_locus, empirical, 'Statutory versus platform enforcement as the source of suppression.').

omega_variable(
    natural_entitlement_framing,
    'Is the enclosure reading a natural feature of authorship (an entitlement to control one''s creation) or a constructed statutory allocation that could be otherwise?',
    'Comparative statutory analysis of jurisdictions with narrower derivative-work rights that maintain productive creative markets.',
    'If the boundary is constructed rather than natural, the reading''s persistence is institutional and its classification is governed by who benefits from the construction; if natural, the extraction is intrinsic to authorship and the reading moves toward the natural-law end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(natural_entitlement_framing, conceptual, 'Natural entitlement versus statutory construction for the enclosure boundary.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(derivative_work_statutory_boundary__enclosure_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(deri_tr_t0, derivative_work_statutory_boundary__enclosure_reading, theater_ratio, 0, 0.2).
narrative_ontology:measurement(deri_tr_t6, derivative_work_statutory_boundary__enclosure_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(deri_tr_t12, derivative_work_statutory_boundary__enclosure_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(deri_tr_t18, derivative_work_statutory_boundary__enclosure_reading, theater_ratio, 18, 0.31).
narrative_ontology:measurement(deri_tr_t24, derivative_work_statutory_boundary__enclosure_reading, theater_ratio, 24, 0.37).
narrative_ontology:measurement(deri_tr_t30, derivative_work_statutory_boundary__enclosure_reading, theater_ratio, 30, 0.42).

% Extraction over time
narrative_ontology:measurement(deri_be_t0, derivative_work_statutory_boundary__enclosure_reading, base_extractiveness, 0, 0.55).
narrative_ontology:measurement(deri_be_t6, derivative_work_statutory_boundary__enclosure_reading, base_extractiveness, 6, 0.58).
narrative_ontology:measurement(deri_be_t12, derivative_work_statutory_boundary__enclosure_reading, base_extractiveness, 12, 0.62).
narrative_ontology:measurement(deri_be_t18, derivative_work_statutory_boundary__enclosure_reading, base_extractiveness, 18, 0.7).
narrative_ontology:measurement(deri_be_t24, derivative_work_statutory_boundary__enclosure_reading, base_extractiveness, 24, 0.77).
narrative_ontology:measurement(deri_be_t30, derivative_work_statutory_boundary__enclosure_reading, base_extractiveness, 30, 0.82).

% Suppression requirement over time
narrative_ontology:measurement(deri_su_t0, derivative_work_statutory_boundary__enclosure_reading, suppression_requirement, 0, 0.45).
narrative_ontology:measurement(deri_su_t6, derivative_work_statutory_boundary__enclosure_reading, suppression_requirement, 6, 0.52).
narrative_ontology:measurement(deri_su_t12, derivative_work_statutory_boundary__enclosure_reading, suppression_requirement, 12, 0.6).
narrative_ontology:measurement(deri_su_t18, derivative_work_statutory_boundary__enclosure_reading, suppression_requirement, 18, 0.68).
narrative_ontology:measurement(deri_su_t24, derivative_work_statutory_boundary__enclosure_reading, suppression_requirement, 24, 0.74).
narrative_ontology:measurement(deri_su_t30, derivative_work_statutory_boundary__enclosure_reading, suppression_requirement, 30, 0.78).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(derivative_work_statutory_boundary__enclosure_reading, enforcement_mechanism).
narrative_ontology:affects_constraint(derivative_work_statutory_boundary__enclosure_reading, derivative_work_statutory_boundary__coordination_reading).
narrative_ontology:affects_constraint(derivative_work_statutory_boundary__enclosure_reading, derivative_work_statutory_boundary__hybrid_carveout_reading).
narrative_ontology:affects_constraint(derivative_work_statutory_boundary__enclosure_reading, dmca_notice_and_takedown_regime).

% DUAL FORMULATION NOTE:
% Constraint family decomposition of the derivative-work kernel: enclosure_reading (this story), coordination_reading, and hybrid_carveout_reading are three constraints instantiated from one statutory commitment. They are linked rather than merged because their epsilon values differ - the enclosure reading governs the largest use space and extracts most, the coordination reading the smallest and extracts least, the hybrid sits between. Edges run from this reading to both siblings because decisions rendered under the enclosure reading are cited as authority in the disputes over the others.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
