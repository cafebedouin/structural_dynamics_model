% ============================================================================
% CONSTRAINT STORY: woman_category__gender_identity_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_woman_category__gender_identity_reading, []).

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
 *   constraint_id: woman_category__gender_identity_reading
 *   human_readable: Woman Category Defined by Self-Identified Gender
 *   domain: law/social_policy/bioethics
 *
 * SUMMARY:
 *   The woman category is a kernel: a persisting commitment that different
 *   parties read differently, each reading instantiating a different
 *   constraint. This story authors the gender-identity reading, in which
 *   membership is determined by internal gender identity and a woman is
 *   anyone who identifies as a woman regardless of assigned sex at birth. The
 *   reading carries a genuine coordination function (one non-invasive
 *   criterion for access to women-designated institutions and records) and a
 *   genuine transfer (access to women-designated provision reassigned from a
 *   sex-at-birth criterion to a declared-identity criterion). It requires
 *   active enforcement because the competing reading is live and
 *   institutionalized elsewhere. Only this reading is generated here: the
 *   sex-biology and intersex-accommodation readings are separate constraints,
 *   not perspectives folded into this one.
 *
 * KEY AGENTS:
 *   - transgender_women_claimants: primary beneficiary (moderate/constrained) â receives category access and record consistency, retains a residual verification burden
 *   - gender_identity_policy_administrators: agenda setter and institutional beneficiary (institutional/mobile) â interprets and applies the criterion, expands with each policy adopted
 *   - sex_segregated_service_users: primary target (organized/constrained) â lose the ability to know who shares female-only provision
 *   - female_prisoners: trapped target (powerless/trapped) â no exit from shared facilities, no voice in the rule
 *   - female_athletes: constrained target (moderate/constrained) â eligibility decided by governing bodies, not by them
 *   - nonbinary_and_intersex_service_seekers: target (moderate/constrained) â binary declaration requirement survives the redefinition
 *   - competitive_sport_governing_bodies: agenda setter (institutional/mobile) â set eligibility sport by sport and bear the cost of any test
 *   - gender_critical_feminist_organizations: excluded voice (organized/constrained) â objection classified as discrimination rather than as a competing criterion
 *   - detransitioned_claimants: excluded voice (powerless/constrained) â experience bearing on regret, rarely represented in policy design
 *   - courts_and_human_rights_tribunals: analytical observer (institutional/analytical) â adjudicate from both directions and can install or remove either reading
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(woman_category__gender_identity_reading, 0.58).
domain_priors:suppression_score(woman_category__gender_identity_reading, 0.62).
domain_priors:theater_ratio(woman_category__gender_identity_reading, 0.34).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(woman_category__gender_identity_reading, extractiveness, 0.58).
narrative_ontology:constraint_metric(woman_category__gender_identity_reading, suppression_requirement, 0.62).
narrative_ontology:constraint_metric(woman_category__gender_identity_reading, theater_ratio, 0.34).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(woman_category__gender_identity_reading, accessibility_collapse, 0.52).
narrative_ontology:constraint_metric(woman_category__gender_identity_reading, resistance, 0.74).

% --- Constraint claim ---
narrative_ontology:constraint_claim(woman_category__gender_identity_reading, tangled_rope).
narrative_ontology:human_readable(woman_category__gender_identity_reading, "Woman Category Defined by Self-Identified Gender").
narrative_ontology:topic_domain(woman_category__gender_identity_reading, "law/social_policy/bioethics").

domain_priors:requires_active_enforcement(woman_category__gender_identity_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(woman_category__gender_identity_reading, 'dbdc7202-34b2-46ce-9299-2a4b2a147bff').
narrative_ontology:cs_kernel_codification('dbdc7202-34b2-46ce-9299-2a4b2a147bff', distributed).
narrative_ontology:cs_authority_grounding('dbdc7202-34b2-46ce-9299-2a4b2a147bff', practice).
narrative_ontology:cs_interpretation_layer_present('dbdc7202-34b2-46ce-9299-2a4b2a147bff').
narrative_ontology:cs_reading_relation('dbdc7202-34b2-46ce-9299-2a4b2a147bff', woman_category__sex_biology_reading, forecloses).
narrative_ontology:cs_reading_relation('dbdc7202-34b2-46ce-9299-2a4b2a147bff', woman_category__intersex_accommodation_reading, influences).
narrative_ontology:cs_axiom('dbdc7202-34b2-46ce-9299-2a4b2a147bff', foundational, self_identified_gender_determines_womanhood).
narrative_ontology:cs_axiom_status(self_identified_gender_determines_womanhood, holdable).
narrative_ontology:cs_axiom_grounding('dbdc7202-34b2-46ce-9299-2a4b2a147bff', self_identified_gender_determines_womanhood, deontological).
narrative_ontology:cs_axiom('dbdc7202-34b2-46ce-9299-2a4b2a147bff', secondary, self_identification_reduces_harm_relative_to_verification).
narrative_ontology:cs_axiom_status(self_identification_reduces_harm_relative_to_verification, holdable).
narrative_ontology:cs_axiom_grounding('dbdc7202-34b2-46ce-9299-2a4b2a147bff', self_identification_reduces_harm_relative_to_verification, empirically_contingent).
narrative_ontology:cs_reference_frame('dbdc7202-34b2-46ce-9299-2a4b2a147bff', self_determination_norm).
narrative_ontology:cs_drift_state('dbdc7202-34b2-46ce-9299-2a4b2a147bff', contemporary_legislative_backlash, gap(repudiation_pressure, substantial, true)).
narrative_ontology:cs_created_at('dbdc7202-34b2-46ce-9299-2a4b2a147bff', '').
narrative_ontology:cs_kernel_id(woman_category__gender_identity_reading, woman_category).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(woman_category__gender_identity_reading, transgender_women_claimants).
narrative_ontology:constraint_beneficiary(woman_category__gender_identity_reading, gender_identity_policy_administrators).
narrative_ontology:constraint_victim(woman_category__gender_identity_reading, sex_segregated_service_users).
narrative_ontology:constraint_victim(woman_category__gender_identity_reading, female_prisoners).
narrative_ontology:constraint_victim(woman_category__gender_identity_reading, female_athletes).
narrative_ontology:constraint_victim(woman_category__gender_identity_reading, nonbinary_and_intersex_service_seekers).
narrative_ontology:constraint_vindicates(woman_category__gender_identity_reading, self_determination_principle).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% People who identify as women but were assigned male at birth. The reading gives them access to women-designated documents, services, spaces, and the legal incidents of the category. Their recognition runs through administrative criteria they do not control and can be withdrawn by a policy reversal, so they remain dependent on the framework's continued legitimacy even while benefiting from it.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, transgender_women_claimants, beneficiary,
    moderate, biographical, constrained, national).

% Equality offices, document agencies, and human-rights bodies that draft, interpret, and apply the membership criteria. They process declarations, issue guidance, and absorb disputes by adjusting procedure rather than reopening the definition. Their remit and budget grow with each policy adoption, and they can move between agencies and jurisdictions more easily than the people they process.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, gender_identity_policy_administrators, agenda_setter,
    institutional, generational, mobile, national).
narrative_ontology:stakeholder_secondary_role(woman_category__gender_identity_reading, gender_identity_policy_administrators, beneficiary).

% Women who rely on female-only shelters, refuges, wards, and support services. Under this reading entry is determined by declaration rather than by sex, so they cannot know who shares the space, and objecting is treated as discriminatory. Many cannot use mixed provision safely; their practical alternatives are to forgo the service or to bear the risk.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, sex_segregated_service_users, payer,
    organized, biographical, constrained, national).

% Women confined in women's facilities who cannot choose whether to share housing, showers, or medical care with people admitted under identity criteria. They have almost no voice in the rules that determine this, and leaving is not an option available to them; their only recourse is litigation or outside advocacy.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, female_prisoners, payer,
    powerless, biographical, trapped, national).

% Competitors in women's sport categories that determine ranking, prize money, scholarships, and careers. Eligibility is set by governing bodies, not by them. Their choices are to compete under whatever criterion is adopted, to withdraw, or to organize objection, which has produced reversals in some sports and sanctions in others.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, female_athletes, payer,
    moderate, biographical, constrained, global).

% People whose identity or biology does not fit the two-category frame. The reading changes who counts as a woman but keeps a binary declaration requirement for access to single-sex provision, so they must still select a category that does not describe them, or be handled through exceptions they did not design.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, nonbinary_and_intersex_service_seekers, payer,
    moderate, biographical, constrained, national).

% Federations that write eligibility rules for women's categories sport by sport, balancing inclusion commitments, fairness claims, safety evidence, and legal exposure. They can shift rules between sports and jurisdictions, and they carry the cost of any test or criterion they adopt.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, competitive_sport_governing_bodies, agenda_setter,
    institutional, generational, mobile, global).

% Women's groups that argue sex-based protections should remain. Under this reading their objection is classified as discriminatory rather than as a competing membership criterion, so they are kept out of policy consultation and from some platforms and funding, though they retain public voice and litigation capacity in several jurisdictions.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, gender_critical_feminist_organizations, excluded,
    organized, generational, constrained, national).

% People who lived under a changed gender identity and later reversed it. Their experience bears directly on whether the criterion produces regret, but they are rarely represented in the bodies that design the policy, and their testimony is usually contested as an argument for restricting access.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, detransitioned_claimants, excluded,
    powerless, biographical, constrained, national).

% Adjudicate challenges to the membership rule from both directions: whether a definitional criterion excludes a protected class, whether sex-segregated provision serves a legitimate aim, and whether the criterion burdens other rights-holders. They hear every seat, and their remedies can install or remove either reading.
narrative_ontology:constraint_stakeholder(woman_category__gender_identity_reading, courts_and_human_rights_tribunals, observer,
    institutional, generational, analytical, national).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(woman_category__gender_identity_reading, transgender_women_claimants).
narrative_ontology:fixing_cost_class(woman_category__gender_identity_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Provides a single, non-invasive criterion for membership in women-designated legal categories and services, so that institutions can allocate access without anatomical inspection and individuals can hold records consistent with how they live.
% TRANSFER_FUNCTION: Moves access to women-designated spaces, records, quotas, and services from a sex-at-birth criterion to a declared-identity criterion; moves administrative authority and budget to the agencies that process declarations, and moves provision away from women who relied on sex-based allocation.
% ABSENT_VOICES: Incarcerated women, shelter users, and athletes whose sex-based provision is reassigned, along with gender-critical women's groups, would object that access rights are being traded against exclusion rights without their consent; under this reading that objection is classified as discriminatory testimony rather than as a competing membership claim, so they sit structurally outside the policy conversation. Detransitioners are similarly unrepresented.
% DISAPPEARANCE_RATIONALE: If the identity criterion vanished overnight, documents would revert to sex-at-birth records, sports categories, confinement, and shelters would re-segregate by sex, the administrative apparatus that processes declarations would lose its function, and claimants now recognized would lose access. The world would not stay the same; it would return to a differently contested arrangement, and the payers would recover provision they now share.
% FOUNDING_PROBLEM: Legal and institutional categories needed a membership criterion that did not require invasive anatomical or medical verification, and people whose lived identity did not match their birth assignment were excluded from recognition, services, and the legal incidents of womanhood.
% FOUNDING_PROBLEM_CORROBORATION: Transgender advocacy organizations and clinical bodies attest the problem is still live; women's sex-based advocacy groups, athletes' representatives, and prisoners' advocates attest that the recognition problem was substantially solved by other means and that this criterion created a new one; courts in several jurisdictions are split. No authority outside the benefiting parties attests the founding problem as uncontested.
narrative_ontology:disappearance_verdict(woman_category__gender_identity_reading, world_rearranges).
narrative_ontology:founding_problem_status(woman_category__gender_identity_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(woman_category__gender_identity_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(woman_category__gender_identity_reading, 'none', 1).
narrative_ontology:epsilon_provenance(woman_category__gender_identity_reading, 0.58, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(woman_category__gender_identity_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(woman_category__gender_identity_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(woman_category__gender_identity_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.58: moderate in identity-document policy, higher where sex-segregated provision is zero-sum (confinement, sport, shelters). Suppression is 0.62 because the criterion is carried by policy mandates, professional discipline, and speech norms that classify objection as discrimination, not by voluntary uptake alone. Theater is 0.34: the declaration procedure does real work in some domains and is close to ceremonial in others, where the label is applied and then ignored operationally. Accessibility collapse is 0.52: the sex-based alternative is live and available in many jurisdictions, but institutional exit for a service user is costly. Resistance is 0.74: the competing reading is organized, litigates, and has reversed policy in several sports and legislatures. The claim is tangled rope: the coordination function is real and the extraction is asymmetric, so neither pure coordination nor pure extraction is structurally accurate. All three temporal series share one time grid so no metric is silently backfilled from its end state.
 *
 * PERSPECTIVAL GAP:
 *   The seats should compute differently. From the agenda-setter seat the rule is procedural fairness: a declaration is processed, a record updated, nobody inspected. From the trapped payer seats the same rule decides who shares a shower or a cell, with no exit and no voice. From the claimant seat it is partial inclusion: access granted, dependency retained. From the excluded seat it is a rule that classifies their objection as the very harm it claims to remedy. The engine computes this divergence from power and exit options; the authored claim does not adjudicate it.
 *
 * DIRECTIONALITY LOGIC:
 *   Claimants and administrators are declared beneficiaries: the first receive access and record consistency, the second receive remit and budget. They sit nearer the beneficiary end, with the claimants' constrained exit keeping them short of it. Service users, prisoners, athletes, and nonbinary/intersex seekers are declared victims: each loses something in the reassignment, and their exit options run from constrained to trapped, which pushes them toward the full-target end. Prisoners sit closest to full target because trapped exit leaves no margin. Courts sit near the analytical midpoint: they neither collect nor pay, but their decisions redistribute both.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification question is whether this is coordination with asymmetric extraction (tangled rope) or extraction wearing a coordination story (snare). Three facts keep it on the tangled-rope side: the declaration procedure solves a real problem (record consistency without anatomical inspection), the beneficiary set includes the people the rule serves rather than only an administrative class, and the rule is contested by an organized competing reading rather than insulated from challenge. What would move it toward snare: residual gatekeeping staying high while the administrative beneficiaries captured the gains, or the sex-based alternative being administratively suppressed rather than argued against. What would move it toward rope: sex-segregated domains adopting domain-specific rules that separate access from exclusion, dropping the high-extractiveness component.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the woman_category kernel: what would change structurally if the sex_biology_reading were adopted instead?',
    'Author the sibling reading as a separate constraint story and compare the computed seat classifications; the readings share the kernel but not the membership criterion, so each is a distinct constraint with its own Îµ.',
    'Under the sex-biology reading the cost-bearing and benefiting seats would swap: claimants now receiving access would bear exclusion, while sex-segregated service users would recover exclusive provision. The Îµ values are indexed to the same referent but assessed by different lights, so they can pull in opposite directions.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Committer-structure omega: which sibling reading is instantiated and what a sibling would change.').

omega_variable(
    access_vs_exclusion_collision,
    'Can category access rights for people who identify as women coexist with sex-segregated exclusion rights for the users of female-only provision, or is the collision structural?',
    'Jurisdiction-level comparison where identity-based access and sex-based provision are separately legislated (documents versus confinement versus sport), plus service-level outcome data on safety, privacy, and participation.',
    'If the rights are separable per domain, the measured extractiveness is a design artifact and can be lowered by domain-specific rules; if they are not separable, extractiveness in sports eligibility and sex-segregated spaces stays at the high end regardless of the document-policy settlement.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(access_vs_exclusion_collision, conceptual, 'Whether access rights and exclusion rights are structurally separable across domains.').

omega_variable(
    verification_regress,
    'How much gatekeeping survives under self-identification, and who bears it?',
    'Administrative data on declaration requirements, waiting periods, documentation demands, and refusal rates across self-identification regimes, compared with medical-model regimes.',
    'If the residual burden is high, the suppression and extractiveness attributed to the claimant seat are understated and its beneficiary directionality should be moderated; if negligible, that seat sits closer to the full-beneficiary end.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(verification_regress, empirical, 'Residual gatekeeping burden under self-identification.').

omega_variable(
    domain_epsilon_variance,
    'Is the membership rule one constraint or several? Extraction differs sharply between identity-document policy (moderate) and sports eligibility or sex-segregated confinement (high).',
    'Apply the Îµ-invariance test per domain: if changing the observable (passport issuance versus sport eligibility) changes Îµ, the domains are separate constraints and should be authored as linked stories.',
    'If decomposed, this story covers the general membership rule and the sport and confinement rules become siblings linked by network.affects_constraints; the composite Îµ authored here would then be an average over distinct mechanisms rather than a property of one constraint.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(domain_epsilon_variance, conceptual, 'Îµ-invariance question across document policy, sport, and sex-segregated spaces.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(woman_category__gender_identity_reading, 0, 30).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(woma_tr_t0, woman_category__gender_identity_reading, theater_ratio, 0, 0.18).
narrative_ontology:measurement(woma_tr_t6, woman_category__gender_identity_reading, theater_ratio, 6, 0.22).
narrative_ontology:measurement(woma_tr_t12, woman_category__gender_identity_reading, theater_ratio, 12, 0.26).
narrative_ontology:measurement(woma_tr_t18, woman_category__gender_identity_reading, theater_ratio, 18, 0.29).
narrative_ontology:measurement(woma_tr_t24, woman_category__gender_identity_reading, theater_ratio, 24, 0.32).
narrative_ontology:measurement(woma_tr_t30, woman_category__gender_identity_reading, theater_ratio, 30, 0.34).

% Extraction over time
narrative_ontology:measurement(woma_be_t0, woman_category__gender_identity_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(woma_be_t6, woman_category__gender_identity_reading, base_extractiveness, 6, 0.4).
narrative_ontology:measurement(woma_be_t12, woman_category__gender_identity_reading, base_extractiveness, 12, 0.46).
narrative_ontology:measurement(woma_be_t18, woman_category__gender_identity_reading, base_extractiveness, 18, 0.51).
narrative_ontology:measurement(woma_be_t24, woman_category__gender_identity_reading, base_extractiveness, 24, 0.55).
narrative_ontology:measurement(woma_be_t30, woman_category__gender_identity_reading, base_extractiveness, 30, 0.58).

% Suppression requirement over time
narrative_ontology:measurement(woma_su_t0, woman_category__gender_identity_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(woma_su_t6, woman_category__gender_identity_reading, suppression_requirement, 6, 0.38).
narrative_ontology:measurement(woma_su_t12, woman_category__gender_identity_reading, suppression_requirement, 12, 0.45).
narrative_ontology:measurement(woma_su_t18, woman_category__gender_identity_reading, suppression_requirement, 18, 0.52).
narrative_ontology:measurement(woma_su_t24, woman_category__gender_identity_reading, suppression_requirement, 24, 0.58).
narrative_ontology:measurement(woma_su_t30, woman_category__gender_identity_reading, suppression_requirement, 30, 0.62).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(woman_category__gender_identity_reading, identity_coordination).
narrative_ontology:affects_constraint(woman_category__gender_identity_reading, woman_category__sex_biology_reading).
narrative_ontology:affects_constraint(woman_category__gender_identity_reading, woman_category__intersex_accommodation_reading).

% DUAL FORMULATION NOTE:
% The woman_category kernel decomposes into three readings, each a separate constraint with its own Îµ and its own beneficiary/victim structure: gender_identity (this story), sex_biology, and intersex_accommodation. The readings share the kernel but not the membership criterion, so they are not one constraint viewed from three angles.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
