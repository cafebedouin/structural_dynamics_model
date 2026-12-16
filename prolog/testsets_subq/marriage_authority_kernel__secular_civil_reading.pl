% ============================================================================
% CONSTRAINT STORY: marriage_authority_kernel__secular_civil_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_marriage_authority_kernel__secular_civil_reading, []).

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
 *   constraint_id: marriage_authority_kernel__secular_civil_reading
 *   human_readable: Secular Civil Marriage Authority (Special Marriage Act 1954, constitutional individual rights)
 *   domain: legal/constitutional/family
 *
 * SUMMARY:
 *   The secular civil reading holds that authority over marriage derives from
 *   the Special Marriage Act 1954 as interpreted through the constitutional
 *   guarantees of liberty, equality, and freedom of conscience, not from any
 *   community's personal law. It is one of five readings of the
 *   marriage_authority_kernel and this story is not the kernel: the
 *   hindu_codified, muslim_shariat, christian_canonical, and parsi_communal
 *   readings are separate constraints with their own epsilon values. The
 *   reading's self-presentation is that it is the most exit-permissive of the
 *   five: no conversion is required, both spouses get the same divorce
 *   grounds, and civil courts adjudicate. Its structural costs are equally
 *   specific: registration requires a thirty-day public notice that has
 *   preceded documented honor violence, personal law re-enters for succession
 *   (Section 21A after the 1976 amendment) and in custody and maintenance
 *   practice, and the Supreme Court's 2023 Supriyo holding confirmed that the
 *   individual-rights claim stops at the heterosexual conjugal pair. The
 *   reading is therefore claimed as tangled rope: a genuine coordination
 *   function and an asymmetric extraction running through the same machinery.
 *
 * KEY AGENTS:
 *   - civil_judiciary: agenda setter (institutional/constrained) -- interprets the Act against the Constitution and settles the notice question
 *   - registrar_of_marriages: frontline enforcer (institutional/constrained) -- posts notice, hears objections, registers or refuses
 *   - interfaith_and_intercaste_couples: beneficiary and target (moderate/constrained) -- gain the only cross-community legal form, bear the notice exposure
 *   - women_seeking_civil_divorce: beneficiary and target (powerless/constrained) -- gain equal divorce grounds in a civil forum, still subject to personal law on maintenance and custody
 *   - resource_poor_registering_couples: target (powerless/trapped) -- the notice reaches family directly and they have no practical route around it
 *   - women_leaving_community_law: target (powerless/trapped) -- ostracized, disinherited, exposed to honor violence
 *   - same_sex_couples: excluded target (powerless/trapped) -- sought registration under the Act and were refused in 2023
 *   - religious_personal_law_tribunals: displaced authority (institutional/constrained) -- outside the Act's jurisdiction but still the default forum
 *   - kin_and_caste_councils: informal veto (organized/constrained) -- no formal seat, effective power through objections and sanction
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(marriage_authority_kernel__secular_civil_reading, 0.48).
domain_priors:suppression_score(marriage_authority_kernel__secular_civil_reading, 0.52).
domain_priors:theater_ratio(marriage_authority_kernel__secular_civil_reading, 0.32).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__secular_civil_reading, extractiveness, 0.48).
narrative_ontology:constraint_metric(marriage_authority_kernel__secular_civil_reading, suppression_requirement, 0.52).
narrative_ontology:constraint_metric(marriage_authority_kernel__secular_civil_reading, theater_ratio, 0.32).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(marriage_authority_kernel__secular_civil_reading, accessibility_collapse, 0.45).
narrative_ontology:constraint_metric(marriage_authority_kernel__secular_civil_reading, resistance, 0.58).

% --- Constraint claim ---
narrative_ontology:constraint_claim(marriage_authority_kernel__secular_civil_reading, tangled_rope).
narrative_ontology:human_readable(marriage_authority_kernel__secular_civil_reading, "Secular Civil Marriage Authority (Special Marriage Act 1954, constitutional individual rights)").
narrative_ontology:topic_domain(marriage_authority_kernel__secular_civil_reading, "legal/constitutional/family").

domain_priors:requires_active_enforcement(marriage_authority_kernel__secular_civil_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(marriage_authority_kernel__secular_civil_reading, 'aafaef32-ac6c-415b-adbd-6b4585eb9db2').
narrative_ontology:cs_kernel_codification('aafaef32-ac6c-415b-adbd-6b4585eb9db2', formalized).
narrative_ontology:cs_authority_grounding('aafaef32-ac6c-415b-adbd-6b4585eb9db2', practice).
narrative_ontology:cs_interpretation_layer_present('aafaef32-ac6c-415b-adbd-6b4585eb9db2').
narrative_ontology:cs_reading_relation('aafaef32-ac6c-415b-adbd-6b4585eb9db2', marriage_authority_kernel__hindu_codified_reading, coexists_with).
narrative_ontology:cs_reading_relation('aafaef32-ac6c-415b-adbd-6b4585eb9db2', marriage_authority_kernel__muslim_shariat_reading, influences).
narrative_ontology:cs_reading_relation('aafaef32-ac6c-415b-adbd-6b4585eb9db2', marriage_authority_kernel__christian_canonical_reading, coexists_with).
narrative_ontology:cs_reading_relation('aafaef32-ac6c-415b-adbd-6b4585eb9db2', marriage_authority_kernel__parsi_communal_reading, coexists_with).
narrative_ontology:cs_axiom('aafaef32-ac6c-415b-adbd-6b4585eb9db2', foundational, conjugal_authority_derives_from_individual_legal_personhood).
narrative_ontology:cs_axiom_status(conjugal_authority_derives_from_individual_legal_personhood, holdable).
narrative_ontology:cs_axiom_grounding('aafaef32-ac6c-415b-adbd-6b4585eb9db2', conjugal_authority_derives_from_individual_legal_personhood, deontological).
narrative_ontology:cs_axiom('aafaef32-ac6c-415b-adbd-6b4585eb9db2', secondary, civil_marriage_carries_uniform_succession).
narrative_ontology:cs_axiom_status(civil_marriage_carries_uniform_succession, overridden).
narrative_ontology:cs_axiom_grounding('aafaef32-ac6c-415b-adbd-6b4585eb9db2', civil_marriage_carries_uniform_succession, conventional).
narrative_ontology:cs_reference_frame('aafaef32-ac6c-415b-adbd-6b4585eb9db2', individual_rights_primacy_framework).
narrative_ontology:cs_drift_state('aafaef32-ac6c-415b-adbd-6b4585eb9db2', post_supriyo_notice_litigation, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('aafaef32-ac6c-415b-adbd-6b4585eb9db2', '').
narrative_ontology:cs_kernel_id(marriage_authority_kernel__secular_civil_reading, marriage_authority_kernel).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__secular_civil_reading, interfaith_and_intercaste_couples).
narrative_ontology:constraint_beneficiary(marriage_authority_kernel__secular_civil_reading, women_seeking_civil_divorce).
narrative_ontology:constraint_victim(marriage_authority_kernel__secular_civil_reading, resource_poor_registering_couples).
narrative_ontology:constraint_victim(marriage_authority_kernel__secular_civil_reading, women_leaving_community_law).
narrative_ontology:constraint_victim(marriage_authority_kernel__secular_civil_reading, same_sex_couples).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(marriage_authority_kernel__secular_civil_reading, interfaith_and_intercaste_couples).
narrative_ontology:constraint_victim(marriage_authority_kernel__secular_civil_reading, women_seeking_civil_divorce).
narrative_ontology:constraint_vindicates(marriage_authority_kernel__secular_civil_reading, constitutional_individual_rights_primacy).
narrative_ontology:constraint_vindicates(marriage_authority_kernel__secular_civil_reading, secular_neutrality_in_marriage_registration).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Decides what the Act means: whether the thirty-day notice must reach parents, whether choosing the civil form waives personal law in custody and maintenance, and whether the marriage right extends to same-sex couples. High Courts have split on the notice question and family courts apply personal law unevenly in ancillary matters. The courts both administer the Act and enlarge their own jurisdiction over marriage by interpreting it.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__secular_civil_reading, civil_judiciary, agenda_setter,
    institutional, generational, constrained, national).

% Receives the notice, posts it publicly for thirty days, hears objections, and registers or refuses. Holds discretion over timing and documentation that is rarely reviewed. The exposure created by the posting is carried by the couple, not by the office; officials face no consequence when a notice provokes a family.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__secular_civil_reading, registrar_of_marriages, agenda_setter,
    institutional, biographical, constrained, regional).

% Gain the only legal form of marriage that requires neither party to convert nor to submit to a community forum. Also carry the public exposure: registration posts their names, parents are often reached, and the couple may lose inheritance, housing, and contact with kin. Once registered there is no un-exit from the arrangement.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__secular_civil_reading, interfaith_and_intercaste_couples, beneficiary,
    moderate, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority_kernel__secular_civil_reading, interfaith_and_intercaste_couples, payer).

% Use the Act for its equal divorce grounds and civil forum, avoiding a community tribunal. Still litigate maintenance and custody in forums that may apply personal law, and often face economic dependency while the case runs. The civil forum is the best available exit and a partial one.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__secular_civil_reading, women_seeking_civil_divorce, beneficiary,
    powerless, biographical, constrained, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority_kernel__secular_civil_reading, women_seeking_civil_divorce, payer).

% Register without a lawyer, without urban anonymity, and often from the same district as their families. The posted notice reaches kin directly, objections follow, and the couple has no practical way to relocate or litigate. Their cost of using the Act rises with their poverty, while the office's cost of posting stays flat.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__secular_civil_reading, resource_poor_registering_couples, payer,
    powerless, biographical, trapped, national).

% Marry outside their community and bear the exit price: loss of kin contact, inheritance claims, and often housing, with documented risk of honor violence and of false criminal complaints. The Act gives them a legal status but no protection from the people the status alienates them from.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__secular_civil_reading, women_leaving_community_law, payer,
    powerless, biographical, trapped, national).

% Sought registration under the same Act and were refused: the Supreme Court's 2023 Supriyo holding declined to recognize marriage or civil union while affirming cohabitation rights. They are governed by the Act's definition of who may use it without receiving any of its benefits, and remain outside the conversation that defines the right.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__secular_civil_reading, same_sex_couples, payer,
    powerless, biographical, trapped, national).
narrative_ontology:stakeholder_secondary_role(marriage_authority_kernel__secular_civil_reading, same_sex_couples, excluded).

% Formally outside the Act's jurisdiction, yet remain the default forum for the great majority of marriages. Their authority is not displaced by the civil code but bypassed by the couples who choose it; they lose no jurisdiction when a couple registers, and their interpretive authority over succession, custody, and maintenance often survives the registration.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__secular_civil_reading, religious_personal_law_tribunals, excluded,
    institutional, generational, constrained, national).

% Are formally outside the Act but exercise an effective veto through objections filed in the notice window, social sanction, and violence. They have something to say about every registering couple and no formal seat at the table; their power runs through the family rather than through the registrar.
narrative_ontology:constraint_stakeholder(marriage_authority_kernel__secular_civil_reading, kin_and_caste_councils, excluded,
    organized, generational, constrained, regional).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(marriage_authority_kernel__secular_civil_reading, diffuse).
narrative_ontology:fixing_cost_class(marriage_authority_kernel__secular_civil_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Solves a real collective-action problem: two people who do not share a community, or who reject their community's forum, need one legally recognized marriage, a record of it, and an exit route with equal grounds for both spouses. The Act supplies a single registrar, a single set of grounds, and a civil court, without requiring either party to convert.
% TRANSFER_FUNCTION: Moves adjudicative authority over marriage from religious tribunals and caste councils to civil registrars and courts; moves the social cost of that transfer onto the registering couple (public notice, family rupture, ostracism); and moves inheritance and maintenance claims between the couple and their kin, partly back to personal law by the 1976 succession amendment.
% ABSENT_VOICES: Same-sex and trans couples, who sought registration under the same Act and were refused by the 2023 Supriyo holding; women in unregistered marriages who have no record to enforce anything; poor couples in districts without legal aid who cannot sustain a court process; and the couple who never registers because a notice would reach their family. Personal-law tribunals and caste councils are formally excluded from the Act's jurisdiction but remain the effective authority over most marriages.
% DISAPPEARANCE_RATIONALE: If the Act and its constitutional grounding vanished overnight, interfaith and inter-caste couples would have no legal form of marriage except conversion or a community forum; women would lose the civil divorce forum with its equal grounds; registration records would vanish and maintenance claims would fall back on personal law and Section 125 of the criminal procedure code alone. The world would rearrange around personal law, not stay the same.
% FOUNDING_PROBLEM: From the Special Marriage Act 1872 through the 1954 Act: couples who did not share a religion, or who rejected their community's law, had no valid legal form of marriage, and women had no civil forum for divorce. The 1872 Act required renunciation of religion; the 1954 Act removed that and made the civil form available on the parties' own declaration.
% FOUNDING_PROBLEM_CORROBORATION: Litigants and civil-society groups attest the founding problem is still live (notice exposure, personal-law re-entry in ancillary matters), while the state and the senior judiciary attest it is substantially solved (a working registration system plus constitutional protection of the marriage right). Corroboration from outside the benefiting parties: High Court rulings striking down notice to parents, the Supreme Court's privacy holding (Puttaswamy 2017) and marriage-as-liberty holdings (Lata Singh 2006, Shafin Jahan 2018), and documented violence following notices. The state's own success claim is corroborated by no source outside the state.
narrative_ontology:disappearance_verdict(marriage_authority_kernel__secular_civil_reading, world_rearranges).
narrative_ontology:founding_problem_status(marriage_authority_kernel__secular_civil_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(marriage_authority_kernel__secular_civil_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(marriage_authority_kernel__secular_civil_reading, 'none', 1).
narrative_ontology:epsilon_provenance(marriage_authority_kernel__secular_civil_reading, 0.48, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(marriage_authority_kernel__secular_civil_reading_tests).

test(extraction_signature) :-
    domain_priors:base_extractiveness(marriage_authority_kernel__secular_civil_reading, E),
    E >= 0.46. % Ensures high-extraction Snare/Tangled territory.

:- end_tests(marriage_authority_kernel__secular_civil_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Extractiveness is authored at 0.48: the arrangement delivers a real legal form and a real civil forum, but the costs of using it -- public exposure, family rupture, partial exit from personal law, the 21/18 age asymmetry -- are carried by the parties rather than by the offices that impose them. Suppression is 0.52: the coercion is not principally state violence but the notice-and-objection machinery, the kin violence that follows it, and the persistence of personal law in ancillary matters; High Courts have split on whether the notice is mandatory, which is why the suppression trajectory rises through the 1980s-2010s and falls slightly after the privacy jurisprudence. Theater is 0.32: the secular claim is partly performative because the 1976 amendment restored community succession for couples married under the Act, so the form is civil while the substance returns to personal law; it is not mostly theatrical because the Act does real work for interfaith couples and divorcing women. Accessibility collapse is 0.45: alternatives exist (marry under personal law), but for interfaith couples the Act is the only route and once registered there is no un-exit. Resistance is 0.58: from kin and community, from personal-law establishments, and from litigants resisting the notice. The measurement grid uses one shared set of time points -- decades from enactment, final point 70 representing 2024 -- so every metric is authored at every examined point; the final point of each series matches the authored scalar. The claim is tangled rope while the metrics at the payer seats may compute toward snare: that divergence is the measurement, and neither the claim nor the metrics have been tuned to the other.
 *
 * PERSPECTIVAL GAP:
 *   From the constitutional court's seat the Act looks like a coordination achievement the state maintains at its own cost; from a registering couple's seat the same machinery looks like a surveillance gate that delivers them to their families; from a personal-law tribunal's seat it is an encroachment that converts jurisdiction into choice; from a woman's seat it is simultaneously the best available exit from an abusive marriage and a structure that returns her to personal law on maintenance and custody. These are not disagreements about facts but different structural positions, and the engine computes them from power, exit options, and role rather than from this prose.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are declared for interfaith_and_intercaste_couples and women_seeking_civil_divorce: they collect something real (a legal form, equal divorce grounds) without running the machinery. Victims are declared for resource_poor_registering_couples, women_leaving_community_law, and same_sex_couples: they bear the notice exposure, the ostracism of community exit, and the definitional exclusion respectively, and each appears in stakeholders with the payer role. The overlap between the beneficiary and victim populations is genuine and is modeled with secondary roles rather than collapsed, because the same person can be both. The civil judiciary and the registrar administer the arrangement and hold institutional power; personal-law tribunals and caste councils are formally outside it while retaining effective authority over most marriages. No directionality overrides are declared: the derivation from beneficiary/victim declarations plus exit options already distinguishes these seats, and a per-power-atom override could not separate the institutional actors (courts, registrars, tribunals) from one another without collapsing them.
 *
 * MANDATROPHY ANALYSIS:
 *   The founding problem -- no legal form of marriage across religious difference, and no civil forum for women's divorce -- is partly solved and partly outlived. The notice requirement was an administrative device against fraud and bigamy; its current function is closer to community notification, which is why the mandate earns contested status rather than live. Reading only from the couples' seat would mislabel the arrangement as pure extraction; reading only from the court's seat would mislabel it as pure coordination. The tangled-rope claim holds both because the same registrar's office that validates the marriage also publishes it. If the notice were struck down and ancillary matters moved to civil law, the arrangement would move toward rope; if the personal-law re-entry were extended, it would move toward snare.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    kernel_reading_location,
    'This constraint is one reading of the marriage_authority_kernel -- the secular_civil_reading. What would the sibling readings change structurally, and where is the disagreement located?',
    'Compare against the sibling constraints as separate stories: the disagreement is located in the authority atom (who may adjudicate marital status) and in the beneficiary/victim sets (women''s exit options, inter-religious couples'' access, inheritance), not in the empirical facts about marriage itself.',
    'If the kernel were read as a single commitment, epsilon would be averaged across readings and each reading''s invariant value lost; keeping them separate preserves the epsilon-invariance the framework requires.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_location, conceptual, 'Records that this story is one reading of the marriage_authority_kernel, not the kernel itself.').

omega_variable(
    notice_regime_constitutionality,
    'Is the thirty-day public notice and objection window under the Act''s registration provisions a necessary part of the civil marriage form, or an unconstitutional burden on privacy and liberty?',
    'A definitive constitutional ruling. High Courts have split: the Allahabad High Court has read the notice as mandatory in one line of cases and as non-mandatory in another, while the Punjab & Haryana and Delhi High Courts have held that publication to parents is not required.',
    'If the notice is held unconstitutional, suppression drops sharply and the reading moves toward rope; if upheld, the suppression measure is structural and persists independent of couple choice.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(notice_regime_constitutionality, empirical, 'Whether the public-notice regime is intrinsic to civil marriage or an unconstitutional burden.').

omega_variable(
    ancillary_personal_law_reentry,
    'After a marriage is registered under the Act, do custody, guardianship, adoption, and maintenance continue to be governed by the parties'' personal law in family courts?',
    'Systematic audit of family court practice across districts; the legal surface is Section 21A (succession), the Guardians and Wards Act, and maintenance under the criminal procedure code''s secular provision.',
    'If personal law re-enters in ancillary matters, the reading''s claim of exit from community law is partial and the theater ratio should be read as higher than authored; if civil law governs throughout, the reading delivers more of its claim.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(ancillary_personal_law_reentry, empirical, 'Whether the secular marriage really exits personal law or only the marriage ceremony.').

omega_variable(
    individual_rights_boundary,
    'What is the boundary of the individual rights this reading claims: does it include same-sex and trans couples, or only the heterosexual conjugal pair?',
    'The Supreme Court''s 2023 Supriyo holding (3:2, declining to recognize marriage or civil union for same-sex couples while recognizing cohabitation rights) and its aftermath in review and legislative responses.',
    'If the boundary is conjugal-heterosexual, same-sex couples are structurally victims of this reading and its beneficiary set is narrower than the individual-rights framing implies; if opened, the beneficiary set expands and the coordination claim strengthens.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(individual_rights_boundary, conceptual, 'Whether individual rights includes non-conjugal or same-sex couples.').

omega_variable(
    gender_equity_ranking,
    'Is this reading actually the highest gender-equity reading of the kernel, as its self-presentation claims?',
    'Comparative outcome study across the five readings: divorce access, maintenance and custody outcomes, succession shares, the 21/18 minimum-age asymmetry, and the share of suppression carried by women. The structural-versus-internalized suppression question is folded in: if women''s costs persist after the legal barrier is removed, part of the suppression is internalized and carried with them.',
    'If the ranking does not hold on outcomes, the claimed tangled rope is closer to a snare for women and the beneficiary declaration for women_seeking_civil_divorce must be weighted toward the payer role.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(gender_equity_ranking, empirical, 'Whether the civil forum really delivers higher gender equity than the sibling readings.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(marriage_authority_kernel__secular_civil_reading, 0, 70).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(marr_tr_t0, marriage_authority_kernel__secular_civil_reading, theater_ratio, 0, 0.08).
narrative_ontology:measurement(marr_tr_t10, marriage_authority_kernel__secular_civil_reading, theater_ratio, 10, 0.1).
narrative_ontology:measurement(marr_tr_t20, marriage_authority_kernel__secular_civil_reading, theater_ratio, 20, 0.12).
narrative_ontology:measurement(marr_tr_t30, marriage_authority_kernel__secular_civil_reading, theater_ratio, 30, 0.3).
narrative_ontology:measurement(marr_tr_t40, marriage_authority_kernel__secular_civil_reading, theater_ratio, 40, 0.31).
narrative_ontology:measurement(marr_tr_t50, marriage_authority_kernel__secular_civil_reading, theater_ratio, 50, 0.32).
narrative_ontology:measurement(marr_tr_t60, marriage_authority_kernel__secular_civil_reading, theater_ratio, 60, 0.32).
narrative_ontology:measurement(marr_tr_t70, marriage_authority_kernel__secular_civil_reading, theater_ratio, 70, 0.32).

% Extraction over time
narrative_ontology:measurement(marr_be_t0, marriage_authority_kernel__secular_civil_reading, base_extractiveness, 0, 0.34).
narrative_ontology:measurement(marr_be_t10, marriage_authority_kernel__secular_civil_reading, base_extractiveness, 10, 0.36).
narrative_ontology:measurement(marr_be_t20, marriage_authority_kernel__secular_civil_reading, base_extractiveness, 20, 0.42).
narrative_ontology:measurement(marr_be_t30, marriage_authority_kernel__secular_civil_reading, base_extractiveness, 30, 0.44).
narrative_ontology:measurement(marr_be_t40, marriage_authority_kernel__secular_civil_reading, base_extractiveness, 40, 0.46).
narrative_ontology:measurement(marr_be_t50, marriage_authority_kernel__secular_civil_reading, base_extractiveness, 50, 0.47).
narrative_ontology:measurement(marr_be_t60, marriage_authority_kernel__secular_civil_reading, base_extractiveness, 60, 0.5).
narrative_ontology:measurement(marr_be_t70, marriage_authority_kernel__secular_civil_reading, base_extractiveness, 70, 0.48).

% Suppression requirement over time
narrative_ontology:measurement(marr_su_t0, marriage_authority_kernel__secular_civil_reading, suppression_requirement, 0, 0.3).
narrative_ontology:measurement(marr_su_t10, marriage_authority_kernel__secular_civil_reading, suppression_requirement, 10, 0.32).
narrative_ontology:measurement(marr_su_t20, marriage_authority_kernel__secular_civil_reading, suppression_requirement, 20, 0.38).
narrative_ontology:measurement(marr_su_t30, marriage_authority_kernel__secular_civil_reading, suppression_requirement, 30, 0.44).
narrative_ontology:measurement(marr_su_t40, marriage_authority_kernel__secular_civil_reading, suppression_requirement, 40, 0.48).
narrative_ontology:measurement(marr_su_t50, marriage_authority_kernel__secular_civil_reading, suppression_requirement, 50, 0.5).
narrative_ontology:measurement(marr_su_t60, marriage_authority_kernel__secular_civil_reading, suppression_requirement, 60, 0.56).
narrative_ontology:measurement(marr_su_t70, marriage_authority_kernel__secular_civil_reading, suppression_requirement, 70, 0.52).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(marriage_authority_kernel__secular_civil_reading, identity_coordination).
narrative_ontology:affects_constraint(marriage_authority_kernel__secular_civil_reading, marriage_authority_kernel__hindu_codified_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__secular_civil_reading, marriage_authority_kernel__muslim_shariat_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__secular_civil_reading, marriage_authority_kernel__christian_canonical_reading).
narrative_ontology:affects_constraint(marriage_authority_kernel__secular_civil_reading, marriage_authority_kernel__parsi_communal_reading).

% DUAL FORMULATION NOTE:
% The marriage_authority_kernel decomposes into five readings, each a separate constraint with its own epsilon: hindu_codified (codified statute read by civil courts), muslim_shariat (religious authority through boards and qazis), christian_canonical (Indian Christian Marriage Act 1872), parsi_communal (Parsi Marriage and Divorce Act 1936), and secular_civil (Special Marriage Act 1954 plus constitutional rights). They share the kernel but not the authority structure, the beneficiary sets, or the exit options, so they must not be averaged into one story.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
