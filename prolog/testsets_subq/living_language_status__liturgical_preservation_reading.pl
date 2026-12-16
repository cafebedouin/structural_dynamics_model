% ============================================================================
% CONSTRAINT STORY: living_language_status__liturgical_preservation_reading
% ============================================================================
% Version: 1.0 (Deferential Realism Core + Directionality + Boltzmann + Network)
% Logic: 6.0 (Indexed Tuple P,T,E,S + Sigmoid f(d) + Coupling + Purity + Network)
% Generated: 2026-08-03
% Status: [ACTIVE]
% ============================================================================

:- module(constraint_living_language_status__liturgical_preservation_reading, []).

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
    constraint_indexing:directionality_override/3,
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
 *   constraint_id: living_language_status__liturgical_preservation_reading
 *   human_readable: Liturgical-Preservation Criterion of Language Vitality
 *   domain: sociolinguistics/religious_studies/nationalism_studies
 *
 * SUMMARY:
 *   A language is living, on this reading, when its sacred texts are
 *   continuously recited, studied, and enacted in ritual: continuity of
 *   liturgical use is sufficient, and the presence of mother-tongue speakers
 *   is beside the point. The reading is historically the dominant Jewish
 *   criterion for Hebrew, elaborated over centuries of exilic transmission
 *   and administered by rabbinical authority. It is ONE reading of the
 *   living_language_status kernel. The native_generation_reading holds that
 *   only mother-tongue transmission counts and calls liturgical preservation
 *   the maintenance of a corpse; the literary_continuity_reading locates
 *   vitality in the capacity for new literary and intellectual production,
 *   citing Haskalah periodicals and modern Hebrew letters. The three are
 *   separate constraints with separate epsilon, not one constraint with a
 *   measurement parameter. This story is the liturgical reading alone,
 *   authored as the standing arrangement under contest: the criterion as it
 *   operates, not the reading's idealized self-description. The interval
 *   1780-1980 indexes the contest from early Haskalah to the consolidation of
 *   sovereign vernacular Hebrew.
 *
 * KEY AGENTS:
 *   - rabbinical_authority: Primary beneficiary and agenda-setter (institutional/constrained) - adjudicates what counts as authoritative use and holds the interpretive monopoly.
 *   - liturgical_congregants: Beneficiary and secondary payer (organized/constrained) - supply the continuous use the criterion counts, and bear its discipline.
 *   - secular_speech_community: Primary target (moderate/constrained) - speaks the language daily and is told this is not its life but its desecration.
 *   - women_liturgical_obligants: Secondary target (powerless/constrained) - recite within the structure but are excluded from the interpretive roles that certify.
 *   - secular_hebrew_literati: Excluded (moderate/constrained) - produce literature the criterion does not count.
 *   - sociolinguistics_research_community: Analytical observer (analytical/analytical) - measures vitality by domain and transmission; no power to confer status.
 */

/* ==========================================================================
   2. BASE PROPERTIES (DOMAIN PRIORS)
   ========================================================================== */

% --- Numerical metrics ---
domain_priors:base_extractiveness(living_language_status__liturgical_preservation_reading, 0.32).
domain_priors:suppression_score(living_language_status__liturgical_preservation_reading, 0.5).
domain_priors:theater_ratio(living_language_status__liturgical_preservation_reading, 0.3).

% --- Constraint metric facts (engine primary keys, must mirror domain_priors) ---
narrative_ontology:constraint_metric(living_language_status__liturgical_preservation_reading, extractiveness, 0.32).
narrative_ontology:constraint_metric(living_language_status__liturgical_preservation_reading, suppression_requirement, 0.5).
narrative_ontology:constraint_metric(living_language_status__liturgical_preservation_reading, theater_ratio, 0.3).

% --- NL Profile Metrics (required for mountain constraints) ---
narrative_ontology:constraint_metric(living_language_status__liturgical_preservation_reading, accessibility_collapse, 0.4).
narrative_ontology:constraint_metric(living_language_status__liturgical_preservation_reading, resistance, 0.45).

% --- Constraint claim ---
narrative_ontology:constraint_claim(living_language_status__liturgical_preservation_reading, tangled_rope).
narrative_ontology:human_readable(living_language_status__liturgical_preservation_reading, "Liturgical-Preservation Criterion of Language Vitality").
narrative_ontology:topic_domain(living_language_status__liturgical_preservation_reading, "sociolinguistics/religious_studies/nationalism_studies").

domain_priors:requires_active_enforcement(living_language_status__liturgical_preservation_reading).

% --- Commitment system structure ---
narrative_ontology:cs_story_uid(living_language_status__liturgical_preservation_reading, '67ce07dc-6c1d-4686-b78a-bc09cfee4abb').
narrative_ontology:cs_kernel_codification('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', fixed_text).
narrative_ontology:cs_authority_grounding('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', lineage).
narrative_ontology:cs_interpretation_layer_present('67ce07dc-6c1d-4686-b78a-bc09cfee4abb').
narrative_ontology:cs_reading_relation('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', living_language_status__native_generation_reading, forecloses).
narrative_ontology:cs_reading_relation('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', living_language_status__literary_continuity_reading, influences).
narrative_ontology:cs_axiom('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', foundational, liturgical_transmission_suffices_for_vitality).
narrative_ontology:cs_axiom_status(liturgical_transmission_suffices_for_vitality, holdable).
narrative_ontology:cs_axiom_grounding('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', liturgical_transmission_suffices_for_vitality, conventional).
narrative_ontology:cs_axiom('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', foundational, interpretive_authority_rests_with_ordained_custodians).
narrative_ontology:cs_axiom_status(interpretive_authority_rests_with_ordained_custodians, holdable).
narrative_ontology:cs_axiom_grounding('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', interpretive_authority_rests_with_ordained_custodians, theological).
narrative_ontology:cs_reference_frame('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', exilic_liturgical_continuity_framework).
narrative_ontology:cs_drift_state('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', contemporary_sovereign_vernacular, gap(practice_drift, substantial, true)).
narrative_ontology:cs_created_at('67ce07dc-6c1d-4686-b78a-bc09cfee4abb', '').
narrative_ontology:cs_kernel_id(living_language_status__liturgical_preservation_reading, living_language_status).

% --- Structural relationships ---
narrative_ontology:constraint_beneficiary(living_language_status__liturgical_preservation_reading, rabbinical_authority).
narrative_ontology:constraint_beneficiary(living_language_status__liturgical_preservation_reading, liturgical_congregants).
narrative_ontology:constraint_victim(living_language_status__liturgical_preservation_reading, secular_speech_community).
narrative_ontology:constraint_victim(living_language_status__liturgical_preservation_reading, women_liturgical_obligants).
% Derived from stakeholders[] roles (beneficiary->beneficiary, payer->victim;
% agent-gated; excluded derives nothing; deduped against the authored arrays).
narrative_ontology:constraint_victim(living_language_status__liturgical_preservation_reading, liturgical_congregants).
narrative_ontology:constraint_vindicates(living_language_status__liturgical_preservation_reading, continuous_liturgical_transmission_preserves_linguistic_competence).

/* ==========================================================================
   2b. STAKEHOLDER LAYER (OQ-83; roles from the DECLARED dial-set —
   see schemas/constraint_story_schema.json $defs/StakeholderRole and the
   attached residue ledger. Names are per-story and domain-specific; never
   standardized across readings (OQ-84).
   ========================================================================== */

% Judges which recitation, pronunciation, and study count as authoritative use of the sacred corpus, and by that judgment certifies whether the language is alive. Its standing rests on being the body whose continuity is treated as the language's continuity: it cannot adopt a rival standard without surrendering the ground of its authority. It receives deference, communal funding, and the final word in disputes over texts.
narrative_ontology:constraint_stakeholder(living_language_status__liturgical_preservation_reading, rabbinical_authority, agenda_setter,
    institutional, generational, constrained, global).
narrative_ontology:stakeholder_secondary_role(living_language_status__liturgical_preservation_reading, rabbinical_authority, beneficiary).

% Attend, recite, and study, supplying the continuous use that the criterion counts as life. They receive a shared textual world, communal belonging, and a high-prestige register that connects them to centuries of predecessors. They pay in required conformity of pronunciation and practice, in the authority's judgments over their competence, and in limits on using the language outside the sanctioned register. Leaving costs community membership, not merely a pastime.
narrative_ontology:constraint_stakeholder(living_language_status__liturgical_preservation_reading, liturgical_congregants, beneficiary,
    organized, generational, constrained, local).
narrative_ontology:stakeholder_secondary_role(living_language_status__liturgical_preservation_reading, liturgical_congregants, payer).

% Speaks and writes the language for everyday, civic, and creative purposes, and is told that this use is not the language's life but its desecration. Their daily transmission of the language to children counts for nothing under the criterion. They can leave the religious frame entirely but not the language, and in religiously administered schooling or marriage they meet the criterion's practical consequences.
narrative_ontology:constraint_stakeholder(living_language_status__liturgical_preservation_reading, secular_speech_community, payer,
    moderate, biographical, constrained, national).

% Are obligated to recite a substantial liturgy but are excluded from the quorum, from public reading, and from the study roles through which the criterion's authority is reproduced. Their recitation counts as practice but not as the authoritative use that certifies the language. They bear the discipline of the criterion with almost none of its interpretive standing.
narrative_ontology:constraint_stakeholder(living_language_status__liturgical_preservation_reading, women_liturgical_obligants, payer,
    powerless, generational, constrained, local).

% Produce newspapers, novels, scholarship, and translation in the same language. Under the criterion their work is at best irrelevant to whether the language lives and at worst a profanation; the conversation about language status is conducted without them. They have a seat only as outside critics, and their arguments for productive use as the measure circulate in a different venue than the one that confers status.
narrative_ontology:constraint_stakeholder(living_language_status__liturgical_preservation_reading, secular_hebrew_literati, excluded,
    moderate, biographical, constrained, national).

% Measures vitality with instruments that count speakers, domains, and intergenerational transmission, and treats liturgical use as one domain among several. It has no power to confer or withdraw the status the criterion confers; it can describe the contest and is cited by both sides.
narrative_ontology:constraint_stakeholder(living_language_status__liturgical_preservation_reading, sociolinguistics_research_community, observer,
    analytical, biographical, analytical, global).

% --- OQ-92 receipt surface: who RECEIVES the extraction (capture half).
% 'diffuse' = authored no-capture (piton-side); a seat name = capturer.
% ABSENT field = not authored, fail-closed. Never synthesized. ---
narrative_ontology:stakeholder_gain_flow(living_language_status__liturgical_preservation_reading, rabbinical_authority).
narrative_ontology:fixing_cost_class(living_language_status__liturgical_preservation_reading, prohibitive).

% --- Six-questions battery (story-level; texts kept as comments — the
% engine consumes only the two atoms below; the founding-problem narrative
% is NEVER consumed as a claim, mismatch-consumer only, OQ-83 R5) ---
% COORDINATION_FUNCTION: Maintains one fixed corpus and one authorized register of recitation, pronunciation, and interpretation across dispersed communities with no territory, no sovereignty, and no everyday speaker base, so that the same text is legibly the same text from one continent to another and competence in the classical language is reproduced without a vernacular population.
% TRANSFER_FUNCTION: Moves interpretive authority and the prestige of competence from the broad speech community to the body that certifies recitation, and moves the labor of transmission (repetition, memorization, study, funding) into that body's institutional custody; the return flow is a shared textual world and communal continuity.
% ABSENT_VOICES: Women excluded from the study and adjudication roles, secular Hebrew writers whose productivity the criterion ignores, and everyday speakers who transmit the language to children without liturgical warrant. They sit in the excluded and powerless seats of the stakeholder list. Their absence is what makes the criterion's consensus look unanimous; the native-generation and literary-continuity readings are the arguments they would make.
% DISAPPEARANCE_RATIONALE: The criterion is the adjudicating frame for communal status, schooling, marriage eligibility, funding, and the authority of interpreters. If it vanished overnight the liturgy would still be recited, but the power to certify what counts as the language's life would redistribute to speakers, writers, and academic measurers, and the institutions that now trade on that certification would lose their standing. The corpus survives; authority over its meaning reorganizes.
% FOUNDING_PROBLEM: How to carry an unalterable sacred text, with its exact wording, pronunciation, and rules of interpretation, across two millennia of dispersal without a territory, a vernacular speaker base, or a central sovereign.
% FOUNDING_PROBLEM_CORROBORATION: Rabbinical authorities attest that the problem is live and that only continuous liturgical study answers it. From outside the benefiting parties, historians of Hebrew and comparative linguists attest that the transmission problem was solved and that the language has since acquired everyday speakers, which makes the criterion's necessity disputed rather than established: the solution exists, and the question is whether it should define vitality. No party attests that the original transmission problem was imaginary.
narrative_ontology:disappearance_verdict(living_language_status__liturgical_preservation_reading, world_rearranges).
narrative_ontology:founding_problem_status(living_language_status__liturgical_preservation_reading, contested).

/* ==========================================================================
   3. PROVENANCE (cohort metadata — schema-required since Phase C)
   ========================================================================== */

narrative_ontology:story_provenance(living_language_status__liturgical_preservation_reading, 'e03e2210ef39e1af4d109acadf9515e5d2d8b7d7',
    '685ed7cf90d7b7bdcefb4b3c4e62d9bf2aa6ee28', '2026-12-08',
    'no_scope_rebuild_subq', 'agent/example_platform_commission.json',
    'subq-savant-1.4', 'max_tokens=65536,temperature=model_default,reasoning=model_default').
narrative_ontology:story_seed(living_language_status__liturgical_preservation_reading, 'none', 1).
narrative_ontology:epsilon_provenance(living_language_status__liturgical_preservation_reading, 0.32, 'subq-savant-1.4', 'none', direct).

/* ==========================================================================
   4. VALIDATION TESTS
   ========================================================================== */

:- begin_tests(living_language_status__liturgical_preservation_reading_tests).
:- end_tests(living_language_status__liturgical_preservation_reading_tests).

/* ==========================================================================
   5. GENERATIVE COMMENTARY
   ========================================================================== */

/**
 * LOGIC RATIONALE:
 *   Claim and metrics are authored independently. From the authoring seat the structure is a tangled rope: a real coordination function (the text and its register are actually transmitted across centuries and geographies without a vernacular base) fused with asymmetric extraction (the interpretive monopoly and the delegitimation of secular use). Extractiveness is authored low (0.32) because most of the arrangement's operation is genuine transmission coordination and the extraction is concentrated in status adjudication rather than material transfer. Suppression (0.50) is moderate: the criterion is enforced by communal sanction, schooling, and marriage eligibility rather than physical coercion, and alternatives (vernacular, literary, academic) remained available and eventually dominant. Theater ratio (0.30) rises across the interval as performative certification outpaces the functional need it once answered. Accessibility collapse (0.40) is partial; resistance (0.45) is substantial, from Haskalah, from the Hebrew revival, and from secular and academic critics. All three tracked metrics are authored on ONE shared six-point grid so that no metric's end-state scalar is substituted at an earlier time point.
 *
 * PERSPECTIVAL GAP:
 *   Seats diverge structurally. From the rabbinical seat the criterion is custodial continuity and the secular vernacular is a rupture. From the secular speaker's seat the same criterion is a status hierarchy that withholds recognition from the community actually transmitting the language to children. From the woman's seat it is inclusion as a performer of liturgy and exclusion from the interpretation that defines it. From the observer's seat it is one contested criterion among several, with no power to settle the contest. The engine computes each seat from the declared structural data; the authored claim does not adjudicate between them.
 *
 * DIRECTIONALITY LOGIC:
 *   Beneficiaries are rabbinical_authority (holder of the interpretive monopoly) and liturgical_congregants (who receive a shared textual world and continuity and pay for it in conformity). Victims are secular_speech_community (delegitimized as desecrators while being the actual everyday transmitter) and women_liturgical_obligants (who bear the criterion's obligations without access to its interpretive authority). One override: the institutional atom is set to d=0.30 rather than the low value a beneficiary declaration alone would derive, because the rabbinical institutions are captured by the criterion they administer - their authority is fused with the corpus's continuity and they cannot exit to a rival standard without dissolving. They are not unmixed beneficiaries of the arrangement they maintain.
 *
 * MANDATROPHY ANALYSIS:
 *   The classification disciplines two symmetric errors. Against the reading's self-presentation (a definitional fact about vitality, i.e., a summit with no parties), the declared beneficiaries and victims force the engine to see the authority structure the natural-law framing conceals. Against the secular critique (pure extraction), the genuine coordination function is recorded: the corpus's register, phonology, and interpretation are actually reproduced without a vernacular base, and congregants are net beneficiaries of a real textual commons. The tangled rope records both. If liturgical certification continued while functional understanding atrophied (a liturgy performed but no longer comprehended), honest metrics would move toward piton: theater ratio up, extraction concentrated, no seat profiting enough to reform and no seat hurt enough to stop it. The rising theater ratio across this interval is the early signature to watch.
 */

/* ==========================================================================
   6. OMEGA VARIABLES (Ω) - IRREDUCIBLE UNCERTAINTIES
   ========================================================================== */

omega_variable(
    vitality_criterion_naturalness,
    'Is the liturgical criterion a fact about what language vitality is, or an authority structure whose beneficiaries define vitality so that their own custody of the corpus becomes the measure?',
    'Independent measures of competence retention (lexicon, syntax, phonology, child transmission) in communities maintained only liturgically versus communities with everyday speakers.',
    'If the criterion tracks real competence retention, the arrangement is closer to a natural limit and the beneficiary structure is incidental; if it does not, the beneficiary structure is the operative explanation of the criterion''s persistence.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(vitality_criterion_naturalness, conceptual, 'Whether the vitality criterion is natural fact or constructed authority.').

omega_variable(
    kernel_reading_underdetermination,
    'This is one reading of the living_language_status kernel: which structural element of the kernel does it pick out, and what would decide between it and the native-generation and literary-continuity readings?',
    'Compare the three readings'' compiled classifications: where victim sets, extractiveness, and stakes diverge, the kernel is genuinely contested; where they converge, the choice of reading is a measurement artifact.',
    'If the readings diverge, the kernel''s status is under-determined by the evidence and the contest itself is the object of study; if they converge, any one reading may stand for the family.',
    confidence_without_resolution(high)
).

narrative_ontology:omega_variable(kernel_reading_underdetermination, conceptual, 'Committer content: under-determination among the kernel''s readings.').

omega_variable(
    interpretive_monopoly_rent_or_custodianship,
    'Is the rabbinical authority''s share of the arrangement a rent extracted through the criterion, or the unavoidable cost of custodianship of a text that has no native-speaker base?',
    'Compare continuity outcomes in communities where the corpus is maintained by non-rabbinic bodies (academic, state, secular scholarly institutions).',
    'If continuity survives the loss of the monopoly, the monopoly is extraction and the extraction side of the structure dominates; if continuity fails, the monopoly is coordination cost and the coordination side dominates.',
    confidence_without_resolution(low)
).

narrative_ontology:omega_variable(interpretive_monopoly_rent_or_custodianship, empirical, 'Whether the interpretive monopoly is extraction or custodial cost.').

omega_variable(
    suppression_structural_or_internalized,
    'Is the constraint''s suppression of secular and non-normative speakers structural (bans, schooling, marriage eligibility) or internalized (speakers experience their own Hebrew as desecration)?',
    'Post-exit trajectory: if the felt illegitimacy persists after communal sanctions are removed, reclassify as partially internalized.',
    'If internalized, the effective suppression is higher than the structural measure suggests, because the target carries it after exit and does not mount the resistance the raw metric would predict.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(suppression_structural_or_internalized, empirical, 'Structural vs internalized suppression mechanism.').

omega_variable(
    authority_grounding_underdetermination,
    'Is the authority that adjudicates vitality best read as lineage (a chain of transmission interpreting a kernel) or as extraction (an institution whose authority consists in preventing revision of the criterion)?',
    'Examine whether interpretive rulings track the text''s own constraints or the institution''s interest in preserving its adjudicating position; compare periods where the two diverge.',
    'The choice changes cs_structure.authority_grounding and the validity of interpretation_layer_present, and therefore the commitment-system classification of the story.',
    confidence_without_resolution(medium)
).

narrative_ontology:omega_variable(authority_grounding_underdetermination, conceptual, 'CS framing: lineage versus extraction as the authority''s grounding.').


/* ==========================================================================
   7. INTEGRATION HOOKS
   ========================================================================== */

narrative_ontology:interval(living_language_status__liturgical_preservation_reading, 1780, 1980).

/* ==========================================================================
   8. TEMPORAL MEASUREMENTS (LIFECYCLE DRIFT DATA)
   ========================================================================== */

% Theater ratio over time
narrative_ontology:measurement(livi_tr_t1780, living_language_status__liturgical_preservation_reading, theater_ratio, 1780, 0.1).
narrative_ontology:measurement(livi_tr_t1820, living_language_status__liturgical_preservation_reading, theater_ratio, 1820, 0.14).
narrative_ontology:measurement(livi_tr_t1860, living_language_status__liturgical_preservation_reading, theater_ratio, 1860, 0.18).
narrative_ontology:measurement(livi_tr_t1900, living_language_status__liturgical_preservation_reading, theater_ratio, 1900, 0.22).
narrative_ontology:measurement(livi_tr_t1940, living_language_status__liturgical_preservation_reading, theater_ratio, 1940, 0.27).
narrative_ontology:measurement(livi_tr_t1980, living_language_status__liturgical_preservation_reading, theater_ratio, 1980, 0.3).

% Extraction over time
narrative_ontology:measurement(livi_be_t1780, living_language_status__liturgical_preservation_reading, base_extractiveness, 1780, 0.2).
narrative_ontology:measurement(livi_be_t1820, living_language_status__liturgical_preservation_reading, base_extractiveness, 1820, 0.24).
narrative_ontology:measurement(livi_be_t1860, living_language_status__liturgical_preservation_reading, base_extractiveness, 1860, 0.27).
narrative_ontology:measurement(livi_be_t1900, living_language_status__liturgical_preservation_reading, base_extractiveness, 1900, 0.3).
narrative_ontology:measurement(livi_be_t1940, living_language_status__liturgical_preservation_reading, base_extractiveness, 1940, 0.31).
narrative_ontology:measurement(livi_be_t1980, living_language_status__liturgical_preservation_reading, base_extractiveness, 1980, 0.32).

% Suppression requirement over time
narrative_ontology:measurement(livi_su_t1780, living_language_status__liturgical_preservation_reading, suppression_requirement, 1780, 0.58).
narrative_ontology:measurement(livi_su_t1820, living_language_status__liturgical_preservation_reading, suppression_requirement, 1820, 0.64).
narrative_ontology:measurement(livi_su_t1860, living_language_status__liturgical_preservation_reading, suppression_requirement, 1860, 0.6).
narrative_ontology:measurement(livi_su_t1900, living_language_status__liturgical_preservation_reading, suppression_requirement, 1900, 0.55).
narrative_ontology:measurement(livi_su_t1940, living_language_status__liturgical_preservation_reading, suppression_requirement, 1940, 0.52).
narrative_ontology:measurement(livi_su_t1980, living_language_status__liturgical_preservation_reading, suppression_requirement, 1980, 0.5).


/* ==========================================================================
   9. BOLTZMANN & NETWORK DATA
   ========================================================================== */

narrative_ontology:coordination_type(living_language_status__liturgical_preservation_reading, identity_coordination).
narrative_ontology:affects_constraint(living_language_status__liturgical_preservation_reading, living_language_status__native_generation_reading).
narrative_ontology:affects_constraint(living_language_status__liturgical_preservation_reading, living_language_status__literary_continuity_reading).

% DUAL FORMULATION NOTE:
% The living_language_status kernel decomposes into three readings by epsilon-invariance: liturgical preservation (this story), native generation, and literary continuity. They share a referent - the standing arrangement that adjudicates a language's status - and differ in where vitality is located. Each is a separate constraint with its own stable epsilon; none is a measurement setting of another.

/* ==========================================================================
   10. DIRECTIONALITY OVERRIDES (v6.0, OPTIONAL)
   ========================================================================== */

constraint_indexing:directionality_override(living_language_status__liturgical_preservation_reading, institutional, 0.3).

/* ==========================================================================
   END OF CONSTRAINT STORY
   ========================================================================== */
