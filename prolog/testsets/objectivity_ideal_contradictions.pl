% Axiom contradictions for kernel: objectivity_ideal
% Source: SCOPE axiom_contradictions declaration (independent of edge types).
% contradiction + coexists_with edge = licensed plurality
% contradiction + forecloses edge    = real closure

:- multifile narrative_ontology:cs_axiom_contradiction/2.

% convergentist_reading↔practice_reading: Convergentism holds that a completed, position-inclusive conception can in principle be reached and used to issue a verdict; the practice reading holds that no such completion is ever available in principle, only an open-ended series of checks. A framework cannot simultaneously hold that terminal, verdict-issuing objectivity is achievable and that it is never achievable in principle — accepting one requires denying the other.
% convergentist_reading↔standpoint_emancipatory_reading: Convergentism locates the corrective work in an individual's widening conception, achievable by one reasoner stepping back; the emancipatory reading holds that no individual correction is possible in principle because the relevant achievement is irreducibly collective and political. One cannot simultaneously hold that individual cognitive correction suffices and that it categorically cannot suffice.
% haackian_access_reading↔standpoint_emancipatory_reading: The Haackian reading holds that social position bears only on discovery, never on justification/warrant; the emancipatory reading holds that justification itself is partly constituted by collective, position-grounded struggle (achieved standpoints carry epistemic, not merely causal, weight). Accepting that position is epistemically inert for warrant requires rejecting that collectively achieved standpoints carry warrant-relevant weight, and vice versa.

narrative_ontology:cs_axiom_contradiction(partiality_is_symmetric_correctable_defect, no_terminal_verdict_ever_licensed).
narrative_ontology:cs_axiom_contradiction(no_terminal_verdict_ever_licensed, partiality_is_symmetric_correctable_defect).
narrative_ontology:cs_axiom_contradiction(partiality_is_symmetric_correctable_defect, correction_unit_is_collective_not_individual).
narrative_ontology:cs_axiom_contradiction(correction_unit_is_collective_not_individual, partiality_is_symmetric_correctable_defect).
narrative_ontology:cs_axiom_contradiction(justification_is_position_independent, correction_unit_is_collective_not_individual).
narrative_ontology:cs_axiom_contradiction(correction_unit_is_collective_not_individual, justification_is_position_independent).
