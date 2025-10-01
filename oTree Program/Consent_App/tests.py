from otree.api import Bot
from otree.bots import Submission
from . import *

class PlayerBot(Bot):
    def play_round(self):
        p = self.player

        # SET THE TREATMENT VALUE ONCE (global for bot session)
        treatment = '100' # change this to test other treatments

        # Device check
        if 'Device_Check' in globals():
            yield Device_Check, dict(is_mobile=False)

        # Mobile redirect is skipped in bot if is_mobile=False

        # Info sheet (just a "Next" button, but still needs to be yielded)
        if 'Information_Sheet' in globals():
            yield Information_Sheet

        # Consent form
        if 'Consent_Form' in globals():
            yield Consent_Form, {
                'consent_q1': True, 'consent_q2': True, 'consent_q3': True,
                'consent_q4': True, 'consent_q5': True, 'consent_q6': True,
                'consent_q7': True, 'consent_q8': True, 'consent_q9': True
            }

        # Pre-game checks
        if 'PreGame_Checks' in globals():
            yield PreGame_Checks, {
                'ready_q1': True, 'ready_q2': True, 'ready_q3': True,
                'ready_q4': True, 'ready_q5': True
            }

        # Group formation notice (just a next button, but must be yielded)
        if 'GroupFormation_Notice' in globals():
            yield GroupFormation_Notice

        # Main app – round 1 instructions (treatment-specific)
        if self.round_number == 1:
            
            if treatment == '100':
                if 'Certainty_Low_Instructions' in globals():
                    yield Certainty_Low_Instructions, {
                        'certainty_low_q1': 'a',
                        'certainty_low_q2': 'c',
                        'certainty_low_q3': 'b',
                        'certainty_low_q4': 'a',
                        'certainty_low_q5': 'b'
                    }

            elif treatment == '150':
                if 'Certainty_High_Instructions' in globals():
                    yield Certainty_High_Instructions, {
                        'certainty_high_q1': 'a',
                        'certainty_high_q2': 'c',
                        'certainty_high_q3': 'b',
                        'certainty_high_q4': 'a',
                        'certainty_high_q5': 'b'
                    }

            elif treatment in ['50-150', '85-115', '95-105', '135-165', '145-155']:
                if 'Uncertainty_Low_Instructions' in globals():
                    yield Uncertainty_Low_Instructions, {
                        'uncertainty_low_q1': 'a',
                        'uncertainty_low_q2': 'a',
                        'uncertainty_low_q3': 'c',
                        'uncertainty_low_q4': 'b',
                        'uncertainty_low_q5': 'a',
                        'uncertainty_low_q6': 'b',
                        'uncertainty_low_q7': 'c'
                    }

            elif treatment == '100-200':
                if 'Uncertainty_High_Instructions' in globals():
                    yield Uncertainty_High_Instructions, {
                        'uncertainty_high_q1': 'a',
                        'uncertainty_high_q2': 'a',
                        'uncertainty_high_q3': 'c',
                        'uncertainty_high_q4': 'b',
                        'uncertainty_high_q5': 'a',
                        'uncertainty_high_q6': 'b',
                        'uncertainty_high_q7': 'c'
                    }

            # Get ready page
            if self.round_number == 1 and 'Get_Ready' in globals():
                yield Get_Ready

            # Round 1 proposal and pledge
            if 'Proposal_Round1' in globals():
                yield Proposal_Round1, dict(proposal_round1=100)

            if 'Pledge_Round1' in globals():
                yield Pledge_Round1, dict(pledge_round1=20)

            # Feedback before contribution (e.g., Round 1)
            if self.round_number == 1 and 'Feedback_Round1' in globals():
                yield Submission(Feedback_Round1, check_html=False)
        
        # Early-warning page
        if self.round_number == 6 and p.group.treatment in ['85-115', '95-105', '135-165', '145-155']:
            if 'Early_Warning_Signal' in globals():
                yield Early_Warning_Signal

        # Round 6 proposal and pledge
        if self.round_number == 6:
            if 'Proposal_Round6' in globals():
                yield Proposal_Round6, dict(proposal_round6=100)

            if 'Pledge_Round6' in globals():
                yield Pledge_Round6, dict(pledge_round6=20)

        # Feedback before contribution (e.g., Round 6)
        if self.round_number == 6 and 'Feedback_Round6' in globals():
            yield Submission(Feedback_Round6, check_html=False)

        # Contribution page: should happen on every round
        if 'Contribution' in globals():
            yield Contribution, dict(contribution=2)

        # Contribution feedback: also should happen on every round
        if 'Contribution_Feedback' in globals():
            yield Submission(Contribution_Feedback, check_html=False)

        # Additional final-round pages (only on round 10)
        if self.round_number == 10:
            
            if 'Results' in globals():
                yield Submission(Results, check_html=False)

            if 'Demographics' in globals():
                yield Demographics, {'age': 35, 'gender': 'Male'}

            if 'Debrief_Sheet' in globals():
                yield Submission(Debrief_Sheet, check_html=False)
