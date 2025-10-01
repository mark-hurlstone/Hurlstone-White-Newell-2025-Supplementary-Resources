from otree.api import *
c = cu

# ######################################################################################################################
# CONSTANTS
# ######################################################################################################################

class C(BaseConstants):
    NAME_IN_URL = 'NonConsent_EarlyExit_App'
    PLAYERS_PER_GROUP = None
    NUM_ROUNDS = 1

class Subsession(BaseSubsession):
    pass

class Group(BaseGroup):
    pass

# ######################################################################################################################
# PLAYER VARIABLES
# ######################################################################################################################

class Player(BasePlayer):
    # prolific_id = models.StringField() # * This probably is not needed *
    pass

# ######################################################################################################################
# PAGES
# ######################################################################################################################

# Page shown if the participant did not give consent in the Consent_App
class Non_Consent(Page):
    @staticmethod
    def is_displayed(player: Player):
        return player.participant.vars.get('consent_given') is False
    
    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        label = player.participant.label
        if label:
            player.prolific_id = label
            player.participant.vars['prolific_id'] = label
            print(f"[Final_App] Stored prolific_id = {label} in player.prolific_id")

# Page shown if the participant timed out in the wait room in the Main_App
class Early_Exit(Page):
    @staticmethod
    def is_displayed(player: Player):
        return player.participant.vars.get('was_timed_out', False)

    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        player.payoff = cu(2)
        player.participant.vars['partial_bonus_issued'] = True

        session = player.session
        if 'early_exits' not in session.vars:
            session.vars['early_exits'] = []

        session.vars['early_exits'].append({
            'code': player.participant.code,
            'prolific_id': player.participant.vars.get('prolific_id', ''),
            'bonus': float(player.payoff),
        })

        label = player.participant.label
        if label:
            player.prolific_id = label
            player.participant.vars['prolific_id'] = label
            print(f"[Final_App] Stored prolific_id = {label} in player.prolific_id")

# ######################################################################################################################
# PAGE SEQUENCE
# ######################################################################################################################

page_sequence = [
    Non_Consent, 
    Early_Exit
]