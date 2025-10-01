
from otree.api import *
import time
c = cu

# ######################################################################################################################
# CONSTANTS
# ######################################################################################################################

class C(BaseConstants):
    NAME_IN_URL = 'Consent_App'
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
    
    # ----------------------------------------
    # Participant IDs
    # ----------------------------------------
    prolific_id = models.StringField()

    # ----------------------------------------
    # Consent Handling
    # ----------------------------------------
    consent_q1 = models.BooleanField(blank=True)
    consent_q2 = models.BooleanField(blank=True)
    consent_q3 = models.BooleanField(blank=True)
    consent_q4 = models.BooleanField(blank=True)
    consent_q5 = models.BooleanField(blank=True)
    consent_q6 = models.BooleanField(blank=True)
    consent_q7 = models.BooleanField(blank=True)
    consent_q8 = models.BooleanField(blank=True)
    consent_q9 = models.BooleanField()
    consent_given = models.BooleanField()

    # ----------------------------------------
    # Pre-Game Checks
    # ----------------------------------------
    ready_q1 = models.BooleanField()
    ready_q2 = models.BooleanField()
    ready_q3 = models.BooleanField()
    ready_q4 = models.BooleanField()
    ready_q5 = models.BooleanField()

    # ----------------------------------------
    # Mobile Device Detection
    # ----------------------------------------
    is_mobile = models.BooleanField()

# ######################################################################################################################
# PAGES
# ######################################################################################################################

class Device_Check(Page):
    form_model = 'player'
    form_fields = ['is_mobile']

    @staticmethod
    def is_displayed(player):
        return True  # Always display this page first

class Mobile_Redirect(Page):
    @staticmethod
    def is_displayed(player: Player):
        return player.is_mobile

class Information_Sheet(Page):
    form_model = 'player'
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 1
        return player.round_number == 1
    
class Consent_Form(Page):
    form_model = 'player'
    
    @staticmethod
    def get_form_fields(player: Player):
        return [
            'consent_q1',
            'consent_q2',
            'consent_q3',
            'consent_q4',
            'consent_q5',
            'consent_q6',
            'consent_q7',
            'consent_q8',
            'consent_q9',
        ]
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 1
        return player.round_number == 1
    
    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        participant = player.participant

        # Record consent status
        if player.consent_q9 is not None:  # Ensure consent_q9 was answered
            consent = player.consent_q9    # Boolean: True or False
            player.consent_given = consent
            participant.consent_given = consent
        else:
            # Default to non-consent if somehow not answered
            player.consent_given = False
            participant.consent_given = False
    
        # Store Prolific ID from participant label with fallback
        label = participant.label
        fallback_label = label or 'UNKNOWN'
        player.prolific_id = fallback_label
        participant.vars['prolific_id'] = fallback_label
        print(f"[Consent_App] Stored prolific_id = {fallback_label} in player.prolific_id")

    @staticmethod
    def error_message(player: Player, values):
        if values.get('consent_q9') in [True, '1', 1]:
            missing = [f"consent_q{i}" for i in range(1, 9) if not values.get(f"consent_q{i}")]
            if missing:
                return "To participate, you must tick all 8 agreement boxes."
        return None
    
    @staticmethod
    def app_after_this_page(player, upcoming_apps):
        if not player.consent_q9:
            return 'NonConsent_EarlyExit_App'

class PreGame_Checks(Page):
    form_model = 'player'
    
    @staticmethod
    def get_form_fields(player: Player):
        return [
            'ready_q1',
            'ready_q2',
            'ready_q3',
            'ready_q4',
            'ready_q5',
        ]
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 1 and if the player consented
        return player.round_number == 1 and player.consent_q9 == True
        
    @staticmethod
    def error_message(player: Player, values):
        errors = {}
        
        for i in range(1, 6):
            if values.get(f'ready_q{i}') != True:
                errors[f'ready_q{i}'] = "You must tick this box to continue."
        
        if errors:
            return errors

class GroupFormation_Notice(Page):
    form_model = 'player'
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 1 and if the player consented
        return player.round_number == 1 and player.consent_q9 == True
    
    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        player.participant.wait_page_arrival = time.time()

# ######################################################################################################################
# PAGE SEQUENCE
# ######################################################################################################################

page_sequence = [
    Device_Check, 
    Mobile_Redirect,
    Information_Sheet, 
    Consent_Form, 
    PreGame_Checks, 
    GroupFormation_Notice
] 
