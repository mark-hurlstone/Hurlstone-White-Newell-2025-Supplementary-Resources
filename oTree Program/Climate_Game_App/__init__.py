
from otree.api import *
from collections import Counter  
import time 
import random
c = cu

# ######################################################################################################################
# CONSTANTS
# ######################################################################################################################

class C(BaseConstants):
    NAME_IN_URL = 'Cooperating_To_Avoid_Catastrophe'
    PLAYERS_PER_GROUP = 5
    NUM_ROUNDS = 10
    ENDOWMENT = 40
    THRESHOLD_100 = 100
    THRESHOLD_50_150 = (50, 150)
    THRESHOLD_150 = 150
    THRESHOLD_100_200 = (100, 200)
    THRESHOLD_85_115 = (85, 115) # 75, 125
    THRESHOLD_95_105 = (95, 105)
    THRESHOLD_135_165 = (135, 165) # 125, 175
    THRESHOLD_145_155 = (145, 155)

class Subsession(BaseSubsession):
    pass

# ######################################################################################################################
# GROUP VARIABLES
# ######################################################################################################################

class Group(BaseGroup):
    is_real_group = models.BooleanField(initial=False)
    treatment = models.StringField()
    threshold = models.IntegerField()
    total_contribution = models.IntegerField(initial=0)
    total_cumulative_contribution = models.IntegerField(initial=0)
    damage_prevented = models.BooleanField()

# ######################################################################################################################
# SESSION & GROUP FUNCTIONS
# ######################################################################################################################

# === SESSION INITIALIZATION ===

# def creating_session(subsession):
#     if subsession.round_number == 1:
#         treatments = ['100', '50-150', '150', '100-200', '135-165', '145-155']
#         groups_per_treatment = 25
#         treatment_list = treatments * groups_per_treatment
#         random.shuffle(treatment_list)

#         subsession.session.vars['treatment_queue'] = treatment_list.copy()

#         print(f"[INIT] Shuffled treatments: {treatment_list}")

# Specify numbers of groups per treatment 
def creating_session(subsession):
    if subsession.round_number == 1:
        # Specify the number of groups for each treatment
        remaining_needed = {
            '100': 25,
            '50-150': 25,
            '150': 25,
            '100-200': 25,
            '135-165': 25,
            '145-155': 25
        }

        # Build the list by repeating each treatment the required number of times
        treatment_list = []
        for treatment, count_needed in remaining_needed.items():
            treatment_list.extend([treatment] * count_needed)

        # Shuffle for random allocation
        random.shuffle(treatment_list)

        # Store in session vars for group assignment
        subsession.session.vars['treatment_queue'] = treatment_list.copy()

        print(f"[INIT] Shuffled treatments for remaining groups: {treatment_list}")

# Treatment counts report 
def vars_for_admin_report(subsession):
    try:
        session = subsession.session

        assigned = session.vars.get('assigned_treatments', [])
        counter = Counter([entry['treatment'] for entry in assigned if 'treatment' in entry])
        treatment_counts = sorted(counter.items(), key=lambda x: x[0])
        total_real_groups = sum(counter.values())
        unused_treatments = session.vars.get('treatment_queue', [])

        return {
            'treatment_counts': treatment_counts,
            'total_real_groups': total_real_groups,
            'unused_treatments': unused_treatments,
        }
    except Exception as e:
        print("Admin report error:", e)
        return {}

# === GROUP-LEVEL FUNCTIONS ===

def process_contributions(group: Group):
    players = group.get_players()
    
    # Sum up contributions for the group
    group.total_contribution = sum(p.contribution for p in players)
    
    for player in players:
        # Ensure remaining_endowment carries over from the previous round
        if player.round_number == 1:
            player.remaining_endowment = 40 # Set initial endowment in round 1
        else:
            previous_round = player.in_round(player.round_number - 1)
            player.remaining_endowment = previous_round.remaining_endowment # Carry forward remaining endowment
    
        # Deduct player's own contribution from their remaining endowment
        player.remaining_endowment = max(0, player.remaining_endowment - player.contribution) # Prevents negative values
    
        # Ensure cumulative contributions persist across rounds
        if player.round_number > 1:
            player.cumulative_contribution = previous_round.cumulative_contribution + player.contribution
        else:
            player.cumulative_contribution = player.contribution
    
    # Ensure total cumulative contributions are correctly calculated
    group.total_cumulative_contribution = sum(p.cumulative_contribution for p in players)

def waiting_too_long(player):
    return time.time() - player.participant.wait_page_arrival > 10 * 60 # waiting time is 10 minutes

def group_by_arrival_time_method(subsession, waiting_players):
    # Filter to only include consenting participants
    consenting_players = [p for p in waiting_players if p.participant.vars.get('consent_given', False)]
    print(f"Consenting players: {[p.id_in_subsession for p in consenting_players]}")

    if len(consenting_players) >= C.PLAYERS_PER_GROUP:
        print("Forming a full group")
        for p in consenting_players[:C.PLAYERS_PER_GROUP]:
            # Assign Prolific ID from participant.label or use fallback
            label = p.participant.label
            fallback_label = label or 'UNKNOWN'
            p.prolific_id = fallback_label
            p.participant.vars['prolific_id'] = fallback_label
            print(f"[MainApp] Stored prolific_id = {fallback_label} in player.prolific_id (grouped)")
        return consenting_players[:C.PLAYERS_PER_GROUP]

    for p in consenting_players:
        if waiting_too_long(p):
            print(f"Player {p.id_in_subsession} has waited too long. Redirecting to NonConsent_EarlyExit_App")

            # Assign prolific_id safely from participant.label or fallback
            label = p.participant.label
            fallback_label = label or 'UNKNOWN'
            p.prolific_id = fallback_label
            p.participant.vars['prolific_id'] = fallback_label
            print(f"Assigned prolific_id = {fallback_label} to player {p.id_in_subsession}")

            # Mark for early exit and assign bonus
            p.participant.vars['was_timed_out'] = True
            p.payoff = cu(2) # Early-exit bonus payment
            p.participant.vars['partial_bonus_issued'] = True

            # Store in session vars for admin report
            session = p.session
            if 'early_exits' not in session.vars:
                session.vars['early_exits'] = []

            session.vars['early_exits'].append({
                'code': p.participant.code,
                'prolific_id': p.prolific_id,
                'bonus': float(p.payoff),
            })

            # Form a solo group to allow progression
            return [p]

    print("Not enough players yet to form a group.")
    return None

def compute_group_results(group: Group):
    session = group.session
    # Get players
    players = group.get_players()
    
    # Participation fee
    base_pay = group.session.config['participation_fee']
    
    # Determine if total contributions meet or exceed the threshold
    group.damage_prevented = group.total_cumulative_contribution >= group.threshold
    
    for player in players:
        # Calculate final payoffs for all players
        if group.damage_prevented:
            # Just store the bonus portion in player.payoff
            player.payoff = 0.5 * cu(player.remaining_endowment)
        else:
            player.payoff = 0.5 * 0.1 * cu(player.remaining_endowment)
    
        # If you want a separate variable for "total" in your own table:
        player.final_payoff = base_pay + player.payoff

def assign_treatment_and_pseudonyms(group):
    if group.round_number != 1 or group.treatment:
        return  # Already assigned or wrong round

    players = group.get_players()

    # Skip solo groups or groups with non-consenting players
    if len(players) != C.PLAYERS_PER_GROUP:
        print(f"[SKIP] Group {group.id_in_subsession} skipped: wrong size")
        return
    if not all(p.participant.vars.get('consent_given', False) for p in players):
        print(f"[SKIP] Group {group.id_in_subsession} skipped: one or more players did not consent")
        return

    # Proceed with real group assignment
    session = group.session
    treatment_queue = session.vars.get('treatment_queue', [])
    if not treatment_queue:
        print(f"[ERROR] No treatments left!")
        return

    treatment = treatment_queue.pop(0)
    group.treatment = treatment

    thresholds = {
        '100': lambda: C.THRESHOLD_100,
        '50-150': lambda: random.randint(*C.THRESHOLD_50_150),
        '150': lambda: C.THRESHOLD_150,
        '100-200': lambda: random.randint(*C.THRESHOLD_100_200),
        '85-115': lambda: random.randint(*C.THRESHOLD_85_115),
        '95-105': lambda: random.randint(*C.THRESHOLD_95_105),
        '135-165': lambda: random.randint(*C.THRESHOLD_135_165),
        '145-155': lambda: random.randint(*C.THRESHOLD_145_155),
    }

    group.threshold = thresholds[treatment]()

    pseudonym_list = ["Ananke", "Telesto", "Despina", "Japetus", "Kallisto", "Metis"]
    random.shuffle(players)               
    for i, p in enumerate(players):
         p.pseudonym = pseudonym_list[i % len(pseudonym_list)]

    group.is_real_group = True

    # Append to assigned_treatments for admin reporting
    session.vars.setdefault('assigned_treatments', []).append({
        'group_id': group.id_in_subsession,
        'treatment': group.treatment,
    })

    print(f"[ASSIGN] Group {group.id_in_subsession} assigned treatment '{treatment}'")

def carry_forward(group: Group):
    g1 = group.in_round(1)
    group.treatment = g1.treatment
    group.threshold = g1.threshold
    group.is_real_group = g1.is_real_group

    for p in group.get_players():
        p1 = p.in_round(1)
        p.pseudonym = p1.pseudonym
        p.prolific_id = p1.prolific_id or p.participant.label or "UNKNOWN"

# ######################################################################################################################
# PLAYER VARIABLES
# ######################################################################################################################

class Player(BasePlayer):
    
    # ----------------------------------------
    # Demographics
    # ----------------------------------------
    prolific_id = models.StringField()
    
    pseudonym = models.StringField()
    
    age = models.IntegerField(
        label="What is your age?", 
        max=100, 
        min=18,
    )
    
    gender = models.StringField(
        choices=[
            ['Female', 'Female'], 
            ['Male', 'Male'], 
            ['Transgender Female', 'Transgender Female'], 
            ['Transgender Male', 'Transgender Male'], 
            ['Gender Variant/Non-Conforming', 'Gender Variant/Non-Conforming'], 
            ['Other', 'Other']
        ], 
        label="To which gender do you most identify?",
    )

    # ----------------------------------------
    # Comprehension Checks – Certainty Low
    # ----------------------------------------
    certainty_low_q1 = models.StringField(
        choices=[['a', 'True'], ['b', 'False']], 
        label=(
            "True or False: At the start of the game, and once again at the end of round 5, "
            "each player makes: (I) a non-binding proposal of how many tokens the group should "
            "collectively invest in damage prevention over the ten rounds, and "
            "(II) a non-binding pledge of how many tokens they will personally invest in damage "
            "prevention over the ten rounds."
        ), 
        widget=widgets.RadioSelectHorizontal,
    )

    certainty_low_q2 = models.StringField(
        choices=[['a', '£0'], ['b', '£0.50'], ['c', '£1.20'], ['d', '£12']], 
        label=(
            "Assume you invested a total of 16 tokens over the ten rounds, and the threshold amount " 
            "to prevent damage was not reached by your group. How much money do you get at the end of the " 
            "game (excluding the £6 participation fee)?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )  

    certainty_low_q3 = models.StringField(
        choices=[['a', '£1'], ['b', '£10'], ['c', '£16'], ['d', '£20']], 
        label=(
            "Assume the group has invested the threshold amount to prevent damage, and that you have " 
            "invested a total of 20 tokens over the ten rounds. How much money do you get at the end of the " 
            "game (excluding the £6 participation fee)?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )

    certainty_low_q4 = models.StringField(
        choices=[['a', 'Yes'], ['b', 'No']], 
        label=(
            "Assume that the group has invested a total of £80 over the ten rounds. "
            "Does the damage occur in this case?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    ) 

    certainty_low_q5 = models.StringField(
        choices=[['a', 'Yes'], ['b', 'No']], 
        label=(
            "Assume that the group has invested a total of £105 over the ten rounds. "
            "Does the damage occur in this case?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    # ----------------------------------------
    # Comprehension Checks – Uncertainty Low
    # ----------------------------------------
    uncertainty_low_q1 = models.StringField(
        choices=[['a', 'True'], ['b', 'False']], 
        label=(
            "True or False: At the start of the game, and once again at the end of round 5, "
            "each player makes: (I) a non-binding proposal of how many tokens the group should "
            "collectively invest in damage prevention over the ten rounds, and "
            "(II) a non-binding pledge of how many tokens they will personally invest in damage "
            "prevention over the ten rounds."
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_low_q2 = models.StringField(
        choices=[['a', 'True'], ['b', 'False']], 
        label=(
            "True or False: In the random draw to determine the threshold amount at the end of the game, "
            "each whole token amount between 50 and 150 has the same probability of being selected."
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_low_q3 = models.StringField(
        choices=[['a', '£0'], ['b', '£0.50'], ['c', '£1.20'], ['d', '£12']], 
        label=(
            "Assume you invested a total of 16 tokens over the ten rounds, and the threshold amount "
            "to prevent damage was not reached by your group. How much money do you get at the end of the "
            "game (excluding the £6 participation fee)?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )                                      
    
    uncertainty_low_q4 = models.StringField(
        choices=[['a', '£1'], ['b', '£10'], ['c', '£16'], ['d', '£20']], 
        label=(
            "Assume the group has invested the threshold amount to prevent damage, and that you have "
            "invested a total of 20 tokens over the ten rounds. How much money do you get at the end of the "
            "game (excluding the £6 participation fee)?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_low_q5 = models.StringField(
        choices=[['a', 'Yes'], ['b', 'No']], 
        label=(
            "Assume that the group has invested a total of 80 tokens over the ten rounds. "
            "The draw shows that the threshold amount to avoid damage is 120 tokens. "
            "Does the damage occur in this case?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_low_q6 = models.StringField(
        choices=[['a', 'Yes'], ['b', 'No']], 
        label=(
            "Assume that the group has invested a total of 100 tokens over the ten rounds. " 
            "The draw shows that the threshold amount to avoid damage is 60 tokens. " 
            "Does the damage occur in this case?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_low_q7 = models.StringField(
        choices=[['a', '10%'], ['b', '30%'], ['c', '50%'], ['d', '90%']], 
        label=(
            "What is the probability of the threshold amount to prevent damage being " 
            "greater than 100 tokens?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    # ----------------------------------------
    # Comprehension Checks – Certainty High
    # ----------------------------------------
    certainty_high_q1 = models.StringField(
        choices=[['a', 'True'], ['b', 'False']], 
        label=(
            "True or False: At the start of the game, and once again at the end of round 5, "
            "each player makes: (I) a non-binding proposal of how many tokens the group should "
            "collectively invest in damage prevention over the ten rounds, and "
            "(II) a non-binding pledge of how many tokens they will personally invest in damage "
            "prevention over the ten rounds."
        ), 
        widget=widgets.RadioSelectHorizontal,
    )    
    
    certainty_high_q2 = models.StringField(
        choices=[['a', '£0'], ['b', '£0.50'], ['c', '£0.80'], ['d', '£8']], 
        label=(
            "Assume you invested a total of 24 tokens over the ten rounds, and the threshold amount "
            "to prevent damage was not reached by your group. How much money do you get at the "
            "end of the game (excluding the £6 participation fee)?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    certainty_high_q3 = models.StringField(
        choices=[['a', '£0.50'], ['b', '£5'], ['c', '£7.50'], ['d', '£10']], 
        label=(
            "Assume the group has invested the threshold amount to prevent damage, and that you have "
            "invested a total of 30 tokens over the ten rounds. How much money do you get at the "
            "end of the game (excluding the £6 participation fee)?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    certainty_high_q4 = models.StringField(
        choices=[['a', 'Yes'], ['b', 'No']], 
        label=(
            "Assume that the group has invested a total of 130 tokens over the ten rounds. " 
            "Does the damage occur in this case?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    certainty_high_q5 = models.StringField(
        choices=[['a', 'Yes'], ['b', 'No']], 
        label=(
            "Assume that the group has invested a total of 155 tokens over the ten rounds. " 
            "Does the damage occur in this case?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    # ----------------------------------------
    # Comprehension Checks – Uncertainty High
    # ----------------------------------------
    uncertainty_high_q1 = models.StringField(
        choices=[['a', 'True'], ['b', 'False']], 
        label=(
            "True or False: At the start of the game, and once again at the end of round 5, "
            "each player makes: (I) a non-binding proposal of how many tokens the group should "
            "collectively invest in damage prevention over the ten rounds, and "
            "(II) a non-binding pledge of how many tokens they will personally invest in damage "
            "prevention over the ten rounds."
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_high_q2 = models.StringField(
        choices=[['a', 'True'], ['b', 'False']], 
        label=(
            "True or False: In the random draw to determine the threshold amount at the end of the game, "
            "each whole token amount between 100 and 200 has the same probability of being selected."
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_high_q3 = models.StringField(
        choices=[['a', '£0'], ['b', '£0.50'], ['c', '£0.80'], ['d', '£8']], 
        label=(
            "Assume you invested a total of 24 tokens over the ten rounds, and the threshold amount "
            "to prevent damage was not reached by your group. How much money do you get at the "
            "end of the game (excluding the £6 participation fee)?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_high_q4 = models.StringField(
        choices=[['a', '£0.50'], ['b', '£5'], ['c', '£7.50'], ['d', '£10']], 
        label=(
            "Assume the group has invested the threshold amount to prevent damage, and that you have "
            "invested a total of 30 tokens over the ten rounds. How much money do you get at the "
            "end of the game (excluding the £6 participation fee)?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_high_q5 = models.StringField(
        choices=[['a', 'Yes'], ['b', 'No']], 
        label=(
            "Assume that the group has invested a total of 130 tokens over the ten rounds. "
            "The draw shows that the threshold amount to avoid damage is 170 tokens. "
            "Does the damage occur in this case?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_high_q6 = models.StringField(
        choices=[['a', 'Yes'], ['b', 'No']], 
        label=(
            "Assume that the group has invested a total of 150 tokens over the ten rounds. "
            "The draw shows that the threshold amount to avoid damage is 110 tokens. "
            "Does the damage occur in this case?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    uncertainty_high_q7 = models.StringField(
        choices=[['a', '10%'], ['b', '30%'], ['c', '50%'], ['d', '90%']], 
        label=(
            "What is the probability of the threshold amount to prevent damage being "
            "greater than 150 tokens?"
        ), 
        widget=widgets.RadioSelectHorizontal,
    )
    
    # ----------------------------------------
    # Contribution Decisions
    # ----------------------------------------
    proposal_round1 = models.IntegerField(
        initial=0, 
        label=(
            "How many tokens should the group invest in damage prevention over the ten rounds? "
            "Enter a value between 0 and 200."
        ), 
        max=200, 
        min=0,
    )
    
    proposal_round6 = models.IntegerField(initial=0) # Label, min, and max handled in page
    
    pledge_round1 = models.IntegerField(
        initial=0, 
        label=(
            "How many tokens do you pledge to invest in damage prevention over the ten rounds? "
            "Enter a value between 0 and 40."
        ),
        max=40, 
        min=0,
    )

    pledge_round6 = models.IntegerField(initial=0) # Label, min, and max handled in page
    
    contribution = models.IntegerField(
        initial=0, 
        label=(
            "How many tokens do you want to invest in damage prevention?" # Options handled in page
        ),
    )
    
    cumulative_contribution = models.IntegerField(initial=0)
    
    remaining_endowment = models.IntegerField(initial=40)
    
    final_payoff = models.CurrencyField()
    
    # ----------------------------------------
    # Internal Tracking Flags
    # ----------------------------------------
    missed_instruction_or_check = models.BooleanField(initial=False)

    confirm_clicked = models.BooleanField(initial=False)
        
    is_dropout_this_round = models.BooleanField(initial=False)
    
    was_proposal1_autofilled = models.BooleanField(initial=False)

    was_pledge1_autofilled = models.BooleanField(initial=False)

    was_proposal6_autofilled = models.BooleanField(initial=False)

    was_pledge6_autofilled = models.BooleanField(initial=False)

    was_contribution_autofilled = models.BooleanField(initial=False)

# ######################################################################################################################
# PAGES
# ######################################################################################################################

class Wait_Room(WaitPage):
    group_by_arrival_time = True
    group_by_arrival_time_method = group_by_arrival_time_method
    after_all_players_arrive = assign_treatment_and_pseudonyms
    title_text = 'Waiting for Other Participants'
    body_text = (
        'Please wait while we gather other participants for the study. This may take a few moments.<br><br>'
        '<strong>To stay eligible, please keep this tab open and active.</strong><br><br>'
        'If we are unable to form a group within <strong>10 minutes</strong>, '
        'you will automatically exit the study and receive a partial payment of <strong>£2</strong> '
        'to compensate you for your time.<br><br>'
        '<span style="color: #d9534f;"><em>If you close or navigate away from this tab, you may be timed out and '
        'ineligible for payment.</em></span>'
    )

    @staticmethod
    def is_displayed(player: Player):
        return player.round_number == 1

    @staticmethod
    def app_after_this_page(player, upcoming_apps):
        if player.participant.vars.get('was_timed_out', False):
            return 'NonConsent_EarlyExit_App'

class Certainty_Low_Instructions(Page):
    form_model = 'player'
    form_fields = ['certainty_low_q1', 'certainty_low_q2', 'certainty_low_q3', 
                   'certainty_low_q4', 'certainty_low_q5']

    @staticmethod
    def is_displayed(player: Player):
        return player.round_number == 1 and player.group.treatment == '100'

    @staticmethod
    def get_timeout_seconds(player: Player):
        return 10 * 60 # 10 minutes

    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        if timeout_happened:
            # Autofill all control questions with default values
            player.certainty_low_q1 = 'a'
            player.certainty_low_q2 = 'c'
            player.certainty_low_q3 = 'b'
            player.certainty_low_q4 = 'a'
            player.certainty_low_q5 = 'b'
            player.missed_instruction_or_check = True # Optional tracking variable
        else:
            player.missed_instruction_or_check = False

    @staticmethod
    def error_message(player: Player, values):
        if player.missed_instruction_or_check:
            return # Skip validation if the player timed out
        
        errors = {}

        if values['certainty_low_q1'] != 'a':
            errors['certainty_low_q1'] = "That's incorrect. Please try again."
        if values['certainty_low_q2'] != 'c':
            errors['certainty_low_q2'] = "That's incorrect. Please try again."
        if values['certainty_low_q3'] != 'b':
            errors['certainty_low_q3'] = "That's incorrect. Please try again."
        if values['certainty_low_q4'] != 'a':
            errors['certainty_low_q4'] = "That's incorrect. Please try again."
        if values['certainty_low_q5'] != 'b':
            errors['certainty_low_q5'] = "That's incorrect. Please try again."

        return errors or None

class Uncertainty_Low_Instructions(Page):
    form_model = 'player'
    form_fields = [
        'uncertainty_low_q1', 'uncertainty_low_q2', 'uncertainty_low_q3',
        'uncertainty_low_q4', 'uncertainty_low_q5', 'uncertainty_low_q6', 'uncertainty_low_q7'
    ]

    @staticmethod
    def is_displayed(player: Player):
        return (
            player.round_number == 1 and
            player.group.treatment in ['50-150', '85-115', '95-105', '135-165', '145-155']
        )

    @staticmethod
    def get_timeout_seconds(player: Player):
        return 10 * 60 # 10 minutes

    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        if timeout_happened:
            # Autofill with correct answers
            player.uncertainty_low_q1 = 'a'
            player.uncertainty_low_q2 = 'a'
            player.uncertainty_low_q3 = 'c'
            player.uncertainty_low_q4 = 'b'
            player.uncertainty_low_q5 = 'a'
            player.uncertainty_low_q6 = 'b'
            player.uncertainty_low_q7 = 'c'

            # Do NOT count toward consecutive autofills
            player.participant.vars['missed_instruction_or_check'] = True
            player.missed_instruction_or_check = True
        else:
            player.missed_instruction_or_check = False

    @staticmethod
    def error_message(player: Player, values):
        if getattr(player, 'timeout_happened', False):
            return # Skip validation if autofilled

        errors = {}
        if values['uncertainty_low_q1'] != 'a':
            errors['uncertainty_low_q1'] = "That's incorrect. Please try again."
        if values['uncertainty_low_q2'] != 'a':
            errors['uncertainty_low_q2'] = "That's incorrect. Please try again."
        if values['uncertainty_low_q3'] != 'c':
            errors['uncertainty_low_q3'] = "That's incorrect. Please try again."
        if values['uncertainty_low_q4'] != 'b':
            errors['uncertainty_low_q4'] = "That's incorrect. Please try again."
        if values['uncertainty_low_q5'] != 'a':
            errors['uncertainty_low_q5'] = "That's incorrect. Please try again."
        if values['uncertainty_low_q6'] != 'b':
            errors['uncertainty_low_q6'] = "That's incorrect. Please try again."
        if values['uncertainty_low_q7'] != 'c':
            errors['uncertainty_low_q7'] = "That's incorrect. Please try again."

        return errors or None

class Certainty_High_Instructions(Page):
    form_model = 'player'
    form_fields = [
        'certainty_high_q1', 'certainty_high_q2', 'certainty_high_q3',
        'certainty_high_q4', 'certainty_high_q5'
    ]
    
    @staticmethod
    def is_displayed(player: Player):
        return player.round_number == 1 and player.group.treatment == '150'

    @staticmethod
    def get_timeout_seconds(player: Player):
        return 10 * 60 # 10 minutes

    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        if timeout_happened:
            # Autofill correct answers
            player.certainty_high_q1 = 'a'
            player.certainty_high_q2 = 'c'
            player.certainty_high_q3 = 'b'
            player.certainty_high_q4 = 'a'
            player.certainty_high_q5 = 'b'

            # Do NOT count toward consecutive autofills
            player.participant.vars['missed_instruction_or_check'] = True
            player.missed_instruction_or_check = True
        else:
            player.missed_instruction_or_check = False

    @staticmethod
    def error_message(player: Player, values):
        if getattr(player, 'timeout_happened', False):
            return # Skip validation if page was autofilled due to timeout

        errors = {}
        if values['certainty_high_q1'] != 'a':
            errors['certainty_high_q1'] = "That's incorrect. Please try again."
        if values['certainty_high_q2'] != 'c':
            errors['certainty_high_q2'] = "That's incorrect. Please try again."
        if values['certainty_high_q3'] != 'b':
            errors['certainty_high_q3'] = "That's incorrect. Please try again."
        if values['certainty_high_q4'] != 'a':
            errors['certainty_high_q4'] = "That's incorrect. Please try again."
        if values['certainty_high_q5'] != 'b':
            errors['certainty_high_q5'] = "That's incorrect. Please try again."

        return errors or None

class Uncertainty_High_Instructions(Page):
    form_model = 'player'
    form_fields = [
        'uncertainty_high_q1', 'uncertainty_high_q2', 'uncertainty_high_q3',
        'uncertainty_high_q4', 'uncertainty_high_q5', 'uncertainty_high_q6', 'uncertainty_high_q7'
    ]
    
    @staticmethod
    def is_displayed(player: Player):
        return player.round_number == 1 and player.group.treatment == '100-200'

    @staticmethod
    def get_timeout_seconds(player: Player):
        return 10 * 60 # 10 minutes

    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        if timeout_happened:
            # Autofill correct answers
            player.uncertainty_high_q1 = 'a'
            player.uncertainty_high_q2 = 'a'
            player.uncertainty_high_q3 = 'c'
            player.uncertainty_high_q4 = 'b'
            player.uncertainty_high_q5 = 'a'
            player.uncertainty_high_q6 = 'b'
            player.uncertainty_high_q7 = 'c'

            # Do NOT count toward consecutive autofills
            player.participant.vars['missed_instruction_or_check'] = True
            player.missed_instruction_or_check = True
        else:
            player.missed_instruction_or_check = False

    @staticmethod
    def error_message(player: Player, values):
        if getattr(player, 'timeout_happened', False):
            return # Skip validation if autofilled

        errors = {}
        if values['uncertainty_high_q1'] != 'a':
            errors['uncertainty_high_q1'] = "That's incorrect. Please try again."
        if values['uncertainty_high_q2'] != 'a':
            errors['uncertainty_high_q2'] = "That's incorrect. Please try again."
        if values['uncertainty_high_q3'] != 'c':
            errors['uncertainty_high_q3'] = "That's incorrect. Please try again."
        if values['uncertainty_high_q4'] != 'b':
            errors['uncertainty_high_q4'] = "That's incorrect. Please try again."
        if values['uncertainty_high_q5'] != 'a':
            errors['uncertainty_high_q5'] = "That's incorrect. Please try again."
        if values['uncertainty_high_q6'] != 'b':
            errors['uncertainty_high_q6'] = "That's incorrect. Please try again."
        if values['uncertainty_high_q7'] != 'c':
            errors['uncertainty_high_q7'] = "That's incorrect. Please try again."

        return errors or None

class Get_Ready(Page):
    form_model = 'player'
    timeout_seconds = 60
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 1
        return player.round_number == 1

class Carry_Forward(WaitPage):
    after_all_players_arrive = carry_forward
    
    @staticmethod
    def is_displayed(player: Player):
        return player.round_number > 1

class Wait_1(WaitPage):  
    title_text = 'Waiting for Other Participants'
    body_text = 'Please wait while the other participants finish reading the ' \
    'instructions and responding to the control questions.'
        
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 1
        return player.round_number == 1

class ProposalPledgeReminder(Page):
    timeout_seconds = 90

    def is_displayed(player):
        # Show this page before proposals in round 1
        return player.round_number == 1

class Proposal_Round1(Page):
    form_model = 'player'
    form_fields = ['proposal_round1']

    @staticmethod
    def is_displayed(player):
        # Show this page only in round 1
        return player.round_number == 1

    @staticmethod
    def get_timeout_seconds(player):
        return 1 if player.participant.vars.get('is_dropout', False) else 60

    @staticmethod
    def before_next_page(player, timeout_happened):
        participant = player.participant

        if timeout_happened:
            treatment = player.group.treatment # e.g., '100', '150', etc.

            if treatment in ['100', '50-150', '85-115', '95-105', '135-165', '145-155']:
                player.proposal_round1 = 100
            elif treatment in ['150', '100-200']:
                player.proposal_round1 = 150           
            else:
                raise ValueError(f"Unexpected treatment: {treatment}")

            player.was_proposal1_autofilled = True

            participant.vars['autofill_count'] = participant.vars.get('autofill_count', 0) + 1
            participant.vars['consecutive_autofills'] = participant.vars.get('consecutive_autofills', 0) + 1

            if participant.vars['consecutive_autofills'] >= 3:
                participant.vars['is_dropout'] = True
                player.is_dropout_this_round = True
        else:
            player.was_proposal1_autofilled = False
            player.is_dropout_this_round = False
            participant.vars['consecutive_autofills'] = 0

class Wait_2(WaitPage):
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 1
        return player.round_number == 1

class Pledge_Round1(Page):
    form_model = 'player'
    form_fields = ['pledge_round1']

    @staticmethod
    def is_displayed(player):
        # Show this page only in round 1
        return player.round_number == 1

    @staticmethod
    def get_timeout_seconds(player):
        return 1 if player.participant.vars.get('is_dropout', False) else 60

    @staticmethod
    def before_next_page(player, timeout_happened):
        participant = player.participant

        if timeout_happened:
            treatment = player.group.treatment

            if treatment in ['100', '50-150', '85-115', '95-105', '135-165', '145-155']:
                player.pledge_round1 = 20
            elif treatment in ['150', '100-200']:
                player.pledge_round1 = 30           
            else:
                raise ValueError(f"Unexpected treatment: {treatment}")

            player.was_pledge1_autofilled = True

            participant.vars['autofill_count'] = participant.vars.get('autofill_count', 0) + 1
            participant.vars['consecutive_autofills'] = participant.vars.get('consecutive_autofills', 0) + 1

            if participant.vars['consecutive_autofills'] >= 3:
                participant.vars['is_dropout'] = True
                player.is_dropout_this_round = True
        else:
            player.was_pledge1_autofilled = False
            player.is_dropout_this_round = False
            participant.vars['consecutive_autofills'] = 0

    @staticmethod
    def vars_for_template(player: Player):
        group = player.group
        players = player.group.get_players() # Load players once at the start
        
        proposals = [p.in_round(1).proposal_round1 for p in players]
        
        pseudonyms = [p.pseudonym for p in players] # Assign pseudonyms using loaded players
        
        avg = sum(proposals) / len(proposals) if proposals else 0
        
        return {
            'pseudonyms_proposals': zip(pseudonyms, proposals), # Pair names with proposals
            'avg': avg
        }

class Wait_3(WaitPage):
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 1
        return player.round_number == 1

class Feedback_Round1(Page):
    form_model = 'player'
    timeout_seconds = 30
    timer_text = 'Time left on this page:'
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 1
        return player.round_number == 1
    
    @staticmethod
    def vars_for_template(player: Player):
        group = player.group
        players = player.group.get_players() # Load players once at the start
        
        proposals = [p.in_round(1).proposal_round1 for p in players]
        pledges = [p.in_round(1).pledge_round1 for p in players]
        
        pseudonyms = [p.pseudonym for p in players] # Assign pseudonyms using loaded players
        
        avg = sum(proposals) / len(proposals) if proposals else 0
        total_pledge = sum(pledges) if pledges else 0 # Ensure total pledge doesn't error out
        
        return {
            'pseudonyms_proposals_pledges': list(zip(pseudonyms, proposals, pledges)), # Pair names, proposals, and pledges
            'avg': avg,
            'total_pledge': total_pledge
        }

class Wait_4(WaitPage):
    after_all_players_arrive = process_contributions
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 6
        return player.round_number == 6

class Early_Warning_Signal(Page):
    form_model = 'player'
    timeout_seconds = 60 # fallback timer
    timer_text = 'Time left on this page:'

    @staticmethod
    def is_displayed(player: Player):
        group = player.group
        # Show this page only in round 6 and for the early-warning treatments
        return player.round_number == 6 and player.group.treatment in ['85-115','95-105','135-165','145-155']

class Proposal_Round6(Page):
    form_model = 'player'
    form_fields = ['proposal_round6']
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 6
        return player.round_number == 6

    @staticmethod
    def get_timeout_seconds(player: Player):
        return 1 if player.participant.vars.get('is_dropout', False) else 60

    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        participant = player.participant
        group = player.group
        players = group.get_players()

        # Compute total contributions at end of Round 5
        total_contribution = sum(p.in_round(5).cumulative_contribution for p in players)

        if timeout_happened:
            treatment = group.treatment

            if treatment in ['100', '50-150', '85-115', '95-105']:
                player.proposal_round6 = 100
            elif treatment in ['150', '100-200', '135-165', '145-155']:
                player.proposal_round6 = 150
            else:
                raise ValueError(f"Unexpected treatment: {treatment}")

            player.was_proposal6_autofilled = True

            participant.vars['autofill_count'] = participant.vars.get('autofill_count', 0) + 1
            participant.vars['consecutive_autofills'] = participant.vars.get('consecutive_autofills', 0) + 1

            if participant.vars['consecutive_autofills'] >= 3:
                participant.vars['is_dropout'] = True
                player.is_dropout_this_round = True
        else:
            # Manual entry: ensure it's not below total contributions
            if player.proposal_round6 < total_contribution:
                raise ValueError(
                    f"Your proposal must be at least {total_contribution}, "
                    f"which is the amount the group has already contributed."
                )

            player.was_proposal6_autofilled = False
            player.is_dropout_this_round = False
            participant.vars['consecutive_autofills'] = 0

    @staticmethod
    def vars_for_template(player: Player):
        group = player.group
        players = group.get_players() # Load players once

        # Retrieve Round 1 data
        original_proposals = [p.in_round(1).proposal_round1 for p in players]
        original_pledges = [p.in_round(1).pledge_round1 for p in players]
        
        # Use cumulative_contribution from Round 5
        cumulative_contributions = [p.in_round(5).cumulative_contribution for p in players]

        # Calculate Average Proposal (Rounds 1-5)
        avg = sum(original_proposals) / len(original_proposals) if original_proposals else 0
        
        # Calculate Total Pledge
        total_pledge = sum(original_pledges) if original_pledges else 0
        
        # Calculate Total Contributions (sum of cumulative contributions across players)
        total_contribution = sum(cumulative_contributions) if cumulative_contributions else 0
        
        pseudonyms = [p.pseudonym for p in players]

        return {
            'pseudonyms_data': list(zip(pseudonyms, original_proposals, original_pledges, cumulative_contributions)),
            'avg': avg, # Add average proposal
            'total_pledge': total_pledge, # Add total pledge
            'total_contribution': total_contribution # Add total contribution
        }

class Wait_5(WaitPage):
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 6
        return player.round_number == 6

class Pledge_Round6(Page):
    form_model = 'player'
    form_fields = ['pledge_round6']

    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 6
        return player.round_number == 6

    @staticmethod
    def get_timeout_seconds(player: Player):
        return 1 if player.participant.vars.get('is_dropout', False) else 60

    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        participant = player.participant
        treatment = player.group.treatment
        cumulative_contribution = player.in_round(5).cumulative_contribution

        if timeout_happened:
            if treatment in ['100', '50-150', '85-115', '95-105']:
                player.pledge_round6 = 20
            elif    treatment in ['150', '100-200', '135-165', '145-155']:
                player.pledge_round6 = 30
            else:
                raise ValueError(f"Unexpected treatment: {treatment}")

            player.was_pledge6_autofilled = True

            participant.vars['autofill_count'] = participant.vars.get('autofill_count', 0) + 1
            participant.vars['consecutive_autofills'] = participant.vars.get('consecutive_autofills', 0) + 1

            if participant.vars['consecutive_autofills'] >= 3:
                participant.vars['is_dropout'] = True
                player.is_dropout_this_round = True
        else:
            min_val = cumulative_contribution
            if player.pledge_round6 < min_val:
                raise ValueError(
                    f"Your pledge must be at least {min_val}, "
                    f"which is the amount you have already contributed."
                )

            player.was_pledge6_autofilled = False
            player.is_dropout_this_round = False
            participant.vars['consecutive_autofills'] = 0

    @staticmethod
    def vars_for_template(player: Player):
        group = player.group
        players = group.get_players() # Load players once

        # Retrieve Round 1 data
        original_pledges = [p.in_round(1).pledge_round1 for p in players]
        new_proposals = [p.in_round(6).proposal_round6 for p in players]
        
        # Use cumulative_contribution from Round 5
        cumulative_contributions = [p.in_round(5).cumulative_contribution for p in players]

        # Calculate Average Proposal (Rounds 1-5)
        avg_new_proposal = sum(new_proposals) / len(new_proposals) if new_proposals else 0
        
        # Calculate Total Pledge
        total_pledge = sum(original_pledges) if original_pledges else 0
        
        # Calculate Total Contributions (sum of cumulative contributions across players)
        total_contribution = sum(cumulative_contributions) if cumulative_contributions else 0
        
        pseudonyms = [p.pseudonym for p in players]

        return {
            'pseudonyms_data': list(zip(pseudonyms, new_proposals, original_pledges, cumulative_contributions)),
            'avg_new_proposal': avg_new_proposal,
            'total_pledge': total_pledge,
            'total_contribution': total_contribution
        }

class Wait_6(WaitPage):
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 6
        return player.round_number == 6

class Feedback_Round6(Page):
    form_model = 'player'
    timeout_seconds = 30
    timer_text = 'Time left on this page:'
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 6
        return player.round_number == 6
    
    @staticmethod
    def vars_for_template(player: Player):
        group = player.group
        players = player.group.get_players() # Load players once
        
        # Retrieve Old (Round 1) Data
        new_pledges = [p.in_round(6).pledge_round6 for p in players]
        
        # Retrieve New (Round 6) Data
        new_proposals = [p.in_round(6).proposal_round6 for p in players]  
        
        # Retrieve Total Contributions from Rounds 1-5
        cumulative_contributions = [p.in_round(5).cumulative_contribution for p in players]
        
        # Calculate Average New Proposal for Display
        avg_new_proposal = sum(new_proposals) / len(new_proposals) if new_proposals else 0
        
        # Calculate Total Pledge
        total_new_pledge = sum(new_pledges) if new_pledges else 0
        
        # Calculate Total Contributions (Sum of Cumulative Contributions)
        total_contribution = sum(cumulative_contributions) if cumulative_contributions else 0
        
        pseudonyms = [p.pseudonym for p in players]  
        
        return {
            'pseudonyms_data': list(zip(pseudonyms, new_proposals, new_pledges, cumulative_contributions)),
            'avg_new_proposal': avg_new_proposal, # Average new proposal
            'total_new_pledge': total_new_pledge, # Total new pledge
            'total_contribution': total_contribution # Total contribution (Rounds 1-5)
        }

class Contribution(Page):
    form_model = 'player'
    form_fields = ['contribution']

    @staticmethod
    def is_displayed(player: Player):
        return True # Runs every round

    @staticmethod
    def get_timeout_seconds(player):
        return 1 if player.participant.vars.get('is_dropout', False) else 60
    
    @staticmethod
    def before_next_page(player, timeout_happened):
        participant = player.participant

        if timeout_happened:
            player.contribution = random.choices([0, 2, 4], weights=[0.238, 0.579, 0.183])[0]
            player.was_contribution_autofilled = True

            participant.vars['autofill_count'] = participant.vars.get('autofill_count', 0) + 1
            participant.vars['consecutive_autofills'] = participant.vars.get('consecutive_autofills', 0) + 1

            if participant.vars['consecutive_autofills'] >= 3:
                participant.vars['is_dropout'] = True
                player.is_dropout_this_round = True
        else:
            player.was_contribution_autofilled = False
            player.is_dropout_this_round = False
            participant.vars['consecutive_autofills'] = 0

class Wait_7(WaitPage):
    after_all_players_arrive = process_contributions
    
    @staticmethod
    def is_displayed(player: Player):
        return True # Runs every round

class Contribution_Feedback(Page):
    form_model = 'player'
    timeout_seconds = 30
    timer_text = 'Time left on this page:'
    
    @staticmethod
    def is_displayed(player: Player):
        return True # Runs every round
    
    @staticmethod
    def vars_for_template(player: Player):
        group = player.group
        players = player.group.get_players() # Load players once at the start
        
        if player.round_number < 6:
            proposals = [p.in_round(1).proposal_round1 for p in players]
            pledges = [p.in_round(1).pledge_round1 for p in players]
        else:
            proposals = [p.in_round(6).proposal_round6 for p in players]
            pledges = [p.in_round(6).pledge_round6 for p in players]
        
        pseudonyms = [p.pseudonym for p in players] # Assign pseudonyms using loaded players
        
        avg = sum(proposals) / len(proposals) if proposals else 0
        total_pledge = sum(pledges) if pledges else 0 # Ensure total pledge doesn't error out
        
        return {
            'pseudonyms_proposals_pledges': list(zip(pseudonyms, proposals, pledges)), # Pair names, proposals, and pledges
            'avg': avg,
            'total_pledge': total_pledge
        }

class Threshold_Animation(Page):
    form_model = 'player'
    timeout_seconds = 15 # In case of java script issues! The timer is hidden on the page
    timer_text = 'Time left on this page:'
    
    @staticmethod
    def is_displayed(player: Player):
        group = player.group
        # Show this page only in round 10 and for the uncertainty treatments
        return player.round_number == 10 and player.group.treatment in ['50-150','100-200','85-115','95-105','135-165','145-155']

class Wait_8(WaitPage):
    after_all_players_arrive = compute_group_results
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 10
        return player.round_number == 10

class Results(Page):
    form_model = 'player'
    timeout_seconds = 30
    timer_text = 'Time left on this page:'
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 10
        return player.round_number == 10

class Demographics(Page):
    form_model = 'player'
    form_fields = ['age', 'gender']

    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in round 10
        return player.round_number == 10

    @staticmethod
    def get_timeout_seconds(player: Player):
        return 60 # 60-second timer

    @staticmethod
    def before_next_page(player: Player, timeout_happened):
        if timeout_happened:
            player.age = 100
            player.gender = 'Other'

class Debrief_Sheet(Page):
    form_model = 'player'
    timeout_seconds = 90 # 90-second timer
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 10
        return player.round_number == 10

class Goodbye(Page):
    form_model = 'player'
    
    @staticmethod
    def is_displayed(player: Player):
        # Show this page only in rounds 10
        return player.round_number == 10
    
    def vars_for_template(player: Player):
        return {
            'was_timed_out': player.participant.vars.get('was_timed_out', False)
        }

# ######################################################################################################################
# PAGE SEQUENCE
# ######################################################################################################################

page_sequence = [
    Wait_Room, 
    Certainty_Low_Instructions, 
    Uncertainty_Low_Instructions, 
    Certainty_High_Instructions, 
    Uncertainty_High_Instructions, 
    Get_Ready, 
    Carry_Forward, 
    Wait_1,
    ProposalPledgeReminder, 
    Proposal_Round1, 
    Wait_2, 
    Pledge_Round1, 
    Wait_3, 
    Feedback_Round1, 
    Wait_4, 
    Early_Warning_Signal, 
    Proposal_Round6, 
    Wait_5, 
    Pledge_Round6, 
    Wait_6, 
    Feedback_Round6, 
    Contribution, 
    Wait_7, 
    Contribution_Feedback, 
    Threshold_Animation, 
    Wait_8, 
    Results, 
    Demographics, 
    Debrief_Sheet, 
    Goodbye
]

# ######################################################################################################################
# ADMIN REPORT
# ######################################################################################################################

# Custom export function for admin report 
def custom_export(players):
    # Header row
    yield ['participant_code', 'prolific_id', 'consent_given', 'was_timed_out', 'partial_bonus_issued', 'payoff']

    # Only include each participant once
    seen_participants = set()

    for p in players:
        participant = p.participant
        if participant.code in seen_participants:
            continue
        seen_participants.add(participant.code)

        yield [
            participant.code,
            participant.vars.get('prolific_id', ''),
            participant.vars.get('consent_given', 'N/A'),
            participant.vars.get('was_timed_out', False),
            participant.vars.get('partial_bonus_issued', False),
            float(participant.payoff),
        ]
