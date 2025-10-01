from os import environ
SESSION_CONFIG_DEFAULTS = dict(real_world_currency_per_point=1, participation_fee=6)
SESSION_CONFIGS = [
    dict(name='Damage_Prevention_Game',
         display_name='Damage Prevention Game', 
         num_demo_participants=5,
         use_browser_bots=False, 
         app_sequence=['Consent_App', 'Climate_Game_App', 'NonConsent_EarlyExit_App'], 
         completionlink='https://app.prolific.com/submissions/complete?cc=CLF3JEPD',
    )
]       
LANGUAGE_CODE = 'en'
REAL_WORLD_CURRENCY_CODE = 'GBP'
USE_POINTS = False
DEMO_PAGE_INTRO_HTML = ''
PARTICIPANT_FIELDS = ['consent_given', 'prolific_id', 'wait_page_arrival']
SESSION_FIELDS = []
ROOMS = [
    dict(
        name='damage_prevention_game',  # this is the URL slug
        display_name='Prolific_Study_Room',
    )
]
ADMIN_USERNAME = 'admin'
# for security, best to set admin password in an environment variable
ADMIN_PASSWORD = environ.get('OTREE_ADMIN_PASSWORD')
SECRET_KEY = 'blahblah'
# if an app is included in SESSION_CONFIGS, you don't need to list it here
INSTALLED_APPS = ['otree']