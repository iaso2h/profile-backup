"""User-editable backup recipes.

Each module in this package declares one :class:`~profileBackup.profile.Profile`
at import time. Modules are loaded explicitly by
:func:`profileBackup.recipe_loader.load_recipes` — importing this package alone
executes nothing.
"""
