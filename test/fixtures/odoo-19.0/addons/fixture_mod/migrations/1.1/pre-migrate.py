def migrate(cr, version):
    cr.execute("""
        UPDATE fixture_model
           SET name = 'x'
         WHERE name IS NULL
    """)
