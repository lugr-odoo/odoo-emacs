{
    'name': "Fixture Module",
    'depends': ['base'],
    'data': [
        'security/ir.model.access.csv',
        'views/views.xml',
    ],
    'assets': {
        'web.assets_tests': ['fixture_mod/static/tests/tours/**/*'],
        'web.assets_unit_tests': ['fixture_mod/static/tests/**/*.test.js'],
    },
}
