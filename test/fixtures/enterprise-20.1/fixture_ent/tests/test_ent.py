from odoo.tests import HttpCase


class TestFixtureEnt(HttpCase):

    def test_ent_tour(self):
        self.start_tour("/odoo", "fixture_tour", login="admin")
