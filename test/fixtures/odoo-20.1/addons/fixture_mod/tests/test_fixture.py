from odoo.tests import HttpCase, TransactionCase, tagged


class TestFixture(TransactionCase):

    def test_create(self):
        self.env['fixture.model'].create({'name': "x"})

    def test_other(self):
        pass


@tagged('post_install', '-at_install')
class TestFixtureTour(HttpCase):

    def test_tour(self):
        self.start_tour("/odoo", "fixture_tour", login="admin")


class TestFixtureTourMore(HttpCase):

    def test_tour_multiline(self):
        self.start_pos_tour(
            "fixture_tour",
            login="admin",
        )

    def test_not_a_call(self):
        name = "fixture_tour"
        self.assertEqual(name, "fixture_tour")
