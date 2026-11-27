from odoo import fields, models


class FixtureModel(models.Model):
    _name = 'fixture.model'
    _description = "Fixture Model"

    name = fields.Char()
