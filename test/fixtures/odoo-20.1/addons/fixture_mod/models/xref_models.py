from odoo import fields, models


class XrefMixin(models.AbstractModel):
    _name = 'fixture.mixin'
    _description = "Fixture Mixin"

    mixin_flag = fields.Boolean()


class XrefOrder(models.Model):
    _name = 'fixture.order'
    _inherit = [
        'fixture.mixin',
    ]
    _description = "Fixture Order"

    state = fields.Selection([('draft', "Draft"), ('done', "Done")])
    count = fields.Integer()
    line_ids = fields.One2many(
        'fixture.order.line', 'order_id')


class XrefOrderLine(models.Model):
    _name = 'fixture.order.line'
    _description = "Fixture Order Line"

    order_id = fields.Many2one(comodel_name='fixture.order')
    qty = fields.Float()


class XrefOrderExtension(models.Model):
    _inherit = 'fixture.order'

    count = fields.Integer(string="Overridden count")


class XrefOther(models.Model):
    _name = 'fixture.other'
    _description = "Same field name, other model"

    count = fields.Integer()
