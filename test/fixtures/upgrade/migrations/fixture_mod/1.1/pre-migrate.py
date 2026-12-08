from odoo.upgrade import util


def migrate(cr, version):
    util.explode_execute(
        cr,
        """
        UPDATE fixture_model m
           SET name = '{{literal}}'
         WHERE {parallel_filter}
        """,
        table="fixture_model",
        alias="m",
    )
    query = util.format_query(cr, "SELECT {} FROM {table}", "id", table="fixture_model")
    cr.execute(query)
    util.parallel_execute(cr, util.explode_query_range(cr, "DELETE FROM t WHERE {parallel_filter}", table="t"))
    util.format_query(cr, query, "not SQL itself")
    util.rename_field(cr, "fixture.model", "a", "not sql either")
