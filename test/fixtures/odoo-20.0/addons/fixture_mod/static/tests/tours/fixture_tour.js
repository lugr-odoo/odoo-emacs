import { registry } from "@web/core/registry";

registry.category("web_tour.tours").add("fixture_tour", {
    url: "/odoo",
    steps: () => [
        {
            trigger: ".o_app[data-menu-xmlid='fixture_mod.fixture_menu_root']",
            run: "click",
        },
        {
            trigger: ".o_form_view",
        },
    ],
});
