import { Component } from "@odoo/owl";
import { registry } from "@web/core/registry";
import { patch } from "@web/core/utils/patch";
import { FormController } from "@web/views/form/form_controller";

const fieldRegistry = registry.category("fields");

function helper(node) {
    return node.firstChild;
}

export const double = (x) => x * 2;
export const fetchAll = async ({ model,
                                 domain }) => [];

export class FixtureComponent extends Component {
    static template = "fixture_mod.FixtureComponent";
    static props = { record: Object };

    setup() {
        this.state = { open: false };
        if (this.props.record) {
            this.load();
        }
    }

    get title() {
        return "notAMethod() { in a string }";
    }

    // commented() {
    async load() {
        const inner = {
            notAMember() {},
        };
        return inner;
    }

    static compare(a, b) {
        return a - b;
    }

    #secret() {}
}

patch(FormController.prototype, {
    setup() {
        super.setup();
    },
    async onSave() {},
});

patch(FormController, {
    props: [],
    extra() {},
});

registry.category("actions").add("fixture_action", FixtureComponent);
registry
    .category("services")
    .add("fixture_service", { start() {} });
fieldRegistry.add("fixture_field", { component: FixtureComponent });
