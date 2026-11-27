import { describe, expect, test } from "@odoo/hoot";

describe.current.tags("desktop");

describe("fixture suite", () => {
    test("first test", async () => {
        expect(1).toBe(1);
    });
});

test("top-level test", async () => {
    expect(true).toBe(true);
});
