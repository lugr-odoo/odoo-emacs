import { describe, expect, test } from "@odoo/hoot";

describe.current.tags("desktop");

describe("fixture suite", () => {
    test("first test", async () => {
        expect(1).toBe(1);
    });
    test("one-line test", () => expect(2).toBe(2));
});

test("top-level test", async () => {
    expect(true).toBe(true);
});
