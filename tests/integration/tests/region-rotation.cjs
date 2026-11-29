const test = require('node:test');
const assert = require('node:assert/strict');
const { createView, setSignal, markItems } = require('../vega.cjs');

// Regression test for a bug where region arc span was incorrectly calculated at 85–87 degrees.
test('circular plot rotation calculates region arc angles correctly', async testContext => {
    const vegaView = await createView(testContext);
    await setSignal(vegaView, 'circle_rotation', 0);

    const regionArcsAtZero = new Map();
    for (const regionArc of markItems(vegaView, 'region_arc')) {
        const width = regionArc.endAngle - regionArc.startAngle;
        assert.ok(Number.isFinite(width) && width > 0, `Invalid width for region ${regionArc.datum.id}`);
        regionArcsAtZero.set(regionArc.datum.id, { startAngle: regionArc.startAngle, width });
    }
    assert.ok(regionArcsAtZero.size > 0);

    for (let rotationDegrees = 1; rotationDegrees < 360; rotationDegrees++) {
        await setSignal(vegaView, 'circle_rotation', rotationDegrees);

        const regionArcs = markItems(vegaView, 'region_arc');
        assert.equal(regionArcs.length, regionArcsAtZero.size,
            `Region arc count changed at ${rotationDegrees}°`);

        for (const regionArc of regionArcs) {
            const arcAtZero = regionArcsAtZero.get(regionArc.datum.id);
            assert.ok(arcAtZero, `Unexpected region ${regionArc.datum.id}`);
            const observedRotationDegrees = ((regionArc.startAngle - arcAtZero.startAngle) * 180 / Math.PI + 360) % 360;
            assert.ok(Math.abs(observedRotationDegrees - rotationDegrees) < 1e-8,
                `Region ${regionArc.datum.id} rotated ${observedRotationDegrees}°, expected ${rotationDegrees}°`);

            const width = regionArc.endAngle - regionArc.startAngle;
            assert.ok(Math.abs(width - arcAtZero.width) < 1e-8,
                `Region ${regionArc.datum.id} width changed at ${rotationDegrees}°`);
        }
    }
});
