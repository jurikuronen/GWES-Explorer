const test = require('node:test');
const assert = require('node:assert/strict');
const { createView, setSignal, markItems } = require('../vega.cjs');

test('feature views have valid radii and marker coordinates', async testContext => {
    const vegaView = await createView(testContext);
    const minimumRadius = vegaView.signal('feature_arc_thickness') + 1;
    assert.ok(Number.isFinite(minimumRadius), 'Invalid minimum view radius');
    const positions = vegaView.data('position_data');
    assert.ok(positions.length > 0, 'Outlier positions are missing');

    for (const featureView of [1, 2]) {
        const radiusSignal = `feature_view_${featureView}_radius`;
        const defaultRadius = vegaView.signal(radiusSignal);
        assert.ok(Number.isFinite(defaultRadius), `Invalid default radius for view ${featureView}`);
        assert.ok(defaultRadius >= minimumRadius, 'Default radius is below the minimum');
        await setSignal(vegaView, `selected_region_${featureView}`, positions[0].region);

        for (const flipInwards of [false, true]) {
            await setSignal(vegaView, `feature_view_${featureView}_flip_inwards`, flipInwards);

            for (let radius = minimumRadius; radius <= defaultRadius; radius++) {
                await setSignal(vegaView, radiusSignal, radius);

                const backgrounds = markItems(vegaView, `feature_background_${featureView}`);
                const context = `view ${featureView}, radius ${radius}, inward labels ${flipInwards}`;
                assert.ok(backgrounds.length > 0, `Missing background: ${context}`);

                for (const background of backgrounds) {
                    assert.ok(
                        Number.isFinite(background.innerRadius) &&
                            Number.isFinite(background.outerRadius) &&
                            background.innerRadius >= 0 &&
                            background.outerRadius > background.innerRadius,
                        `Invalid background radii: ${context}`
                    );
                }

                const featureArcs = markItems(vegaView, `feature_arc_${featureView}`);
                assert.ok(featureArcs.length > 0, `Missing feature arcs: ${context}`);
                for (const arc of featureArcs) {
                    assert.ok(
                        Number.isFinite(arc.innerRadius) && Number.isFinite(arc.outerRadius) &&
                            arc.innerRadius > 0 && arc.outerRadius > arc.innerRadius,
                        `Invalid feature arc radii: ${context}`
                    );
                }

                const markers = markItems(vegaView, `position_symbol_${featureView}`);
                assert.ok(markers.length > 0, `Missing markers: ${context}`);
                const innerRadius = radius - vegaView.signal('feature_arc_thickness');
                for (const marker of markers) {
                    // Very soft check for valid marker positions.
                    assert.ok(
                        Number.isFinite(marker.x) && Number.isFinite(marker.y),
                        `Invalid marker coordinates: ${context}`
                    );
                    const distanceFromCenter = Math.hypot(
                        marker.x - vegaView.signal('center_x'),
                        marker.y - vegaView.signal('center_y')
                    );
                    assert.ok(
                        Math.abs(distanceFromCenter - innerRadius) < 1e-8,
                        `Marker at distance ${distanceFromCenter}, expected ${innerRadius}: ${context}`
                    );
                }
            }
        }
    }
});
