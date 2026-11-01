const test = require('node:test');
const assert = require('node:assert/strict');
const { createView, setSignal, markItems } = require('../vega.cjs');

test('outliers stay at their expected positions within features during rotation', async testContext => {
    const vegaView = await createView(testContext);
    const outlierPositions = vegaView.data('position_data');
    assert.ok(outlierPositions.length > 0, 'Outlier positions are missing from the circular plot data');

    // Collect the unique region IDs from the outlier data into an array.
    const regionIds = [...new Set(outlierPositions.map(outlier => outlier.region))];
    const fullCircleAngle = 2 * Math.PI;

    for (const featureView of [1, 2]) {
        for (const regionId of regionIds) {
            await setSignal(vegaView, `selected_region_${featureView}`, regionId);
            const expectedMarkerCount = outlierPositions.filter(outlier => outlier.region === regionId).length;

            // Check every degree only in the first region.
            const rotationStepDegrees = regionId === regionIds[0] ? 1 : 45;
            for (let rotationDegrees = 0; rotationDegrees < 360; rotationDegrees += rotationStepDegrees) {
                await setSignal(vegaView, `feature_view_${featureView}_rotation`, rotationDegrees);
                const featureArcs = markItems(vegaView, `feature_arc_${featureView}`);
                const outlierMarkers = markItems(vegaView, `position_symbol_${featureView}`);
                assert.equal(
                    outlierMarkers.length,
                    expectedMarkerCount,
                    `Incorrect marker count for region ${regionId} in view ${featureView}` +
                        ` at ${rotationDegrees} degrees`
                );

                for (const outlierMarker of outlierMarkers) {
                    const featureArc = featureArcs.find(
                        arc => arc.datum.feature_row === outlierMarker.datum.feature_row
                    );
                    assert.ok(featureArc, `Feature for outlier ${outlierMarker.datum.position} is missing`);

                    // Calculate the marker's angle from the circle center (featureArc.x, featureArc.y).
                    const markerAngle = Math.atan2(
                        outlierMarker.x - featureArc.x, featureArc.y - outlierMarker.y
                    );

                    // Calculate the marker's position as a fraction of the marker angle to the feature span.
                    const positionInFeature =
                        ((markerAngle - featureArc.startAngle + 2 * fullCircleAngle) % fullCircleAngle) /
                        (featureArc.endAngle - featureArc.startAngle);

                    assert.ok(
                        Math.abs(positionInFeature - outlierMarker.datum.position_in_feature) < 1e-8,
                        `Outlier ${outlierMarker.datum.position} misplaced in view ${featureView}` +
                            ` at ${rotationDegrees} degrees`
                    );
                }
            }
        }
    }
});
