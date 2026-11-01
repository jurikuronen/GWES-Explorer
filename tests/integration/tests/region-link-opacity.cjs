const test = require('node:test');
const assert = require('node:assert/strict');
const { createView, setSignal, markItems } = require('../vega.cjs');

test('region link opacity can be adjusted', async testContext => {
    const vegaView = await createView(testContext);

    const regionLinks = vegaView.data('region_links').filter(link => link.source !== link.target);
    assert.ok(regionLinks.length > 0, 'Links between different regions are missing from the plot data');

    // Sets the opacity adjustment and returns the link's opacity.
    async function getLinkOpacityAfterAdjustment(regionLink, opacityAdjustment) {
        await setSignal(vegaView, 'region_link_opacity_adjustment', opacityAdjustment);

        const drawnLink = markItems(vegaView, 'region_link').find(
            link => link.datum.source === regionLink.source && link.datum.target === regionLink.target
        );
        assert.ok(drawnLink, 'The region link is missing from the plot');

        const linkLine = drawnLink.items.find(mark => mark.marktype === 'line');
        assert.ok(linkLine, 'The region link has no line mark');
        assert.ok(linkLine.items.length > 0, 'The region link has no line items');
        return linkLine.items.map(linkItem => linkItem.strokeOpacity);
    }

    for (const regionLink of regionLinks) {
        const cases = [
            { name: 'default', selectedRegions: [null, null] },
            { name: 'active', selectedRegions: [regionLink.source, null] },
            { name: 'selected', selectedRegions: [regionLink.source, regionLink.target] },
            { name: 'hidden', selectedRegions: [regionLink.source, regionLink.target] }
        ];

        for (const opacityCase of cases) {
            await setSignal(vegaView, 'selected_region_1', opacityCase.selectedRegions[0]);
            await setSignal(vegaView, 'selected_region_2', opacityCase.selectedRegions[1]);
            await setSignal(vegaView, 'show_region_links', opacityCase.name !== 'hidden');

            // Doubling the opacity adjustment should double the drawn opacity.
            const linkOpacityAt04 = await getLinkOpacityAfterAdjustment(regionLink, 0.4);
            const linkOpacityAt08 = await getLinkOpacityAfterAdjustment(regionLink, 0.8);
            const opacityCaseLabel = `${opacityCase.name} link between regions` +
                ` ${regionLink.source}–${regionLink.target}`;
            assert.equal(
                linkOpacityAt08.length, linkOpacityAt04.length, `Link item count changed for ${opacityCaseLabel}`
            );

            for (const [itemIndex, itemOpacityAt04] of linkOpacityAt04.entries()) {
                const itemOpacityAt08 = linkOpacityAt08[itemIndex];
                if (opacityCase.name === 'hidden') {
                    assert.equal(itemOpacityAt04, 0, `Hidden link is visible at adjustment 0.4: ${opacityCaseLabel}`);
                    assert.equal(itemOpacityAt08, 0, `Hidden link is visible at adjustment 0.8: ${opacityCaseLabel}`);
                } else {
                    assert.ok(
                        Number.isFinite(itemOpacityAt04) && itemOpacityAt04 > 0,
                        `Invalid opacity at adjustment 0.4 for ${opacityCaseLabel}`
                    );
                    assert.ok(
                        Number.isFinite(itemOpacityAt08) && itemOpacityAt08 > 0,
                        `Invalid opacity at adjustment 0.8 for ${opacityCaseLabel}`
                    );
                    assert.ok(
                        Math.abs(itemOpacityAt08 - 2 * itemOpacityAt04) < 1e-8,
                        `Doubling the opacity adjustment did not double the opacity for ${opacityCaseLabel}`
                    );
                }
            }
        }
    }
});
