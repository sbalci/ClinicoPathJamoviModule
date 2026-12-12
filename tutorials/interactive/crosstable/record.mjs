#!/usr/bin/env node
// Re-records the Cross Tables tutorial after the module or jamovi changes.
//
//   node tutorials/interactive/crosstable/record.mjs
//
// Writes project.json and tutorial.html next to this file. Needs jamovi with the
// ClinicoPathDescriptives module installed (analysis + example data).

import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { recordTutorial } from '../../../tools/tutorial_recorder/scripted.mjs';

await recordTutorial({
  dir: path.dirname(fileURLToPath(import.meta.url)),
  title: 'Cross Tables in jamovi',
  modules: ['ClinicoPathDescriptives'],
  // [the recorder's draft caption, published hint, published guidance]
  steps: [
    [/^Click "File"/, 'Open the jamovi menu',
      'This tutorial uses an example dataset that is installed together with the ClinicoPathDescriptives module. Start with the menu button (three lines) at the top left.'],
    [/^Click "Open"/, 'Click Open', ''],
    [/^Click "Data Library"/, 'Click Data Library',
      'The Data Library holds the example datasets that come with jamovi and with each installed module.'],
    [/^Click "ClinicoPathDescriptives/, 'Open the ClinicoPathDescriptives folder', ''],
    [/^Click "Histopathology Data Including Analysis/, 'Open "Histopathology Data Including Analysis"',
      'An example dataset of 250 patients with clinical and pathological variables.'],
    [/^Click "Exploration"/, 'Click Exploration',
      'The data opens on the left, with some saved example analyses in the results panel on the right. Cross Tables is in the Exploration menu of the Analyses tab.'],
    [/^Click "Cross Tables/, 'Click Cross Tables', 'It is listed under ClinicoPath Comparisons.'],
    [/^Click "Sex"/, 'Click Sex',
      'The list on the left holds every variable in the data. First pick the characteristics that will become the rows of the table.'],
    [/^Click "Age"/, 'Hold Shift and click Age',
      'Shift-click selects everything from the first click to this one, so Sex and Age are selected together.'],
    [/^Click/, 'Click the arrow next to Dependent variables',
      'The selected variables move into the Dependent variables box.'],
    [/^Click "LVI"/, 'Click LVI', 'LVI is lymphovascular invasion. Add it and PNI (perineural invasion) in the same way.'],
    [/^Click "PNI"/, 'Hold Shift and click PNI', ''],
    [/^Click/, 'Click the arrow next to Dependent variables', ''],
    [/^Drag "Group"/, 'Drag Group',
      'A variable can also be dragged. Press on Group and keep the mouse button down.'],
    [/^Drop it on "Grouping variable"/, 'Drop it on Grouping variable',
      'The grouping variable defines the columns of the table. Each dependent variable is summarised within each group and compared between the groups.'],
    [/^Choose "NEJM" in "Table style"/, 'Choose NEJM in Table style',
      'The table is already in the results panel. Table style changes its layout; NEJM and Lancet follow the look of those journals.'],
    [/^Result/, 'The finished table',
      'Each row is one characteristic and each column one group. Categorical rows show the proportion and the count; Age shows the lower quartile, the median (bold) and the upper quartile. The last column gives the test statistic and the P value, and the footnote names the tests.'],
  ],
  async drive({ click, drag, choose, openExample, openAnalysis }) {
    await openExample('ClinicoPathDescriptives', 'Histopathology Data Including Analysis');
    const panel = await openAnalysis('Exploration', 'Cross Tables');
    await click(panel.variable('Sex'));
    await click(panel.variable('Age'), true);
    await click(panel.arrow(0));
    await click(panel.variable('LVI'));
    await click(panel.variable('PNI'), true);
    await click(panel.arrow(0));
    await drag(panel.variable('Group'), panel.target(1));
    await choose(panel.select(0), 'NEJM');
  },
});
