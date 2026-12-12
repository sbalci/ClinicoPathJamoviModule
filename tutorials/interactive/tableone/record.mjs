#!/usr/bin/env node
// Re-records the Table One tutorial after the module or jamovi changes.
//
//   node tutorials/interactive/tableone/record.mjs
//
// Writes project.json and tutorial.html next to this file. Needs jamovi with the
// ClinicoPathDescriptives module installed (analysis + example data).

import path from 'node:path';
import { fileURLToPath } from 'node:url';
import { recordTutorial } from '../../../tools/tutorial_recorder/scripted.mjs';

await recordTutorial({
  dir: path.dirname(fileURLToPath(import.meta.url)),
  title: 'Table One in jamovi',
  modules: ['ClinicoPathDescriptives'],
  // [the recorder's draft caption, published hint, published guidance]
  steps: [
    [/^Click "File"/, 'Open the jamovi menu',
      'This tutorial uses an example dataset that is installed together with the ClinicoPathDescriptives module. Start with the menu button (three lines) at the top left.'],
    [/^Click "Open"/, 'Click Open', ''],
    [/^Click "Data Library"/, 'Click Data Library',
      'The Data Library holds the example datasets that come with jamovi and with each installed module.'],
    [/^Click "ClinicoPathDescriptives/, 'Open the ClinicoPathDescriptives folder', ''],
    [/^Click "Table One"/, 'Open "Table One"',
      'An example dataset of 150 patients with clinical, pathological and laboratory variables.'],
    [/^Click "Exploration"/, 'Click Exploration',
      'The data opens on the left, with saved example analyses in the results panel on the right. Table One is in the Exploration menu of the Analyses tab.'],
    [/^Click "Table One/, 'Click Table One', 'It is listed under ClinicoPath Descriptives.'],
    [/^Click "Age"/, 'Click Age',
      'Table One describes the whole cohort, one row per characteristic. It does not compare groups; Cross Tables does that. Start by picking the characteristics from the list on the left.'],
    [/^Click "Grade"/, 'Hold Shift and click Grade',
      'Shift-click selects everything from the first click to this one: Age, Sex, TumorSize, TumorStage and Grade.'],
    [/^Click/, 'Click the arrow next to Variables', 'The five selected variables move into the Variables box.'],
    [/^Drag "LVI"/, 'Drag LVI',
      'A variable can also be dragged. Press on LVI (lymphovascular invasion) and keep the mouse button down.'],
    [/^Drop it on "Variables"/, 'Drop it on Variables',
      'The variable is inserted where you drop it. The rows of the table follow the order of this box.'],
    [/^Click "Median/, 'Tick Median (Q1, Q3) for continuous variables',
      'The table is ready in the results panel: mean (SD) for Age and TumorSize, count (%) for the categories. For skewed measurements the median and quartiles are the usual choice.'],
    [/^Choose "gtsummary/, 'Choose gtsummary in Table style',
      'Age and TumorSize now show the median with the first and third quartiles. Table style changes the layout of the table; gtsummary gives a formatted table and always reports the median (Q1, Q3).'],
    [/^Click "Output Options"/, 'Click Output Options',
      'The same cohort as a formatted table. Output Options holds extra outputs that are switched off by default.'],
    [/^Click "Copy-ready report sentence/, 'Tick Copy-ready report sentence',
      'This adds a sentence describing the table, to paste into a manuscript and edit.'],
    [/^Result/, 'The finished table',
      'Each characteristic is summarised for all 150 patients: median (Q1, Q3) for Age and TumorSize, count (%) for the categories. The report sentence is below the table.'],
  ],
  async drive({ click, drag, choose, showResult, openExample, openAnalysis }) {
    await openExample('ClinicoPathDescriptives', 'Table One');
    const panel = await openAnalysis('Exploration', 'Table One');
    await click(panel.variable('Age'));
    await click(panel.variable('Grade'), true);
    await click(panel.arrow(0));
    await drag(panel.variable('LVI'), panel.target(0));
    await showResult('Table One Output');
    await click(panel.checkbox('Median (Q1, Q3)'));
    await showResult('Table One Output');
    await choose(panel.select(0), 'gtsummary (Publication-ready descriptives)');
    await showResult(/^\s*Characteristic\s*$/); // the table's own header: gtsummary output has no heading
    await click(panel.section('Output Options'));
    await click(panel.checkbox('Copy-ready report sentence'));
    await showResult(/^\s*Characteristic\s*$/);
  },
});
