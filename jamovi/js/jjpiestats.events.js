const events = {

    // A preset used to override these options invisibly in the backend, so the
    // checkboxes disagreed with what ran (unticking "Statistical results" under a
    // preset changed nothing). Set the controls instead, as jjbarstats does;
    // "custom" leaves the user's own choices alone, and every value set here can
    // be changed afterwards.
    onChange_clinicalpreset: function(ui) {
        let preset = ui.clinicalpreset.value();
        if (preset === "custom")
            return;
        ui.resultssubtitle.setValue(true);
        if (preset === "diagnostic" || preset === "treatment")
            ui.proportiontest.setValue(true);
        if (preset === "treatment")
            ui.typestatistics.setValue("parametric");
        if (preset === "biomarker") {
            ui.typestatistics.setValue("parametric");
            ui.label.setValue("both");
        }
    }
};

module.exports = events;
