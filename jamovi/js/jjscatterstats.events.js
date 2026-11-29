// GUI preset shortcuts; the backend retains explicit preset support for R callers.
const PRESETS = {
    "biomarker_correlation": {
        "typestatistics": "nonparametric"
    },
    "treatment_response_analysis": {
        "typestatistics": "robust",
        "marginal": true
    },
    "publication_ready": {
        "originaltheme": true,
        "resultssubtitle": true
    }
};

// Editing a preset-owned control selects Custom before the backend can
// reapply its R preset defaults. Initial preset writes equal their specification.
const leavePresetForManualEdit = function(ui, name) {
    if (!ui.clinicalPreset || typeof ui.clinicalPreset.value !== "function")
        return;
    const key = ui.clinicalPreset.value();
    const spec = Object.prototype.hasOwnProperty.call(PRESETS, key) ? PRESETS[key] : null;
    const control = ui[name];
    if (spec && Object.prototype.hasOwnProperty.call(spec, name) && control &&
        typeof control.value === "function" && control.value() !== spec[name])
        ui.clinicalPreset.setValue("custom");
};

const events = {
    onChange_clinicalPreset: function(ui) {
        const key = ui.clinicalPreset.value();
        const spec = Object.prototype.hasOwnProperty.call(PRESETS, key) ? PRESETS[key] : null;
        if (!spec) return;
        for (const name of Object.keys(spec))
            if (ui[name] && typeof ui[name].setValue === "function")
                ui[name].setValue(spec[name]);
    }
};
for (const name of new Set(Object.values(PRESETS).flatMap(spec => Object.keys(spec))))
    events["onChange_" + name] = function(ui) { leavePresetForManualEdit(ui, name); };
module.exports = events;
