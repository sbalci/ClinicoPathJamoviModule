const PRESETS = {
    "lab_values": {
        "typestatistics": "parametric",
        "centralityline": true,
        "centralitytype": "parametric",
        "showInterpretation": true,
        "confLevel": 0.95,
        "bfMessage": false,
        "changebinwidth": false,
        "binfill": "#87CEEB",
        "bincolor": "#4682B4",
        "binalpha": 0.7,
        "centralitylinecolor": "#1E90FF"
    },
    "biomarkers": {
        "typestatistics": "nonparametric",
        "centralityline": true,
        "centralitytype": "nonparametric",
        "showInterpretation": true,
        "confLevel": 0.95,
        "bfMessage": false,
        "changebinwidth": false,
        "binfill": "#98FB98",
        "bincolor": "#228B22",
        "binalpha": 0.75,
        "centralitylinecolor": "#32CD32"
    },
    "patient_chars": {
        "typestatistics": "parametric",
        "centralityline": true,
        "centralitytype": "parametric",
        "showInterpretation": false,
        "confLevel": 0.95,
        "bfMessage": false,
        "changebinwidth": false,
        "binfill": "#FFB6C1",
        "bincolor": "#DC143C",
        "binalpha": 0.6,
        "centralitylinecolor": "#FF69B4"
    },
    "pathology_scores": {
        "typestatistics": "nonparametric",
        "centralityline": true,
        "centralitytype": "nonparametric",
        "showInterpretation": true,
        "confLevel": 0.95,
        "bfMessage": false,
        "changebinwidth": true,
        "binwidth": 1.0,
        "binfill": "#DDA0DD",
        "bincolor": "#8B008B",
        "binalpha": 0.8,
        "centralitylinecolor": "#9932CC"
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

// library-audit 2026-09-16 jjstatsplot [LOW] DONE: camelCase option names (testValue, confLevel, bfMessage)
// are addressable directly via standard ui.<name> properties without bracket workarounds.
const events = {
    // Clinical preset system with intelligent parameter configuration for histograms
    // No preset switches on "Statistical results" or resets the test value: the
    // subtitle is a one-sample test against that value (0 by default), which for a
    // positive measurement is guaranteed significant and meaningless. Users turn it
    // on with a clinically meaningful test value; mirrors R/jjhistostats.b.R.
    onChange_clinicalPreset: function(ui) {
        const key = ui.clinicalPreset.value();
        const spec = Object.prototype.hasOwnProperty.call(PRESETS, key) ? PRESETS[key] : null;
        if (!spec) return;
        for (const name of Object.keys(spec))
            if (ui[name] && typeof ui[name].setValue === "function")
                ui[name].setValue(spec[name]);
    },

    // Statistical type change with automatic parameter adjustment
    onChange_typestatistics: function(ui) {
        leavePresetForManualEdit(ui, "typestatistics");
        let statType = ui.typestatistics.value();
        
        switch(statType) {
            case "parametric":
                ui.centralitytype.setValue("parametric");
                break;
            case "nonparametric":
                ui.centralitytype.setValue("nonparametric");
                ui.bfMessage.setValue(false);
                break;
            case "robust":
                ui.centralitytype.setValue("robust");
                ui.bfMessage.setValue(false);
                break;
            case "bayes":
                ui.centralitytype.setValue("bayes");
                ui.bfMessage.setValue(true);
                break;
        }
    },

    // Bin width validation with clinical recommendations
    onChange_binwidth: function(ui) {
        leavePresetForManualEdit(ui, "binwidth");
        // Only the clamp survives. The guidance strings this used to compute were written
        // to `binwidth_guidance`, a control that exists in neither .u.yaml nor .a.yaml, so
        // the setValue always threw into an empty catch and the user never saw any of it.
        if (ui.binwidth.value() <= 0)
            ui.binwidth.setValue(0.1);
    },

    // Digits validation for appropriate precision
    onChange_digits: function(ui) {
        let digits = ui.digits.value();
        
        if (digits < 0) {
            ui.digits.setValue(0);
        } else if (digits > 5) {
            ui.digits.setValue(5);
        }
        
    },

    // Plot dimensions validation
    onChange_plotwidth: function(ui) {
        let width = ui.plotwidth.value();
        
        if (width < 300) {
            ui.plotwidth.setValue(300);
        } else if (width > 1200) {
            ui.plotwidth.setValue(1200);
        }
    },

    onChange_plotheight: function(ui) {
        let height = ui.plotheight.value();
        
        if (height < 300) {
            ui.plotheight.setValue(300);
        } else if (height > 800) {
            ui.plotheight.setValue(800);
        }
    },

    // Centrality line color coordination with bin colors
    onChange_binfill: function(ui) {
        leavePresetForManualEdit(ui, "binfill");
        let fillColor = ui.binfill.value();
        
        // Auto-suggest complementary centrality line color. `events.`, not `this.`: jamovi
        // runs a handler with `this` bound to its View, which has no getComplementaryColor.
        let lineColor = events.getComplementaryColor(fillColor);
        if (lineColor) {
            ui.centralitylinecolor.setValue(lineColor);
        }
    },

    // Alpha validation for visibility
    onChange_binalpha: function(ui) {
        leavePresetForManualEdit(ui, "binalpha");
        let alpha = ui.binalpha.value();
        
        if (alpha < 0) {
            ui.binalpha.setValue(0);
        } else if (alpha > 1) {
            ui.binalpha.setValue(1);
        }
        
    },

    // Centrality line width validation
    onChange_centralitylinewidth: function(ui) {
        let width = ui.centralitylinewidth.value();
        
        if (width < 0.1) {
            ui.centralitylinewidth.setValue(0.1);
        } else if (width > 5) {
            ui.centralitylinewidth.setValue(5);
        }
    },

    getComplementaryColor: function(color) {
        // Simple color mapping for better visualization
        const colorMap = {
            "#87CEEB": "#1E90FF",  // Light blue -> Dodger blue
            "#98FB98": "#32CD32",  // Pale green -> Lime green
            "#FFB6C1": "#FF69B4",  // Light pink -> Hot pink
            "#DDA0DD": "#9932CC",  // Plum -> Dark orchid
            "skyblue": "#1E90FF",
            "lightgreen": "#32CD32",
            "lightpink": "#FF69B4",
            "plum": "#9932CC"
        };
        
        return colorMap[color] || null;
    }
};

for (const name of new Set(Object.values(PRESETS).flatMap(spec => Object.keys(spec)))) {
    const handler = "onChange_" + name;
    if (!Object.prototype.hasOwnProperty.call(events, handler))
        events[handler] = function(ui) { leavePresetForManualEdit(ui, name); };
}
module.exports = events;
