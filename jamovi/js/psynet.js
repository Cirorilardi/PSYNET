'use strict';

const bootstrapMigrations = new WeakSet();

const migrateBootstrapCount = function(ui) {
    if (!ui || !ui.nBoot || !ui.runBootstrap || bootstrapMigrations.has(ui))
        return;

    const raw = ui.nBoot.value();
    if (typeof raw !== 'string')
        return;

    bootstrapMigrations.add(ui);
    try {
        // jamovi groups option changes made by a single layout action into one edit.
        // Clear the old request before writing the typed count, including for valid text.
        if (ui.runBootstrap.value() === true)
            ui.runBootstrap.setValue(false);
        const count = /^[1-9][0-9]*$/.test(raw) ? Number(raw) : NaN;
        ui.nBoot.setValue(Number.isSafeInteger(count) && count <= 2147483647 ? count : 1000);
    }
    finally {
        bootstrapMigrations.delete(ui);
    }
};

const updateNodeColors = function(ui) {
    if (!ui || !ui.nodes || !ui.nodeColors)
        return;

    let rawNodes = ui.nodes.value();
    let nodes = Array.isArray(rawNodes) ? rawNodes : [];

    let rawCurrent = ui.nodeColors.value();
    let current = Array.isArray(rawCurrent) ? rawCurrent : [];

    let colorMap = Object.create(null);
    for (let i = 0; i < current.length; i++) {
        let entry = current[i];
        if (entry && typeof entry.var === 'string' && entry.var.length > 0) {
            colorMap[entry.var] = (typeof entry.color === 'string' && entry.color.length > 0)
                ? entry.color
                : 'theme';
        }
    }

    let updated = [];
    let changed = (current.length !== nodes.length);

    for (let i = 0; i < nodes.length; i++) {
        let varName = nodes[i];
        let color = Object.prototype.hasOwnProperty.call(colorMap, varName)
            ? colorMap[varName]
            : 'theme';

        updated.push({
            var: varName,
            color: color
        });

        if (!changed) {
            let prev = current[i];
            let prevColor = (prev && typeof prev.color === 'string' && prev.color.length > 0)
                ? prev.color
                : 'theme';
            if (!prev || prev.var !== varName || prevColor !== color)
                changed = true;
        }
    }

    if (changed)
        ui.nodeColors.setValue(updated);
};

const updatePreprocessingHelp = function(ui) {
    if (!ui || !ui.measurementLevel || !ui.missingMethod || !ui.useNpn || !ui.preprocessingHelp)
        return;

    const ordinal = ui.measurementLevel.value() === 'ordinal';
    const fiml = ui.missingMethod.value() === 'fiml';
    const npn = ui.useNpn.value() === true;
    let text = '';

    if (ordinal && fiml && npn)
        text = 'For ordinal variables, select complete cases and turn off NPN.';
    else if (ordinal && fiml)
        text = 'Select complete cases or Continuous.';
    else if (ordinal && npn)
        text = 'Turn off NPN or select Continuous.';
    else if (ordinal)
        text = 'FIML and NPN require continuous variables.';
    else if (fiml && npn)
        text = 'Turn off NPN or select complete cases.';
    else if (fiml)
        text = 'Select complete cases to change variable type or apply NPN.';
    else if (npn)
        text = 'Turn off NPN to change variable type or use two-stage FIML.';

    ui.preprocessingHelp.setValue(text);
};

const events = {
    loaded: function(ui) {
        migrateBootstrapCount(ui);
        updateNodeColors(ui);
        updatePreprocessingHelp(ui);
    },

    update: function(ui) {
        migrateBootstrapCount(ui);
        updateNodeColors(ui);
        updatePreprocessingHelp(ui);
    },

    onChange_nodes: function(ui) {
        updateNodeColors(ui);
    },

    onChange_preprocessing: function(ui) {
        updatePreprocessingHelp(ui);
    }
};

module.exports = events;
