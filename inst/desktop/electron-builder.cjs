'use strict';
const path = require('node:path');

const staging = process.env.CAFA_DESKTOP_STAGING;
if (!staging) throw new Error('Build CAfA through scripts/build-desktop.ps1.');

module.exports = {
  appId: 'edu.trakya.cafa',
  productName: 'CAfA',
  copyright: 'Copyright © Abdullah Faruk KILIC',
  asar: true,
  npmRebuild: false,
  electronDist: path.join(__dirname, 'node_modules', 'electron', 'dist'),
  directories: {output: path.join(staging, 'dist')},
  files: ['main.js', 'loading.html', 'package.json'],
  extraResources: [
    {from: 'launch.R', to: 'launch.R'},
    {from: path.join(staging, 'runtime'), to: 'runtime'},
    {from: path.join(staging, 'library'), to: 'library'}
  ],
  win: {
    target: ['nsis'],
    icon: path.resolve(__dirname, '../www/cafa-logo-3d.png'),
    artifactName: 'CAfA-Setup-${version}.${ext}'
  },
  nsis: {
    oneClick: false,
    allowToChangeInstallationDirectory: false,
    perMachine: false,
    createDesktopShortcut: true,
    createStartMenuShortcut: true,
    shortcutName: 'CAfA',
    deleteAppDataOnUninstall: false
  }
};
