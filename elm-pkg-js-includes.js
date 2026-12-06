// Production build: loads the files in elm-pkg-js (lamdera live includes them on its own)

const sound = require("./elm-pkg-js/sound.js");

exports.init = async function init(app) {
  sound.init(app);
};
