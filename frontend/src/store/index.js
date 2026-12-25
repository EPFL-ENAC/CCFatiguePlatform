import Vue from "vue";
import Vuex from "vuex";

import experiments from "./experiments";
import intake from "./intake";

Vue.use(Vuex);

export default new Vuex.Store({
  modules: {
    experiments,
    intake,
  },
});
