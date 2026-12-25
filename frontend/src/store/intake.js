/*
 * What the data upload page remembers.
 *
 * The upload is a draft kept by the backend. The page sends each form shortly after
 * the user types, and shows the problems ("findings") that the backend returns.
 * The browser keeps the id of the draft, so the user can come back later.
 */
import {
  fromApiAnswers,
  makeEmptyForm,
  toApiAnswers,
} from "@/utils/intake/formAnswers.js";
import Vue from "vue";

const DRAFT_ID_KEY = "ccfatigue.intake.draftId";
// Time without typing before we save.
const SAVE_DELAY_MS = 300;

// For each form: the timer of the next save, the save in progress, and the answers that
// the backend already has. The page does not show them, so they are not in the state.
const savers = {};
const getSaver = (formRef) => (savers[formRef] = savers[formRef] ?? {});

let startInProgress = null;

const makeFormRecord = (form = makeEmptyForm()) => ({
  form,
  findings: [],
  // The message "this field is required" waits until the user has seen the field.
  touched: {},
  showAll: false,
});

// The backend explains why it refuses a request.
function describeError(error) {
  const detail = error.body?.detail;
  if (typeof detail === "string") return detail;
  return "The server does not answer correctly. Please try again.";
}

// Returns the draft of the last visit, or a new one.
async function openDraft(api) {
  const draftId = localStorage.getItem(DRAFT_ID_KEY);
  if (draftId) {
    try {
      const draft = await api.getDraft(draftId);
      if (draft.status === "editing") return draft;
    } catch (error) {
      // 404: the draft was deleted. Another error must not make us abandon it.
      if (error.status !== 404) throw error;
    }
  }
  const draft = await api.createDraft();
  localStorage.setItem(DRAFT_ID_KEY, draft.draft_id);
  return draft;
}

export default {
  namespaced: true,

  state: () => ({
    vocabulary: null, // the fields, their choices and the units
    draftId: null,
    startError: "",
    forms: {}, // the experiment is in forms.experiment
    formState: null, // the fields to show and to require
    fieldDimensions: {}, // the kind of unit of each field of the experiment
    saveStatus: "", // "saving", "saved" or "error"
    saveError: "",
  }),

  getters: {
    isReady: (state) => state.formState !== null,

    // The units offered for a field. Empty: the field has no unit to show.
    getUnitSymbols: (state) => (field) => {
      const dimension = state.fieldDimensions[field.key] ?? field.dimension;
      const units = state.vocabulary.units_by_dimension[dimension] ?? [];
      const symbols = units.map((unit) => unit.symbol);
      return symbols.join() === "-" ? [] : symbols;
    },

    // What we send to the backend for one form.
    getAnswers: (state, getters) => (formRef) =>
      toApiAnswers(
        state.forms[formRef].form,
        state.vocabulary.experiment_fields,
        getters.getUnitSymbols
      ),
  },

  mutations: {
    setVocabulary(state, vocabulary) {
      state.vocabulary = vocabulary;
    },

    setStartError(state, message) {
      state.startError = message;
    },

    openDraft(state, draft) {
      state.draftId = draft.draft_id;
      const form = fromApiAnswers(
        draft.experiment_values,
        state.vocabulary.experiment_fields
      );
      Vue.set(state.forms, "experiment", makeFormRecord(form));
    },

    // changes: { values: { field: text } }, { units: { field: unit } } or { points }
    changeForm(state, { formRef, changes }) {
      const { form } = state.forms[formRef];
      state.forms[formRef].form = {
        values: { ...form.values, ...changes.values },
        units: { ...form.units, ...changes.units },
        points: changes.points ?? form.points,
      };
    },

    clearForm(state, formRef) {
      const { findings } = state.forms[formRef];
      state.forms[formRef] = { ...makeFormRecord(), findings };
    },

    touch(state, { formRef, key }) {
      Vue.set(state.forms[formRef].touched, key, true);
    },

    showAllMessages(state, formRef) {
      state.forms[formRef].showAll = true;
    },

    setSaveStatus(state, { status, error = "" }) {
      state.saveStatus = status;
      state.saveError = error;
    },

    applyExperimentFeedback(state, feedback) {
      state.forms.experiment.findings = feedback.findings;
      state.formState = feedback.form_state;
      state.fieldDimensions = feedback.field_dimensions;
    },
  },

  actions: {
    // Prepares the page. Does nothing if the user only comes back from another page.
    start({ getters, dispatch }) {
      if (getters.isReady) return Promise.resolve();
      if (!startInProgress) {
        startInProgress = dispatch("loadDraft").finally(() => {
          startInProgress = null;
        });
      }
      return startInProgress;
    },

    async loadDraft({ state, commit, dispatch }) {
      const api = this._vm.$intakeApi;
      commit("setStartError", "");
      try {
        if (!state.vocabulary)
          commit("setVocabulary", await api.getVocabulary());
        if (!state.draftId) commit("openDraft", await openDraft(api));
      } catch (error) {
        commit("setStartError", describeError(error));
        return;
      }
      // The answer of the first save tells which fields to show.
      await dispatch("saveForm", "experiment");
      commit("setStartError", state.saveError);
    },

    // A choice is saved at once. For a text, we wait until the user stops typing.
    changeForm({ commit, dispatch }, { formRef, changes, immediate = false }) {
      commit("changeForm", { formRef, changes });
      if (immediate) return dispatch("saveForm", formRef);
      const saver = getSaver(formRef);
      clearTimeout(saver.timer);
      saver.timer = setTimeout(
        () => dispatch("saveForm", formRef),
        SAVE_DELAY_MS
      );
      return Promise.resolve();
    },

    clearForm({ commit, dispatch }, formRef) {
      commit("clearForm", formRef);
      return dispatch("saveForm", formRef);
    },

    leaveField({ commit, dispatch }, { formRef, key }) {
      commit("touch", { formRef, key });
      return dispatch("saveForm", formRef);
    },

    // Saves a form if it changed. At the end, the page shows the problems of the latest
    // answers, unless the save failed: then the next call tries again.
    saveForm({ dispatch }, formRef) {
      const saver = getSaver(formRef);
      clearTimeout(saver.timer);
      if (!saver.inProgress) {
        saver.inProgress = dispatch("sendForm", formRef).finally(() => {
          saver.inProgress = null;
        });
      }
      return saver.inProgress;
    },

    async sendForm({ state, getters, commit }, formRef) {
      const saver = getSaver(formRef);
      const getCurrent = () => JSON.stringify(getters.getAnswers(formRef));
      // The form can change during a save, so we compare again after each one.
      while (saver.saved !== getCurrent()) {
        const sent = getCurrent();
        commit("setSaveStatus", { status: "saving" });
        try {
          const feedback = await this._vm.$intakeApi.saveExperiment(
            state.draftId,
            JSON.parse(sent)
          );
          saver.saved = sent;
          // This can change the units offered, and so the answers to send.
          if (sent === getCurrent())
            commit("applyExperimentFeedback", feedback);
          commit("setSaveStatus", { status: "saved" });
        } catch (error) {
          commit("setSaveStatus", {
            status: "error",
            error: describeError(error),
          });
          return;
        }
      }
    },
  },
};
