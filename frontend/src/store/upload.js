/*
 * What the data upload page remembers: the experiment, the specimens and their problems.
 *
 * The upload is a draft kept by the backend. The page sends each form shortly after
 * the user types, and shows the problems ("findings") that the backend returns.
 * The browser keeps the id of the draft, so the user can come back later.
 */
import { describeError } from "@/utils/describeError";
import {
  fromApiAnswers,
  makeEmptyForm,
  toApiAnswers,
} from "@/utils/upload/formAnswers.js";
import Vue from "vue";

const DRAFT_ID_KEY = "ccfatigue.upload.draftId";
// Changes each time that a tab opens the upload.
const LAST_OPENING_KEY = "ccfatigue.upload.lastOpening";
// Time without typing before we save.
const SAVE_DELAY_MS = 300;

// For each form: the timer of the next save, the save in progress, and the answers that
// the backend already has. The page does not show them, so they are not in the state.
const savers = {};
const getSaver = (formRef) => (savers[formRef] = savers[formRef] ?? {});

let startInProgress = null;

const makeFormRecord = (form) => ({
  form,
  findings: [],
  // What the backend understood of the data file of a specimen.
  summary: { row_count: 0, columns: [] },
  // The message "this field is required" waits until the user has seen the field.
  touched: {},
  showAll: false,
});

// What the user chose for a column, as the backend expects it.
const toOverride = ({ status, concept_key, unit_symbol }) =>
  status === "ignored"
    ? { is_ignored: true }
    : { concept_key, unit: unit_symbol };

const toSpecimen = (specimen) => ({
  id: specimen.specimen_id,
  fileName: specimen.data_file?.original_filename ?? "",
  cellEdits: specimen.cell_edits,
});

// Tells if the user already started an upload in this browser.
export const hasDraft = () => localStorage.getItem(DRAFT_ID_KEY) !== null;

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
    isOpenElsewhere: false, // a more recent tab has the upload: this one stops saving
    specimens: [], // { id, fileName, cellEdits }, in the order of the page
    // The file of aggregated data, with the same content as a specimen. It has no form.
    aggregatedFile: null,
    selectedId: null, // the specimen that the page shows
    // The form of the experiment is forms.experiment, the others are forms[specimen id].
    forms: {},
    comparisonFindings: [], // the problems found by comparing the specimens
    formState: null, // the fields to show and to require
    fieldDimensions: {}, // the kind of unit of each field of the experiment
    saveCount: 0, // the number of saves in progress
    saveErrors: {}, // for each form that is not saved, the reason
    isChanging: false, // a change of the specimens or of a file is in progress
    receipt: null, // after the submission: { submission_id, has_results }
    actionError: "", // why the last change of the specimens or of a file failed
  }),

  getters: {
    isReady: (state) => state.formState !== null,

    isAggregated: (state) => state.formState?.is_aggregated ?? false,

    // Read in the last answer of the backend, like the columns of the file.
    isQuasiStatic: (state) =>
      state.formState?.visible_experiment_fields.includes(
        "qs_experiment_type"
      ) ?? false,

    // What the user sends in the second step: the specimens, or their common file.
    sentSpecimens: (state, getters) =>
      getters.isAggregated ? [state.aggregatedFile] : state.specimens,

    // The meanings that a column of a file can have.
    getMeanings: (state, getters) => (id) => {
      const { vocabulary } = state;
      if (id !== state.aggregatedFile.id) return vocabulary.measurement_columns;
      return getters.isQuasiStatic
        ? vocabulary.aggregated_quasi_static_columns
        : vocabulary.aggregated_fatigue_columns;
    },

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
        formRef === "experiment"
          ? state.vocabulary.experiment_fields
          : state.vocabulary.specimen_fields,
        getters.getUnitSymbols
      ),

    getFindings: (state) => (formRef) =>
      [
        ...state.forms[formRef].findings,
        ...state.comparisonFindings.filter(
          ({ location }) => location.specimen_id === formRef
        ),
      ],

    countFindings: (state, getters) => (formRef, severity) =>
      getters
        .getFindings(formRef)
        .filter((finding) => finding.severity === severity).length,

    // The choices of the user in one file that the other files with the same headers do
    // not have yet: { id, columnIndex, override }.
    getColumnsToCopy: (state, getters) => (sourceId) => {
      const getColumns = (id) => state.forms[id].summary.columns;
      const getHeaders = (id) =>
        JSON.stringify(getColumns(id).map((column) => column.raw_header));
      const chosen = getColumns(sourceId).filter(
        ({ source }) => source === "user"
      );
      return getters.sentSpecimens
        .filter(({ id }) => getHeaders(id) === getHeaders(sourceId))
        .flatMap(({ id }) =>
          chosen.map((column) => ({
            id,
            columnIndex: column.column_index,
            override: toOverride(column),
          }))
        )
        .filter(({ id, columnIndex, override }) => {
          const current = toOverride(getColumns(id)[columnIndex]);
          return JSON.stringify(current) !== JSON.stringify(override);
        });
    },

    saveError: (state) => Object.values(state.saveErrors)[0] ?? "",
  },

  mutations: {
    setVocabulary(state, vocabulary) {
      state.vocabulary = vocabulary;
    },

    setStartError(state, message) {
      state.startError = message;
    },

    setOpenElsewhere(state) {
      state.isOpenElsewhere = true;
    },

    openDraft(state, draft) {
      state.draftId = draft.draft_id;
      const form = fromApiAnswers(
        draft.experiment_values,
        state.vocabulary.experiment_fields
      );
      Vue.set(state.forms, "experiment", makeFormRecord(form));
    },

    // Takes the list of specimens of the draft. The forms already open do not change,
    // because they can have answers that are not saved yet.
    setSpecimens(state, draft) {
      const ids = draft.specimens.map(({ specimen_id: id }) => id);
      state.specimens
        .filter(({ id }) => !ids.includes(id))
        .forEach(({ id }) => {
          Vue.delete(state.forms, id);
          Vue.delete(state.saveErrors, id);
        });
      draft.specimens.forEach(({ specimen_id: id, field_values: answers }) => {
        if (state.forms[id]) return;
        const form = fromApiAnswers(answers, state.vocabulary.specimen_fields);
        Vue.set(state.forms, id, makeFormRecord(form));
      });
      state.specimens = draft.specimens.map(toSpecimen);
      state.aggregatedFile = toSpecimen(draft.aggregated_file);
      const { id: fileId } = state.aggregatedFile;
      if (!state.forms[fileId])
        Vue.set(state.forms, fileId, makeFormRecord(makeEmptyForm()));
      if (!ids.includes(state.selectedId)) state.selectedId = ids[0] ?? null;
    },

    selectSpecimen(state, id) {
      state.selectedId = id;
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
      Object.assign(state.forms[formRef], {
        form: makeEmptyForm(),
        touched: {},
        showAll: false,
      });
    },

    touch(state, { formRef, key }) {
      Vue.set(state.forms[formRef].touched, key, true);
    },

    showAllMessages(state, formRef) {
      state.forms[formRef].showAll = true;
    },

    startSave(state) {
      state.saveCount++;
    },

    endSave(state, { formRef, error }) {
      state.saveCount--;
      // If the specimen was deleted during the save, its error does not matter.
      if (error && state.forms[formRef])
        Vue.set(state.saveErrors, formRef, error);
      else Vue.delete(state.saveErrors, formRef);
    },

    setChanging(state, isChanging) {
      state.isChanging = isChanging;
    },

    setActionError(state, message) {
      state.actionError = message;
    },

    setReceipt(state, receipt) {
      state.receipt = receipt;
    },

    applyExperimentFeedback(state, feedback) {
      state.forms.experiment.findings = feedback.findings;
      state.formState = feedback.form_state;
      state.fieldDimensions = feedback.field_dimensions;
    },

    applySpecimenFeedback(state, { findings, summary }) {
      const record = state.forms[summary.specimen_id];
      if (record) Object.assign(record, { findings, summary });
    },

    applyComparison(state, { findings }) {
      state.comparisonFindings = findings;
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

    async loadDraft({ state, getters, commit, dispatch }) {
      const api = this._vm.$uploadApi;
      commit("setStartError", "");
      try {
        if (!state.vocabulary)
          commit("setVocabulary", await api.getVocabulary());
        if (!state.draftId) {
          await dispatch("takeUpload");
          let draft = await openDraft(api);
          // The page starts with one specimen to fill in.
          if (draft.specimens.length === 0)
            draft = await api.addSpecimen(draft.draft_id);
          commit("openDraft", draft);
          commit("setSpecimens", draft);
        }
      } catch (error) {
        commit("setStartError", describeError(error));
        return;
      }
      // The answer of the first save tells which fields to show.
      await dispatch("saveForm", "experiment");
      commit("setStartError", getters.saveError);
    },

    // The tabs of a browser share the upload, and each save sends a whole form. So two
    // tabs would erase the answers of each other: only the last one opened can save.
    takeUpload({ commit }) {
      localStorage.setItem(LAST_OPENING_KEY, `${Date.now()} ${Math.random()}`);
      // The browser sends this event only to the other tabs.
      window.addEventListener("storage", ({ key }) => {
        if (key === LAST_OPENING_KEY) commit("setOpenElsewhere");
      });
    },

    // --- The forms ---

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

    saveAllForms({ state, dispatch }) {
      const ids = state.specimens.map(({ id }) => id);
      return Promise.all(
        ["experiment", ...ids].map((formRef) => dispatch("saveForm", formRef))
      );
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

    async sendForm({ state, getters, commit, dispatch }, formRef) {
      const saver = getSaver(formRef);
      const getCurrent = () => JSON.stringify(getters.getAnswers(formRef));
      const isOpen = () => formRef in state.forms && !state.isOpenElsewhere;
      // During a save, the form can change, and the specimen can be deleted.
      while (isOpen() && saver.saved !== getCurrent()) {
        const sent = getCurrent();
        commit("startSave");
        try {
          const feedback = await dispatch("sendAnswers", {
            formRef,
            answers: JSON.parse(sent),
          });
          // This can change the units offered, and so the answers to send.
          if (isOpen() && sent === getCurrent())
            await dispatch("applyFeedback", { formRef, feedback });
          saver.saved = sent;
          commit("endSave", { formRef });
        } catch (error) {
          commit("endSave", { formRef, error: describeError(error) });
          return;
        }
      }
    },

    sendAnswers({ state }, { formRef, answers }) {
      const api = this._vm.$uploadApi;
      return formRef === "experiment"
        ? api.saveExperiment(state.draftId, answers)
        : api.saveSpecimen(state.draftId, formRef, answers);
    },

    async applyFeedback({ commit, dispatch }, { formRef, feedback }) {
      if (formRef === "experiment") {
        commit("applyExperimentFeedback", feedback);
        // The specimens depend on the experiment, so the backend checked them again.
        const { specimens, comparison } = feedback.specimens_feedback;
        specimens.forEach((item) => commit("applySpecimenFeedback", item));
        commit("applyComparison", comparison);
      } else {
        commit("applySpecimenFeedback", feedback);
        await dispatch("compareSpecimens");
      }
    },

    // --- The specimens and their files ---

    addSpecimen({ state, commit, dispatch }) {
      return dispatch("tryAction", async (api) => {
        const draft = await api.addSpecimen(state.draftId);
        const id = draft.specimens[draft.specimens.length - 1].specimen_id;
        commit("setSpecimens", draft);
        commit("selectSpecimen", id);
        await dispatch("checkSpecimen", id);
        await dispatch("compareSpecimens");
      });
    },

    moveSpecimen({ state, commit, dispatch }, { id, position }) {
      return dispatch("tryAction", async (api) => {
        const draft = await api.moveSpecimen(state.draftId, id, position);
        commit("setSpecimens", draft);
        // The messages contain the positions of the specimens.
        await dispatch("compareSpecimens");
      });
    },

    removeSpecimen({ state, commit, dispatch }, id) {
      return dispatch("tryAction", async (api) => {
        const draft = await api.removeSpecimen(state.draftId, id);
        commit("setSpecimens", draft);
        await dispatch("compareSpecimens");
      });
    },

    saveDataFile({ state, dispatch }, { id, file }) {
      return dispatch("changeData", {
        id,
        send: (api) => api.saveDataFile(state.draftId, id, file),
      });
    },

    // override: { concept_key, unit } or { is_ignored }. Empty: remove the correction.
    correctColumn({ state, dispatch }, { id, columnIndex, override }) {
      return dispatch("changeData", {
        id,
        send: (api) =>
          api.correctColumn(state.draftId, id, columnIndex, override),
      });
    },

    copyColumns({ state, getters, commit, dispatch }, sourceId) {
      return dispatch("tryAction", async (api) => {
        const copies = getters.getColumnsToCopy(sourceId);
        for (const { id, columnIndex, override } of copies)
          commit(
            "setSpecimens",
            await api.correctColumn(state.draftId, id, columnIndex, override)
          );
        for (const id of new Set(copies.map((copy) => copy.id)))
          await dispatch("checkSpecimen", id);
      });
    },

    correctCells({ state, dispatch }, { id, newValues }) {
      return dispatch("changeData", {
        id,
        send: (api) => api.correctCells(state.draftId, id, newValues),
      });
    },

    // Changes the file of a specimen or its corrections, then checks it again.
    changeData({ commit, dispatch }, { id, send }) {
      return dispatch("tryAction", async (api) => {
        commit("setSpecimens", await send(api));
        await dispatch("checkSpecimen", id);
      });
    },

    getRows({ state, dispatch }, { id, firstRow, lastRow }) {
      return dispatch("tryRead", (api) =>
        api.getRows(state.draftId, id, firstRow, lastRow)
      );
    },

    // Runs all the checks again, before the submission.
    checkDraft({ state, commit, dispatch }) {
      commit("setActionError", "");
      return dispatch("tryRead", (api) => api.checkDraft(state.draftId));
    },

    submitDraft({ state, commit, dispatch }) {
      return dispatch("tryAction", async (api) => {
        commit("setReceipt", await api.submitDraft(state.draftId));
        // The next upload starts from the beginning, with the start page.
        localStorage.removeItem(DRAFT_ID_KEY);
      });
    },

    // Asks something to the backend. Returns null and shows the reason if it fails.
    async tryRead({ commit }, read) {
      try {
        return await read(this._vm.$uploadApi);
      } catch (error) {
        commit("setActionError", describeError(error));
        return null;
      }
    },

    // Runs a change of the draft, and shows the reason if it fails.
    async tryAction({ commit }, action) {
      commit("setActionError", "");
      commit("setChanging", true);
      try {
        await action(this._vm.$uploadApi);
      } catch (error) {
        commit("setActionError", describeError(error));
      }
      commit("setChanging", false);
    },

    async checkSpecimen({ state, commit }, id) {
      const api = this._vm.$uploadApi;
      commit(
        "applySpecimenFeedback",
        await api.checkSpecimen(state.draftId, id)
      );
    },

    async compareSpecimens({ state, commit }) {
      const api = this._vm.$uploadApi;
      commit("applyComparison", await api.compareSpecimens(state.draftId));
    },
  },
};
