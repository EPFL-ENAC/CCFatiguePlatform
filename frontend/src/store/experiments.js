export default {
  namespaced: true,
  state: {
    filteredExperiments: {
      filters: {}, // filters in UI
      experiments: [], // the experiments fetched from API
      pagination: {
        page: 1, // page number of current fetched experiments. Overwrirten by UI
        size: 0, // max number of fetched experiments returned per request. Overwrirten by UI
        total: 0, // number of experiments in DB matching the filters. Given by backend
      },
      loading: false, // used to let the user know that data is loading
    },
    allFractureMode: [],
    allMaterialTypeFiberMaterial: [],
    allMaterialTypeResin: [],
    allLaminatesAndAssembliesStackingSequence: [],
    oneExperiment: {
      experimentId: null, // id of experiment
      experiment: {}, // the experiment itself
      tests: [], // list of tests fetched from API for that experiment
      snPoints: null, // all the points of aggregated fatigue data. null: not loaded yet
      pagination: {
        page: 1, // page number of current fetched tests. Overwrirten by UI
        size: 0, // max number of fetched tests returned per request. Overwrirten by UI
        total: 0, // number of tests in DB matching the filters. Given by backend
      },
      loading: false, // used to let the user know that data is loading
      loadingTests: false,
    },
    units: {},
  },
  mutations: {
    nowWeLoadFilteredExperiments(state, payload) {
      state.filteredExperiments = {
        filters: payload.filters,
        experiments: [],
        pagination: {
          page: payload.pagination.page,
          size: payload.pagination.size,
          total: 0,
        },
        loading: true,
      };
    },
    nowWeLoadOneExperiment(state, payload) {
      state.oneExperiment = {
        experimentId: payload.experimentId,
        experiment: {},
        tests: [],
        snPoints: null,
        pagination: {
          page: payload.pagination.page,
          size: payload.pagination.size,
          total: 0,
        },
        loading: true,
        loadingTests: true,
      };
    },
    storeFilteredExperiments(state, data) {
      state.filteredExperiments = {
        ...state.filteredExperiments,
        experiments: data.items.map((exp) => ({
          ...exp,
          fracture_display:
            exp.fa_experiment_type === "fracture" ||
            exp.qs_experiment_type === "fracture"
              ? "Yes"
              : "No",
          type_display:
            exp.data_level === "aggregated"
              ? `${exp.experiment_type} (aggregated)`
              : exp.experiment_type,
        })),
        pagination: {
          page: data.page,
          size: data.size,
          total: data.total,
        },
        loading: false,
      };
    },
    emptyFilteredExperiments(state) {
      state.filteredExperiments = {
        ...state.filteredExperiments,
        experiments: [],
        pagination: {
          page: 1,
          size: state.filteredExperiments.pagination.size,
          total: 0,
        },
        loading: false,
      };
    },
    storeAllFractureMode(state, data) {
      state.allFractureMode = data;
    },
    storeAllMaterialTypeFiberMaterial(state, data) {
      state.allMaterialTypeFiberMaterial = data;
    },
    storeAllMaterialTypeResin(state, data) {
      state.allMaterialTypeResin = data;
    },
    storeAllLaminatesAndAssembliesStackingSequence(state, data) {
      state.allLaminatesAndAssembliesStackingSequence = data;
    },
    storeOneExperiment(state, data) {
      state.oneExperiment = {
        ...state.oneExperiment,
        experiment: data.items[0],
        loading: false,
      };
    },
    storeOneExperimentTests(state, data) {
      state.oneExperiment = {
        ...state.oneExperiment,
        tests: data.items,
        pagination: {
          page: data.page,
          size: data.size,
          total: data.total,
        },
        loadingTests: false,
      };
    },
    storeSnPoints(state, points) {
      state.oneExperiment = { ...state.oneExperiment, snPoints: points };
    },
    storeUnits(state, data) {
      state.units = data.reduce((acc, item) => {
        acc[item.subject] = item.unit;
        return acc;
      }, {});
    },
  },
  actions: {
    fetchUnits({ commit, state }) {
      if (Object.keys(state.units).length === 0) {
        this._vm.$defaultApi.getUnits().then(
          (data) => commit("storeUnits", data),
          // eslint-disable-next-line no-console
          (error) => console.error(error)
        );
      }
    },
    fetchOneExperimentWithTests({ commit, dispatch, state }, payload) {
      commit("nowWeLoadOneExperiment", payload);
      if (payload.submissionId) {
        dispatch("fetchSubmission", payload);
        return;
      }
      this._vm.$experimentsApi
        .getExperiments({ query: `id:${payload.experimentId}` })
        .then(
          (data) => {
            commit("storeOneExperiment", data);
            const [experiment] = data.items;
            // The other types have no S-N graph.
            if (
              experiment?.data_level === "aggregated" &&
              experiment.experiment_type === "FA"
            )
              dispatch("fetchSnPoints", payload.experimentId);
          },
          // eslint-disable-next-line no-console
          (error) => console.error(error)
        );
      this._vm.$testsApi
        .getTests(payload.experimentId, {
          page: state.oneExperiment.pagination.page,
          size: state.oneExperiment.pagination.size,
        })
        .then(
          (data) => commit("storeOneExperimentTests", data),
          // eslint-disable-next-line no-console
          (error) => console.error(error)
        );
    },
    fetchSnPoints({ commit }, experimentId) {
      this._vm.$experimentsApi.getSnPoints(experimentId).then(
        (points) => commit("storeSnPoints", points),
        // eslint-disable-next-line no-console
        (error) => console.error(error)
      );
    },
    // The same data for an admin, before the publication.
    fetchSubmission({ commit }, { submissionId, pagination: { page, size } }) {
      this._vm.$adminApi.getSubmission(submissionId).then(
        ({ experiment, tests }) => {
          commit("storeOneExperiment", { items: [experiment] });
          commit("storeOneExperimentTests", {
            items: tests.slice((page - 1) * size, page * size),
            page,
            size,
            total: tests.length,
          });
          commit("storeSnPoints", tests);
        },
        // eslint-disable-next-line no-console
        (error) => console.error(error)
      );
    },
    fetchFilteredExperiments({ commit, state }, payload) {
      commit("nowWeLoadFilteredExperiments", payload);

      const queryElements = [];

      // type (FA|QS)
      const types = [
        payload.filters.typeFA ? "FA" : null,
        payload.filters.typeQS ? "QS" : null,
      ]
        .filter((val) => val !== null)
        .join(",");
      if (types === "") {
        commit("emptyFilteredExperiments");
        return;
      }
      queryElements.push("experiment_type:" + types);

      // fracture (true|false)
      // fracture_mode (All modes|Mode I|Mode II|Mode III|Combined)
      if (payload.filters.withFracture && !payload.filters.withoutFracture) {
        queryElements.push("fracture:true");
        if (
          payload.filters.fractureMode !== null &&
          payload.filters.fractureMode !== "All fracture modes"
        ) {
          queryElements.push(
            `fracture_mode_fm:${payload.filters.fractureMode}`
          );
        }
      } else if (
        !payload.filters.withFracture &&
        payload.filters.withoutFracture
      ) {
        queryElements.push("fracture:false");
      } else if (
        !payload.filters.withFracture &&
        !payload.filters.withoutFracture
      ) {
        commit("emptyFilteredExperiments");
        return;
      }

      // material_type_fiber_material
      if (payload.filters.fiberMaterial !== null) {
        queryElements.push(
          `material_type_fiber_material:${payload.filters.fiberMaterial}`
        );
      }

      // material_type_resin
      if (payload.filters.resin !== null) {
        queryElements.push(`material_type_resin:${payload.filters.resin}`);
      }

      // laminates_and_assemblies_stacking_sequence
      if (payload.filters.stackingSequence !== null) {
        queryElements.push(
          `laminates_and_assemblies_stacking_sequence:${payload.filters.stackingSequence}`
        );
      }

      const opts = {
        page: state.filteredExperiments.pagination.page,
        size: state.filteredExperiments.pagination.size,
        query: queryElements.join(";"),
        textSearch: payload.filters.textSearch,
      };

      console.log("Applied filters:", opts.query);

      this._vm.$experimentsApi.getExperiments(opts).then(
        (data) => commit("storeFilteredExperiments", data),
        // eslint-disable-next-line no-console
        (error) => console.error(error)
      );
    },
    fetchAllFiltersValues({ commit }) {
      this._vm.$experimentsApi.getFieldDistinct("fracture_mode_fm").then(
        (data) => commit("storeAllFractureMode", data),
        // eslint-disable-next-line no-console
        (error) => console.error(error)
      );
      this._vm.$experimentsApi
        .getFieldDistinct("material_type_fiber_material")
        .then(
          (data) => commit("storeAllMaterialTypeFiberMaterial", data),
          // eslint-disable-next-line no-console
          (error) => console.error(error)
        );
      this._vm.$experimentsApi.getFieldDistinct("material_type_resin").then(
        (data) => commit("storeAllMaterialTypeResin", data),
        // eslint-disable-next-line no-console
        (error) => console.error(error)
      );
      this._vm.$experimentsApi
        .getFieldDistinct("laminates_and_assemblies_stacking_sequence")
        .then(
          (data) =>
            commit("storeAllLaminatesAndAssembliesStackingSequence", data),
          // eslint-disable-next-line no-console
          (error) => console.error(error)
        );
    },
  },
};
