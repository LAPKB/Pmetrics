use extendr_api::prelude::*;
use pmcore::prelude::simulator::Prediction;

//look at https://extendr.github.io/extendr/extendr_api/derive.IntoDataFrameRow.html

#[derive(Debug, IntoDataFrameRow)]
pub struct SimulationRow {
    id: String,
    time: f64,
    out: f64,
    outeq: String,
    state: f64,
    state_name: String,
    spp_index: usize,
    occasion: usize,
}

impl SimulationRow {
    pub fn new(
        id: &str,
        time: f64,
        out: f64,
        outeq: &str,
        state: f64,
        state_name: &str,
        spp_index: usize,
        occasion: usize,
    ) -> Self {
        Self {
            id: id.to_string(),
            time,
            out,
            outeq: outeq.to_string(),
            state,
            state_name: state_name.to_string(),
            spp_index,
            occasion,
        }
    }
}

impl SimulationRow {
    /// `state_names` holds the name of each slot of the state vector.
    fn from_prediction(
        prediction: &Prediction,
        id: &str,
        spp_index: usize,
        state_names: &[String],
    ) -> Vec<Self> {
        let mut rows = Vec::new();
        for (i, state) in prediction.state().iter().enumerate() {
            let name = state_names.get(i).cloned().unwrap_or_else(|| i.to_string());
            rows.push(Self::new(
                id,
                prediction.time(),
                prediction.prediction(),
                prediction.outeq().as_str(),
                *state,
                &name,
                spp_index,
                prediction.occasion(),
            ));
        }
        rows
    }

    pub fn from_predictions(
        predictions: Vec<Prediction>,
        id: &str,
        spp_index: usize,
        state_names: &[String],
    ) -> Vec<Self> {
        let mut rows = Vec::new();
        for prediction in predictions.iter() {
            rows.extend(Self::from_prediction(
                prediction,
                id,
                spp_index,
                state_names,
            ));
        }
        rows
    }
}
