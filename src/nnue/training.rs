use bullet::{
    LocalSettings, TrainingSchedule, TrainingSteps,
    game::{
        formats::{
            bulletformat::ChessBoard,
            sfbinpack::{
                chess::{r#move::MoveType, piecetype::PieceType},
                *,
            },
        },
        inputs::{self, SparseInputType},
        outputs::MaterialCount,
    },
    lr,
    nn::{
        Affine, InitSettings, ModelBuilder, Shape,
        optimiser::{self, AdamWParams},
    },
    trainer::{save::SavedFormat, settings::TestDataset},
    value::{ValueTrainerBuilder, loader},
    wdl,
};

use crate::nnue::nnue;

#[macro_export]
macro_rules! loader_filter {
    ($entry:expr, $move_type:ident, $piece_type:ident) => {
        $entry.ply >= 16
            && !$entry.pos.is_checked($entry.pos.side_to_move())
            && $entry.score.unsigned_abs() <= 10000
            && $entry.mv.mtype() == $move_type::Normal
            && $entry.pos.piece_at($entry.mv.to()).piece_type() == $piece_type::None
    };
}

pub fn train<const OB: usize>(
    name: &str,
    binpack_paths: &[&str],
    out_path: &str,
    valid_set_path: Option<&str>,
    hidden_size: usize,
    superbatches: usize,
    wdl: f32,
) {
    let initial_lr = 0.001;
    let final_lr = 0.001 * 0.3f32.powi(5);

    let schedule = TrainingSchedule {
        net_id: name.to_string(),
        eval_scale: nnue::QS as f32,
        steps: TrainingSteps {
            batch_size: 16_384,
            batches_per_superbatch: 6104,
            start_superbatch: 1,
            end_superbatch: superbatches,
        },
        wdl_scheduler: wdl::ConstantWDL { value: wdl },
        lr_scheduler: lr::CosineDecayLR {
            initial_lr,
            final_lr,
            final_superbatch: superbatches,
        },
        save_rate: 10,
    };

    let settings = LocalSettings {
        threads: 4,
        test_set: valid_set_path.map(|path| TestDataset { freq: 100, path }),
        output_directory: out_path,
        batch_queue_size: 64,
    };

    let data_loader = {
        let buffer_size_mb = 1024;
        let threads = 4;
        fn filter(entry: &TrainingDataEntry) -> bool {
            crate::loader_filter!(entry, MoveType, PieceType)
        }

        loader::SfBinpackLoader::new_concat_multiple(binpack_paths, buffer_size_mb, threads, filter)
    };

    println!(
        "NNUE Config: hs={}, qa={}, qb={}, qs={}, os={}",
        hidden_size,
        nnue::QA,
        nnue::QB,
        nnue::QS,
        OB
    );
    println!("Starting training with datasets: {:?}", binpack_paths);

    std::thread::sleep(std::time::Duration::from_secs(1));

    if nnue::NUM_INPUT_BUCKETS == 1 {
        run::<OB, _>(
            inputs::Chess768,
            hidden_size,
            &schedule,
            &settings,
            &data_loader,
        );
    } else {
        let inputs = inputs::ChessBucketsMirrored::new(nnue::KING_BUCKET_LAYOUT);
        run::<OB, _>(inputs, hidden_size, &schedule, &settings, &data_loader);
    }
}

fn input_layer(builder: &ModelBuilder, hidden_size: usize) -> Affine<'_> {
    let mut l0 = builder.new_affine("l0", 768 * nnue::NUM_INPUT_BUCKETS, hidden_size);

    if nnue::NUM_INPUT_BUCKETS > 1 {
        let l0f = builder.new_weights("l0f", Shape::new(hidden_size, 768), InitSettings::Zeroed);
        l0.weights = l0.weights + l0f.repeat(nnue::NUM_INPUT_BUCKETS);
    }

    l0
}

fn input_weights_format() -> SavedFormat {
    let l0w = SavedFormat::id("l0w");
    let l0w = if nnue::NUM_INPUT_BUCKETS > 1 {
        l0w.transform(|store, weights| {
            let factoriser = store
                .get("l0f")
                .values
                .f32()
                .repeat(nnue::NUM_INPUT_BUCKETS);
            weights
                .into_iter()
                .zip(factoriser)
                .map(|(w, f)| w + f)
                .collect()
        })
    } else {
        l0w
    };

    l0w.round().quantise::<i16>(nnue::QA)
}

fn run<const OB: usize, I: SparseInputType<RequiredDataType = ChessBoard>>(
    inputs: I,
    hidden_size: usize,
    schedule: &TrainingSchedule<lr::CosineDecayLR, wdl::ConstantWDL>,
    settings: &LocalSettings,
    data_loader: &loader::SfBinpackLoader<
        impl Fn(&TrainingDataEntry) -> bool + Clone + Send + Sync + 'static,
    >,
) {
    let factorised_clipping = AdamWParams {
        max_weight: 0.99,
        min_weight: -0.99,
        ..Default::default()
    };

    let mut trainer = ValueTrainerBuilder::default()
        .dual_perspective()
        .optimiser(optimiser::AdamW)
        .inputs(inputs)
        .output_buckets(MaterialCount::<OB>)
        .save_format(&[
            input_weights_format(),
            SavedFormat::id("l0b").round().quantise::<i16>(nnue::QA),
            SavedFormat::id("l1w")
                .round()
                .quantise::<i16>(nnue::QB)
                .transpose(),
            SavedFormat::id("l1b")
                .round()
                .quantise::<i16>(nnue::QA * nnue::QB),
        ])
        .loss_fn(|output, target| output.sigmoid().squared_error(target))
        .build(|builder, stm_inputs, ntm_inputs, output_buckets| {
            let l0 = input_layer(builder, hidden_size);
            // l0.init_with_effective_input_size(768);
            let l1 = builder.new_affine("l1", 2 * hidden_size, OB);

            let stm_hidden = l0.forward(stm_inputs).screlu();
            let ntm_hidden = l0.forward(ntm_inputs).screlu();
            let hidden_layer = stm_hidden.concat(ntm_hidden);
            l1.forward(hidden_layer).select(output_buckets)
        });

    if nnue::NUM_INPUT_BUCKETS > 1 {
        trainer
            .optimiser
            .set_params_for_weight("l0w", factorised_clipping);
        trainer
            .optimiser
            .set_params_for_weight("l0f", factorised_clipping);
    }

    trainer.run(schedule, settings, data_loader);
}
