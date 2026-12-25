use std::arch::x86_64::*;
use std::cell::{SyncUnsafeCell, UnsafeCell};
use std::mem::MaybeUninit;

use crate::{
    chess_v2::*,
    engine::{
        chess_v2,
        search::{
            EngineForm, SearchStrategy,
            eval::*,
            moves::*,
            repetition::RepetitionTable,
            see,
            timeman::{IterationReport, TimeManager},
            transposition::*,
            tunables::*,
        },
        tables::{self},
    },
    nnue::nnue::{self, UpdatableNnue},
    util,
};

pub const EVAL_NNUE: bool = true;
const EVAL_CACHE: bool = false;

const CHECK_EXT_DEPTH_MULT: u16 = 2;

pub const FLAG_NMP_MATE_CLAMP: bool = false;
pub const FLAG_TT_50MV_GUARD: bool = false;

// const FLAG_LMR_CUTNODE: bool = false;
// const LMR_CUTNODE_R: i16 = 2;

const LMP_MAX_DEPTH: u8 = 8;

macro_rules! net_path {
    () => {
        "../../../nnue/v2-55M-1536-wdl45-kb8v1.bin"
    };
}

macro_rules! net_size {
    () => {
        1536
    };
}
pub const NET_OSIZE: usize = 8;
pub const NET_PATH: &str = net_path!();
pub const NET_HIDDEN: usize = net_size!();

pub type Net = nnue::Network<{ net_size!() }, NET_OSIZE>;

const NET_RAW_LEN: usize = include_bytes!(net_path!()).len();
pub static NET_RAW_DATA: nnue::AlignedBytes<NET_RAW_LEN> =
    nnue::AlignedBytes(*include_bytes!(net_path!()));

const _: () = assert!(
    size_of::<Net>() == NET_RAW_LEN,
    concat!("NNUE file size does not match HS/OB: ", net_path!())
);
const _: () = assert!(align_of::<Net>() <= align_of::<nnue::AlignedBytes<NET_RAW_LEN>>());

// Safety: NET_RAW_DATA is Net-sized and Net-aligned. Nets i16 arrays accept any bytes.
pub static NETWORK: &Net = unsafe { &*(&raw const NET_RAW_DATA).cast::<Net>() };

const QS_MOVE_STACK_SIZE: usize = 128;
const MOVE_STACK_SIZE: usize = PV_DEPTH * 2 + QS_MOVE_STACK_SIZE;

const CORR_MAX_ERROR: Eval = 1024;

const CORR_SUM_SCALE: Eval = 1024;

pub const PV_DEPTH: usize = 64;

pub const HISTORY_MAX: i16 = SCORE_INF;
pub const HISTORY_MIN: i16 = -SCORE_INF;

pub const CAP_HIST_BITS: u32 = 14;
pub const CAP_HIST_MAX: i32 = 1 << CAP_HIST_BITS;

const SEE_CAPTURE_PRUNE_MAX_DEPTH: u8 = 5;
const SEE_QUIET_PRUNE_MAX_DEPTH: u8 = 8;

#[derive(Debug)]
pub struct PvTable {
    pub moves: [[u16; PV_DEPTH]; PV_DEPTH],
    pub lengths: [u8; PV_DEPTH],
}

impl PvTable {
    pub fn new() -> Self {
        PvTable {
            moves: [[0; PV_DEPTH]; PV_DEPTH],
            lengths: [0; PV_DEPTH],
        }
    }
}

#[repr(C)]
pub struct CorrectionHistory {
    pub pawn: [[Eval; u16::MAX as usize + 1]; 2],
    pub non_pawn: [[[Eval; u16::MAX as usize + 1]; 2]; 2],
}

#[derive(Clone, Copy)]
pub struct DepthStat {
    pub depth: u8,
    pub nodes: u64,
    pub cycles: u64,
    pub score: i32,
    pub bestmove: u16,
}

#[repr(align(64))]
pub struct Search<'a, const F: EngineForm> {
    chess: ChessGame,
    tables: &'a tables::Tables,
    nnue: Box<nnue::LazyNnue<{ net_size!() }, NET_OSIZE>>,

    ply: u8,
    null_cursor: usize,
    is_stopping: bool,
    info_print_enabled: bool,

    pv_table: Box<PvTable>,
    pv: [u16; PV_DEPTH],
    pv_length: u8,

    tt: &'a SyncUnsafeCell<TranspositionTable>,
    rt: RepetitionTable,
    et: EvalTable,
    history_moves: Box<[[i16; 64]; 16]>,
    cut_moves: [[u16; 2]; PV_DEPTH],

    score: Eval,
    node_count: u64,
    depth: u8,

    eval_stack: [Eval; PV_DEPTH],
    lmr_table: [[u8; 64]; 64],
    move_stack: [(u8, u8); PV_DEPTH],
    excluded_move: u16,
    cont_history: Box<[[[i16; 768]; 768]; 2]>,
    cap_history: Box<CaptureHistory>,

    movegen_stack: Box<[UnsafeCell<MoveBuffer>; MOVE_STACK_SIZE]>,

    corr_hist: Box<CorrectionHistory>,
    // pub corr_stats: Vec<CorrStats>,
    depth_stats: Vec<DepthStat>,

    tm: &'a SyncUnsafeCell<TimeManager>,
    root_best_nodes: u64,

    search_depth: u8,
}

impl<'a, const F: EngineForm> SearchStrategy<'a> for Search<'a, F> {
    fn search(&mut self, depth: Option<u8>) -> u16 {
        assert!(
            self.rt.top() != Some(self.chess.zobrist_key()),
            "repetition table already contains the root position"
        );

        let search_start = std::time::Instant::now();
        let mut node_count = 0;

        let max_depth = PV_DEPTH as u8 - 1;
        let target_depth = depth.unwrap_or(max_depth).min(max_depth);

        let stats_t0 = if F != EngineForm::Strategy {
            unsafe { std::arch::x86_64::_rdtsc() }
        } else {
            0
        };

        let (only_move, first_move) = self.check_root_moves();

        if F == EngineForm::Strategy
            && let Some(mv) = only_move
        {
            let static_eval = self.evaluate();

            self.pv_table.lengths[0] = 1;
            self.pv_table.moves[0][0] = mv;

            self.apply_pv(0, static_eval);
            self.print_info(search_start, 0, static_eval);

            return mv;
        } else {
            self.print_info(search_start, 0, 0);
        }

        'outer: for depth in 1..=target_depth {
            let mut margin = param!(ASP_WINDOW);

            self.search_depth = depth;

            // alpha is clamped to -Eval::MAX: i16::MIN would wrap when go() negates it
            let (mut alpha, mut beta) = if depth >= 4 {
                (
                    self.score
                        .saturating_sub(param!(ASP_WINDOW))
                        .max(-Eval::MAX),
                    self.score.saturating_add(param!(ASP_WINDOW)),
                )
            } else {
                (-Eval::MAX, Eval::MAX)
            };

            loop {
                self.ply = 0;
                self.null_cursor = 0;

                // println!(
                //     "Going depth {} with alpha = {}, beta = {}",
                //     depth, alpha, beta
                // );
                // println!(
                //     "PV={}",
                //     self.pv[0..self.pv_length]
                //         .iter()
                //         .map(|mv| util::move_string_dbg(*mv))
                //         .collect::<Vec<_>>()
                //         .join(", ")
                // );

                self.root_best_nodes = 0;
                let nodes_before = self.node_count;

                let score = self.go(alpha, beta, depth);

                if self.is_stopping {
                    break 'outer;
                }

                if score <= alpha {
                    alpha = score.saturating_sub(margin).max(-Eval::MAX);
                    margin += margin / 3;
                    continue;
                }

                if score >= beta {
                    beta = score.saturating_add(margin);
                    margin += margin / 3;
                    continue;
                }

                node_count = self.node_count;
                self.apply_pv(depth, score);

                self.print_info(search_start, depth, score);

                if F != EngineForm::Strategy {
                    let cycles = unsafe { std::arch::x86_64::_rdtsc() } - stats_t0;
                    self.depth_stats.push(DepthStat {
                        depth,
                        nodes: self.node_count,
                        cycles,
                        score: score as i32,
                        bestmove: self.pv[0],
                    });
                }

                let report = IterationReport {
                    depth,
                    score,
                    best_move: self.pv[0],
                    best_move_nodes: self.root_best_nodes,
                    iter_nodes: self.node_count - nodes_before,
                };

                if self.tm_mut().should_stop(&report) {
                    break 'outer;
                }

                if self.tm_mut().soft_nodes_reached(self.node_count) {
                    break 'outer;
                }

                break;
            }
        }

        self.node_count = node_count;

        if self.pv[0] == 0
            && let Some(mv) = first_move
        {
            self.pv[0] = mv;
        }

        self.pv[0]
    }

    fn num_nodes_searched(&self) -> u64 {
        self.node_count
    }

    fn search_score(&self) -> i32 {
        self.score as i32
    }
}

impl<'a, const F: EngineForm> Search<'a, F> {
    pub fn new(
        tables: &'a tables::Tables,
        tt: &'a SyncUnsafeCell<TranspositionTable>,
        tm: &'a SyncUnsafeCell<TimeManager>,
        rt: RepetitionTable,
    ) -> Search<'a, F> {
        NETWORK.assert_output_weights_fit();
        let nnue = nnue::LazyNnue::heap_alloc();

        let mut s = Search {
            nnue,
            chess: chess_v2::ChessGame::new(),
            tables,
            node_count: 0,
            ply: 0,
            null_cursor: 0,
            is_stopping: false,
            info_print_enabled: false,
            score: -SCORE_INF,
            pv_table: unsafe {
                let mut pv_table = Box::new_uninit();
                pv_table.write(PvTable::new());
                pv_table.assume_init()
            },
            depth: 0,
            pv: [0; PV_DEPTH],
            pv_length: 0,
            history_moves: Box::new([[0; 64]; 16]),
            cut_moves: [[0; 2]; PV_DEPTH],
            move_stack: [(0, 0); PV_DEPTH],
            excluded_move: 0,
            cont_history: unsafe {
                let layout = std::alloc::Layout::new::<[[[i16; 768]; 768]; 2]>();
                let ptr = std::alloc::alloc_zeroed(layout) as *mut [[[i16; 768]; 768]; 2];
                Box::from_raw(ptr)
            },
            cap_history: Box::new(CaptureHistory::new()),
            eval_stack: [0; PV_DEPTH],
            lmr_table: Self::build_lmr_table(),
            et: EvalTable::new(1024),
            rt,
            tt,
            tm,
            corr_hist: unsafe {
                let layout = std::alloc::Layout::new::<CorrectionHistory>();
                let ptr = std::alloc::alloc_zeroed(layout) as *mut CorrectionHistory;
                Box::from_raw(ptr)
            },
            movegen_stack: unsafe {
                let layout = std::alloc::Layout::new::<[UnsafeCell<MoveBuffer>; MOVE_STACK_SIZE]>();
                let ptr = std::alloc::alloc_zeroed(layout)
                    as *mut [UnsafeCell<MoveBuffer>; MOVE_STACK_SIZE];
                Box::from_raw(ptr)
            },
            depth_stats: Vec::new(),
            root_best_nodes: 0,
            search_depth: 0,
        };

        s.nnue.load(&s.chess, NETWORK);

        s
    }

    fn build_lmr_table() -> [[u8; 64]; 64] {
        let base = param!(LMR_BASE) as f64 / 100.0;
        let div = param!(LMR_DIV) as f64 / 100.0;

        let mut table = [[0u8; 64]; 64];
        for d in 1..64 {
            for m in 1..64 {
                table[d][m] = (base + (d as f64).ln() * (m as f64).ln() / div) as u8;
            }
        }
        table
    }

    #[cfg(feature = "spsa")]
    pub fn on_tunables_changed(&mut self) {
        self.lmr_table = Self::build_lmr_table();
    }

    /// A soft reset. Clears all counters but does not zero the transposition
    /// or repetition tables, or change the board position.
    #[inline(always)]
    pub fn new_search(&mut self) {
        self.pv_length = 0;
        self.is_stopping = false;
        self.node_count = 0;
        self.root_best_nodes = 0;
        self.score = -SCORE_INF;
        self.ply = 0;
        self.depth = 0;

        for i in 0..PV_DEPTH {
            self.pv_table.lengths[i] = 0;
            for j in 0..PV_DEPTH {
                self.pv_table.moves[i][j] = 0;
            }
            self.pv[i] = 0;
        }

        self.cut_moves = [[0; 2]; PV_DEPTH];
        self.eval_stack = [0; PV_DEPTH];
        self.move_stack = [(0, 0); PV_DEPTH];
        self.excluded_move = 0;

        for entry in self.cont_history.iter_mut() {
            for p in entry.iter_mut() {
                p.fill(0);
            }
        }
        for piece in 0..16 {
            for square in 0..64 {
                self.history_moves[piece][square] = 0;
            }
        }

        self.cap_history.clear();

        self.tt_mut().new_search();

        if F != EngineForm::Strategy {
            self.depth_stats.clear();
        }
    }

    /// Resets the board & nnue state without clearing the transposition or repetition tables.
    #[inline(always)]
    pub fn load_from_fen(&mut self, fen: &str, tables: &tables::Tables) -> Result<usize, String> {
        let fen_length = self.chess.load_fen(fen, tables)?;
        self.nnue.load(&self.chess, NETWORK);
        Ok(fen_length)
    }

    /// Resets the board & nnue state without clearing the transposition or repetition tables.
    #[inline(always)]
    pub fn load_from_board(&mut self, board: &ChessGame) {
        self.chess = *board;
        self.nnue.load(&self.chess, NETWORK);
    }

    /// A hard reset. Clears transposition and repetition tables and
    /// resets all heuristics.
    pub fn new_game(&mut self) {
        self.rt.clear();
        self.tt_mut().clear();
        self.et.clear();

        for i in 0..2 {
            for j in 0..=u16::MAX as usize {
                self.corr_hist.pawn[i][j] = 0;
                self.corr_hist.non_pawn[0][i][j] = 0;
                self.corr_hist.non_pawn[1][i][j] = 0;
            }
        }
    }

    fn print_info(&self, search_start: std::time::Instant, depth: u8, score: Eval) {
        if !self.info_print_enabled {
            return;
        }

        let pv_moves = self.get_pv();

        let ms = search_start.elapsed().as_millis() as u64;
        let nps = self.node_count * 1000 / ms.max(1);
        let pv = pv_moves
            .iter()
            .map(|mv| util::move_string(*mv))
            .collect::<Vec<_>>()
            .join(" ");

        // info depth {} score cp {}
        println!(
            "info depth {} {} nodes {} nps {} time {} pv {}",
            depth,
            util::format_uci_score(score as i32),
            self.node_count,
            nps,
            ms,
            pv,
        );
    }

    // pub fn resize_eval_table(&mut self, new_size_mb: usize) {
    //     self.et = EvalTable::new(new_size_mb);
    // }

    #[inline(always)]
    pub fn get_board_mut(&mut self) -> &mut ChessGame {
        &mut self.chess
    }
    pub fn get_pv(&self) -> Vec<u16> {
        let mut pv: Vec<u16> = self.pv[0..self.pv_length as usize].to_vec();
        self.extend_pv_from_tt(&mut pv);
        pv
    }
    #[inline(always)]
    pub fn get_depth(&self) -> u8 {
        self.depth
    }
    #[inline(always)]
    pub fn depth_stats(&self) -> &[DepthStat] {
        &self.depth_stats
    }
    #[inline(always)]
    pub fn was_node_aborted(&self) -> bool {
        self.is_stopping
    }
    #[inline(always)]
    fn null_halfmoves(&self) -> usize {
        debug_assert!(self.rt.cursor >= self.null_cursor);
        self.rt.cursor - self.null_cursor
    }

    #[inline(always)]
    pub fn get_rt(&self) -> &RepetitionTable {
        &self.rt
    }
    #[inline(always)]
    pub fn get_rt_mut(&mut self) -> &mut RepetitionTable {
        &mut self.rt
    }
    // #[inline(always)]
    // pub fn get_et(&self) -> &EvalTable {
    //     &self.et
    // }
    #[inline(always)]
    pub fn get_nnue_mut(&mut self) -> &mut impl nnue::UpdatableNnue {
        self.nnue.as_mut()
    }
    #[inline(always)]
    pub fn tt_mut(&self) -> &mut TranspositionTable {
        unsafe { &mut *self.tt.get() }
    }
    #[inline(always)]
    pub fn tm_mut(&self) -> &mut TimeManager {
        unsafe { &mut *self.tm.get() }
    }
    pub fn set_rt(&mut self, rt: RepetitionTable) {
        self.rt = rt;
    }
    pub fn set_print_info(&mut self, on: bool) {
        self.info_print_enabled = on;
    }

    fn go(&mut self, alpha: Eval, beta: Eval, depth: u8) -> Eval {
        let ply = self.ply as usize & (PV_DEPTH - 1);

        self.node_count += 1;
        self.pv_table.lengths[ply] = 0;

        if self.check_abort() {
            self.is_stopping = true;
            return 0;
        }

        let mut tt_move_index = 0xFFu8;
        let mut bound_type = BoundType::UpperBound;
        let mut alpha = alpha;
        let mut beta = beta;
        let mut depth = depth;

        let prune_node = ply > 0;
        let non_pv_node = alpha == beta - 1;

        if ply > 0 {
            let null_bound = self.null_halfmoves();

            let repeated = self.rt.is_repeated_search::<2>(
                self.chess.zobrist_key(),
                self.chess.half_moves() as usize,
                null_bound,
            );

            if self.chess.half_moves() >= 100 || repeated {
                return 0;
            }

            if alpha < 0
                && self.rt.check_upcoming_cycle(
                    &self.chess,
                    self.tables,
                    self.ply as i32,
                    null_bound,
                )
            {
                alpha = 0;
                if alpha >= beta {
                    return 0;
                }
            }

            let mating_ceiling = SCORE_INF - self.ply as Eval - 1;
            if alpha >= mating_ceiling {
                return mating_ceiling;
            }

            beta = beta.min(mating_ceiling);
        }

        let can_extend = (self.ply as u16) < CHECK_EXT_DEPTH_MULT * self.search_depth as u16;

        let in_check = self.chess.in_check(self.tables, self.chess.b_move());
        depth += (in_check && can_extend) as u8;

        let excluded_move = std::mem::take(&mut self.excluded_move);

        let tt_probe = if excluded_move == 0 {
            self.tt_mut()
                .probe(self.chess.zobrist_key(), depth, alpha, beta)
        } else {
            // During singular verification, skip TT cutoffs to avoid infinite recursion
            None
        };

        let mut tt_score = 0;
        let mut tt_depth = 0u8;
        let mut tt_bound = BoundType::UpperBound;
        let mut tt_eval = None;

        if let Some(ref probe) = tt_probe {
            if prune_node && (!FLAG_TT_50MV_GUARD || self.chess.half_moves() < 90) {
                if let Some(score) = probe.score {
                    return Self::score_from_tt(score, self.ply);
                }
            }

            // A depth-0 entry at a position that is not in check was written by
            // quiescence against the CAPTURE_ONLY move list
            tt_move_index = if probe.tt_depth == 0 && !in_check {
                0xFF
            } else {
                probe.mv_index
            };
            tt_score = Self::score_from_tt(probe.tt_score, self.ply);
            tt_depth = probe.tt_depth;
            tt_bound = probe.bound_type;
            tt_eval = probe.tt_eval;
        }

        // IIR
        let flag_enable_iir = match F {
            EngineForm::TacticalA => true,
            EngineForm::TacticalB => true,
            _ => true,
        };
        depth -= if flag_enable_iir {
            (depth >= 4 && tt_move_index == 0xFF && prune_node) as u8
        } else {
            0
        };

        let depth = depth;

        // Cut 2 plys before max PV depth since the previous call
        // can't copy over PV moves beyond this point
        if self.ply >= PV_DEPTH as u8 - 2 || depth == 0 {
            return self.quiescence(alpha, beta);
        }

        let static_eval = tt_eval.unwrap_or_else(|| self.evaluate());
        let corrected_eval = self.eval_with_correction(static_eval);
        self.eval_stack[ply] = corrected_eval;

        let improving = if !in_check {
            ply >= 2 && corrected_eval > self.eval_stack[ply - 2]
        } else {
            false
        };

        if !in_check && prune_node {
            let flag_enable_rfp = match F {
                EngineForm::TacticalA => false,
                EngineForm::TacticalB => true,
                _ => true,
            };
            let flag_enable_nmp = match F {
                EngineForm::TacticalA => true,
                EngineForm::TacticalB => true,
                _ => true,
            };

            if flag_enable_rfp
                && non_pv_node
                && !is_mate(alpha)
                && !is_mate(beta)
                && depth < param!(RFP_MAX_DEPTH)
            {
                let eval_margin = param!(RFP_MARGIN) * depth as Eval / (1 + improving as Eval);

                if corrected_eval - eval_margin >= beta {
                    return corrected_eval - eval_margin;
                }
            }

            if flag_enable_nmp
                && depth >= param!(NMP_MIN_DEPTH)
                && corrected_eval >= beta
                && self.chess.has_non_pawn_mat(self.chess.b_move() as usize)
            {
                let ep_square = self.chess.make_null_move(self.tables);

                let nmp_r_enabled = match F {
                    EngineForm::TacticalA => false,
                    EngineForm::TacticalB => false,
                    _ => true,
                };

                let new_depth = if nmp_r_enabled {
                    let r_eval =
                        ((corrected_eval as i32 - beta as i32) / param!(NMP_EVAL_R_DIV) as i32)
                            .clamp(0, param!(NMP_EVAL_R_MAX) as i32) as u8;
                    let r = param!(NMP_BASE_R) + depth / param!(NMP_DEPTH_DIV) + r_eval;
                    depth.saturating_sub(r)
                } else {
                    let r = 2 + depth / 3;
                    depth - r
                };

                self.ply += 1;
                let saved_null_cursor = self.null_cursor;

                self.null_cursor = self.rt.cursor;
                let score = -self.go(-beta, -beta + 1, new_depth);
                self.null_cursor = saved_null_cursor;

                self.ply -= 1;

                self.chess.rollback_null_move(ep_square, self.tables);

                if self.is_stopping {
                    return 0;
                }

                if score >= beta {
                    if !FLAG_NMP_MATE_CLAMP || !is_mate(score) {
                        return score;
                    }
                }
            }
        }

        self.rt.push_hash(self.chess.zobrist_key());

        let cont_idx_ply1 = if ply >= 1 {
            let (p, d) = self.move_stack[ply - 1];
            debug_assert!(p < 12);

            let index = p as usize * 64 + d as usize;
            unsafe {
                debug_assert!(index < 768);
                std::hint::assert_unchecked(index < 768);
            }
            Some(index)
        } else {
            None
        };

        let cont_idx_ply2 = if ply >= 2 {
            let (p, d) = self.move_stack[ply - 2];
            debug_assert!(p < 12);

            let index = p as usize * 64 + d as usize;
            unsafe {
                debug_assert!(index < 768);
                std::hint::assert_unchecked(index < 768);
            }
            Some(index)
        } else {
            None
        };

        let move_buffer_index = self.get_move_buffer_index::<false>(excluded_move);
        debug_assert!(move_buffer_index < MOVE_STACK_SIZE);

        let move_buffer =
            unsafe { &mut *self.movegen_stack.get_unchecked(move_buffer_index).get() };

        let mut moves = PhasedMovegen::<false>::new(
            self.cut_moves[ply],
            tt_move_index,
            &self.chess,
            move_buffer,
            in_check,
            0,
        );

        let flag_enable_se = match F {
            EngineForm::TacticalA => false,
            EngineForm::TacticalB => true,
            _ => true,
        };

        let singular_move = if flag_enable_se
            && prune_node
            && depth >= 8
            && tt_move_index != 0xFF
            && tt_depth >= depth.saturating_sub(3)
            && tt_bound != BoundType::UpperBound
            && !is_mate(tt_score)
        {
            moves.tt_move()
        } else {
            0
        };

        let mut best_score = -SCORE_INF;
        let mut best_move = 0;
        let mut num_legal_moves = 0;

        let board_copy = self.chess.clone();

        let mut tried_quiet_moves = MaybeUninit::<[u16; 218]>::uninit();
        let mut tried_quiet_count = 0;
        let mut tried_cap_moves = MaybeUninit::<[u16; 128]>::uninit();
        let mut tried_cap_count = 0;

        let lmp_threshold = if non_pv_node && !in_check && depth <= LMP_MAX_DEPTH {
            let d = depth as usize;
            if improving { 4 + d * d } else { 2 + d * d / 2 }
        } else {
            usize::MAX
        };

        while let Some((mv, phase)) = moves.next(
            &self.chess,
            self.tables,
            &ContHistRef {
                ply1: cont_idx_ply1.map(|idx| &self.cont_history[0][idx]),
                ply2: cont_idx_ply2.map(|idx| &self.cont_history[1][idx]),
            },
            &self.history_moves,
            &self.cap_history,
            move_buffer,
        ) {
            if mv == excluded_move {
                continue;
            }

            let mut extension: u8 = 0;
            if mv == singular_move {
                let saved_excluded = excluded_move;
                let saved_cut_moves = self.cut_moves[ply];

                debug_assert!(saved_excluded == 0);

                self.excluded_move = mv;

                self.rt.pop_position();
                let singular_beta = tt_score - param!(SE_BETA_MARGIN) * depth as Eval / 16;
                let s_score = self.go(singular_beta - 1, singular_beta, depth / 2);

                self.excluded_move = saved_excluded;
                self.cut_moves[ply] = saved_cut_moves;

                if self.is_stopping {
                    return 0;
                }

                if s_score < singular_beta {
                    extension = 1
                        + (non_pv_node
                            && s_score < singular_beta - param!(SE_DOUBLE_MARGIN)
                            && can_extend) as u8;
                } else if singular_beta >= beta {
                    // Multi-cut: even without the TT move, score >= beta
                    return singular_beta;
                }

                self.rt.push_hash(self.chess.zobrist_key());
            }

            if num_legal_moves > lmp_threshold
                && phase == MovegenPhase::MoveQuiet
                && (mv & (MV_FLAG_CAP | MV_FLAG_PROMOTION)) == 0
            {
                debug_assert!(phase == MovegenPhase::MoveQuiet);

                // Jump to remaining promotions
                moves.set_phase(MovegenPhase::MoveQuietPromoOnly);
                continue;
            }

            let src_piece = board_copy.spt()[(mv & 0x3F) as usize] as usize;
            let dst_sq = ((mv >> 6) & 0x3F) as usize;
            debug_assert!(src_piece < 16);
            debug_assert!(src_piece != 0);
            unsafe {
                std::hint::assert_unchecked(src_piece < 16);
                std::hint::assert_unchecked(src_piece != 0);
            };

            let flag_enable_see_prune = match F {
                EngineForm::TacticalA => false,
                EngineForm::TacticalB => true,
                _ => true,
            };

            if flag_enable_see_prune
                && num_legal_moves > 0
                && !in_check
                && depth <= SEE_QUIET_PRUNE_MAX_DEPTH.max(SEE_CAPTURE_PRUNE_MAX_DEPTH)
            {
                // Safety: num_legal_moves > 0 -> at least one move past MoveTt has
                // been searched. MoveCapGen populates see_info before emitting any
                // caps when not in check.
                debug_assert!(move_buffer.see_info.is_some());
                let see_info = unsafe { move_buffer.see_info.as_ref().unwrap_unchecked() };

                let is_capture = (mv & MV_FLAG_CAP) != 0;

                // Capture SEE pruning: depth-scaled linear threshold. Good captures skip it: they
                // passed the move picker's SEE split, where capture history and the captured pieces
                // value can vouch for a capture that loses material.
                if is_capture && depth <= SEE_CAPTURE_PRUNE_MAX_DEPTH {
                    if phase == MovegenPhase::MoveBadCap {
                        let threshold = -(param!(SEE_CAPTURE_MARGIN) * depth as Eval);
                        if !see::see_threshold(
                            &WEIGHT_TABLE_ABS,
                            self.tables,
                            &board_copy,
                            mv,
                            threshold,
                            see_info.black_board,
                            see_info.white_board,
                            see_info.pieces_board,
                            Some(&see_info.pins),
                        ) {
                            continue;
                        }
                    }
                }

                // Quiet SEE pruning: quadratic threshold with history adjustment.
                // Quadratic scaling prunes less at shallow depths (safer) and more
                // at deep depths (bigger savings). History shifts the threshold:
                // bad history -> threshold closer to 0 -> more pruning.
                if !is_capture && depth <= SEE_QUIET_PRUNE_MAX_DEPTH {
                    let history = self.history_moves[src_piece][dst_sq];

                    let threshold = -(param!(SEE_QUIET_MARGIN) * depth as Eval * depth as Eval)
                        - (history as Eval / param!(SEE_HISTORY_DIVISOR));

                    if !see::see_threshold(
                        &WEIGHT_TABLE_ABS,
                        self.tables,
                        &board_copy,
                        mv,
                        threshold.min(0),
                        see_info.black_board,
                        see_info.white_board,
                        see_info.pieces_board,
                        Some(&see_info.pins),
                    ) {
                        continue;
                    }
                }
            }

            let nnue_update = unsafe {
                // Safety: mv is generated by gen_moves_avx512, so it is guaranteed to be valid
                self.chess.make_move_nnue(mv, self.tables)
            };

            let nnue_update = match nnue_update {
                Some(nnue_update) => {
                    if self.chess.in_check(self.tables, !self.chess.b_move()) {
                        self.chess = board_copy;
                        continue;
                    }
                    nnue_update
                }
                None => continue,
            };

            self.nnue.make_move(nnue_update, &self.chess);

            self.move_stack[ply] = (
                util::compress_piece_index_nonzero(src_piece as usize) as u8,
                dst_sq as u8,
            );

            let is_non_capture_or_promotion = mv & (MV_FLAG_CAP | MV_FLAG_PROMOTION) == 0;

            let flag_enable_lmr = match F {
                EngineForm::TacticalA => false,
                EngineForm::TacticalB => true,
                _ => true,
            };

            let late_move_reduction = flag_enable_lmr
                && num_legal_moves > param!(LMR_MIN_MOVES)
                && depth >= param!(LMR_MIN_DEPTH)
                && !in_check
                && is_non_capture_or_promotion;

            let root_nodes_before = self.node_count;

            self.ply += 1;

            let is_non_capture = (mv & MV_FLAG_CAP) == 0;

            if is_non_capture {
                unsafe {
                    debug_assert!(tried_quiet_count < 218); // Max 218 quiets in a legal position
                    (tried_quiet_moves.as_mut_ptr() as *mut u16)
                        .add(tried_quiet_count)
                        .write(mv);
                    tried_quiet_count += 1;
                }
            } else {
                unsafe {
                    debug_assert!(tried_cap_count < 128);
                    (tried_cap_moves.as_mut_ptr() as *mut u16)
                        .add(tried_cap_count)
                        .write(mv);
                    tried_cap_count += 1;
                }
            }

            let new_depth = depth - 1 + extension;

            let score = if num_legal_moves == 0 {
                -self.go(-beta, -alpha, new_depth)
            } else if late_move_reduction {
                let r = {
                    let base_r =
                        self.lmr_table[depth.min(63) as usize][(num_legal_moves).min(63)] as i16;

                    let history = self.history_moves[src_piece][dst_sq] as i32;

                    let cont_bonus = {
                        let src_piece_comp = util::compress_piece_index_nonzero(src_piece);

                        let c1 = cont_idx_ply1.map_or(0i32, |idx| {
                            self.cont_history[0][idx][src_piece_comp * 64 + dst_sq] as i32
                        });
                        let c2 = cont_idx_ply2.map_or(0i32, |idx| {
                            self.cont_history[1][idx][src_piece_comp * 64 + dst_sq] as i32
                        });
                        (c1 + c2) / 2
                    };

                    let combined = history + cont_bonus;
                    let hist_adj = (combined / param!(LMR_HIST_DIV))
                        .clamp(-param!(LMR_HIST_MAX), param!(LMR_HIST_MAX))
                        as i16;

                    let mut r = base_r - hist_adj;

                    r -= improving as i16;
                    r += non_pv_node as i16;

                    // if FLAG_LMR_CUTNODE && cut_node {
                    //     r += LMR_CUTNODE_R;
                    // }

                    r.max(1).min(new_depth as i16) as u8
                };

                let proof_score = -self.go(-alpha - 1, -alpha, new_depth - r);
                if proof_score > alpha {
                    // The move might be good, search it again with full depth
                    let proof_score = -self.go(-alpha - 1, -alpha, new_depth);

                    if proof_score > alpha && proof_score < beta {
                        -self.go(-beta, -alpha, new_depth)
                    } else {
                        proof_score
                    }
                } else {
                    proof_score
                }
            } else {
                // Null search with fallback to full search
                let proof_score = -self.go(-alpha - 1, -alpha, new_depth);

                if proof_score > alpha && proof_score < beta {
                    -self.go(-beta, -alpha, new_depth)
                } else {
                    proof_score
                }
            };

            num_legal_moves += 1;

            self.ply -= 1;

            self.chess = board_copy;
            self.nnue.rollback_move();

            if self.is_stopping {
                self.rt.pop_position();
                return 0;
            }

            if score > best_score {
                best_score = score;
                best_move = mv;

                if self.ply == 0 {
                    self.root_best_nodes = self.node_count - root_nodes_before;
                }
            }

            if score <= alpha {
                continue;
            }

            bound_type = BoundType::Exact;
            alpha = score;

            unsafe {
                // Safety: ply+1 is guaranteed to be within PV_DEPTH from search_done check above
                debug_assert!(ply < PV_DEPTH - 1);
                std::hint::assert_unchecked(ply < PV_DEPTH - 1);
            }

            // Update PV
            let child_pv_length = self.pv_table.lengths[ply + 1];

            self.pv_table.moves[ply][0] = mv;
            self.pv_table.lengths[ply] = child_pv_length + 1;

            let [root_pv_moves, child_pv_moves] = unsafe {
                self.pv_table
                    .moves
                    .get_disjoint_unchecked_mut([ply, ply + 1])
            };

            unsafe {
                // Safety: child_pv_length is guaranteed to be set due to a call to go()
                // it is either zero or a valid length within PV_DEPTH
                debug_assert!(child_pv_length as usize + 1 < PV_DEPTH);
                root_pv_moves
                    .get_unchecked_mut(1..child_pv_length as usize + 1)
                    .copy_from_slice(&child_pv_moves.get_unchecked(0..child_pv_length as usize));
            }

            if score >= beta {
                if is_non_capture && excluded_move == 0 {
                    // @todo - Check removing original history heuristic in favor of continuation history
                    self.update_history_heuristic(src_piece, dst_sq, depth as i16 * depth as i16);

                    if mv != self.cut_moves[ply][0] {
                        self.cut_moves[ply][1] = self.cut_moves[ply][0];
                        self.cut_moves[ply][0] = mv;
                    }

                    self.update_cont_history(ply, src_piece, dst_sq, depth as i16 * depth as i16);

                    for j in 0..tried_quiet_count - (is_non_capture as usize) {
                        let prev_mv =
                            unsafe { (tried_quiet_moves.as_ptr() as *const u16).add(j).read() };

                        debug_assert!(prev_mv != 0);
                        debug_assert!(prev_mv != mv);
                        debug_assert!(prev_mv & MV_FLAG_CAP == 0);

                        let src_piece = self.chess.spt()[(prev_mv & 0x3F) as usize] as usize;
                        let dst_square = ((prev_mv >> 6) & 0x3F) as usize;

                        unsafe {
                            // Safety:
                            // - src_piece is guaranteed to be a valid piece index from the board state
                            // - dst_square is guaranteed to be within 0..64 from move generation
                            debug_assert!(src_piece < 16 && dst_square < 64);
                            std::hint::assert_unchecked(src_piece < 16);
                            std::hint::assert_unchecked(dst_square < 64);
                        }

                        debug_assert!(PieceIndex::from(src_piece) != PieceIndex::WhiteNullPiece);
                        debug_assert!(PieceIndex::from(src_piece) != PieceIndex::BlackNullPiece);

                        self.update_history_heuristic(
                            src_piece,
                            dst_square,
                            -(depth as i16 * depth as i16),
                        );

                        self.update_cont_history(
                            ply,
                            src_piece,
                            dst_square,
                            -(depth as i16 * depth as i16),
                        );
                    }
                }

                if excluded_move == 0 {
                    debug_assert!(is_non_capture || tried_cap_count > 0);
                    let failed_count = tried_cap_count - !is_non_capture as usize;
                    let tried_caps_ptr = tried_cap_moves.as_ptr() as *const u16;

                    // Safety: the first tried_cap_count entries are written, and a capture
                    // cutoff move is the last of them
                    let failed_caps =
                        unsafe { std::slice::from_raw_parts(tried_caps_ptr, failed_count) };
                    debug_assert!(
                        is_non_capture || unsafe { tried_caps_ptr.add(failed_count).read() } == mv
                    );

                    self.update_cap_history(mv, !is_non_capture, failed_caps, depth);
                }

                if excluded_move == 0 && !in_check && best_move & MV_FLAG_CAP == 0 {
                    if score >= static_eval {
                        self.update_correction_heuristics(score, static_eval, depth as Eval);
                    }
                }

                if excluded_move == 0 {
                    let store_score = Self::score_to_tt(score, self.ply);
                    self.tt_mut().store::<false, _>(
                        self.chess.zobrist_key(),
                        store_score,
                        static_eval,
                        depth,
                        || moves.find_move_index_avx512(best_move, move_buffer),
                        BoundType::LowerBound,
                    );
                }
                self.rt.pop_position();
                return score;
            }
        }
        self.rt.pop_position();

        if excluded_move == 0 && !in_check && best_move & MV_FLAG_CAP == 0 {
            let update_score = match bound_type {
                BoundType::UpperBound if best_move == 0 => Some(0),
                BoundType::UpperBound if best_score <= static_eval => Some(best_score),
                BoundType::Exact => Some(best_score),
                _ => None,
            };

            if let Some(score) = update_score {
                self.update_correction_heuristics(score, static_eval, depth as Eval);
            }
        }

        if num_legal_moves == 0 {
            if in_check {
                return -SCORE_INF + self.ply as Eval;
            }

            // Stalemate
            return 0;
        }

        if excluded_move == 0 {
            let store_score = Self::score_to_tt(best_score, self.ply);
            self.tt_mut().store::<false, _>(
                self.chess.zobrist_key(),
                store_score,
                static_eval,
                depth,
                || moves.find_move_index_avx512(best_move, move_buffer),
                bound_type,
            );
        }

        best_score
    }

    fn quiescence(&mut self, alpha: Eval, beta: Eval) -> Eval {
        self.node_count += 1;

        if self.check_abort() {
            self.is_stopping = true;
            return 0;
        }

        let mut alpha = alpha;

        let alpha_orig = alpha;

        let mut tt_move_index = 0xFF;
        let mut tt_depth = 0;
        let mut tt_eval = None;

        if let Some(probe) = self
            .tt_mut()
            .probe(self.chess.zobrist_key(), 0, alpha, beta)
        {
            if (!FLAG_TT_50MV_GUARD || self.chess.half_moves() < 90)
                && let Some(score) = probe.score
            {
                return Self::score_from_tt(score, self.ply);
            }

            tt_depth = probe.tt_depth;
            tt_move_index = probe.mv_index;
            tt_eval = probe.tt_eval;
        }

        let in_check = self.chess.in_check(self.tables, self.chess.b_move());

        if !in_check && tt_depth != 0 {
            tt_move_index = 0xFF;
        }

        let (store_eval, corr_eval) = if !in_check {
            let raw_eval = tt_eval.unwrap_or_else(|| self.evaluate());
            let corr_eval = self.eval_with_correction(raw_eval);

            // If the current board position is bad enough to cause a
            // cutoff higher up, save the time and return it immediately
            if corr_eval >= beta {
                self.tt_mut().store::<true, _>(
                    self.chess.zobrist_key(),
                    Self::score_to_tt(corr_eval, self.ply),
                    raw_eval,
                    0,
                    || tt_move_index,
                    BoundType::LowerBound,
                );

                return corr_eval;
            }

            // If it is better than alpha, update alpha bound to it to cause more cuts, assuming
            // that making any move in this position will either be the same or better for the
            // playing side
            if corr_eval > alpha {
                alpha = corr_eval;
            }

            (raw_eval, corr_eval)
        } else {
            (tt_eval.unwrap_or(TT_EVAL_NONE), -SCORE_INF)
        };

        let flag_enable_qs_see_prune = match F {
            EngineForm::TacticalA => true,
            EngineForm::TacticalB => true,
            _ => true,
        };

        let mut best_score: Eval = corr_eval;
        let mut best_move: u16 = 0;
        let mut num_legal_moves = 0;

        let board_copy = self.chess.clone();

        let move_buffer_index = self.get_move_buffer_index::<true>(0);

        if std::hint::unlikely(move_buffer_index >= MOVE_STACK_SIZE) {
            debug_assert!(false, "Move buffer index exceeded MOVE_STACK_SIZE");
            return alpha;
        }

        let move_buffer =
            unsafe { &mut *self.movegen_stack.get_unchecked(move_buffer_index).get() };

        let mut moves = PhasedMovegen::<true>::new(
            [0; 2],
            tt_move_index,
            &self.chess,
            move_buffer,
            in_check,
            param!(SEE_QS_THRESHOLD),
        );

        while let Some((mv, phase)) = moves.next(
            &self.chess,
            self.tables,
            &ContHistRef {
                ply1: None,
                ply2: None,
            },
            &self.history_moves,
            &self.cap_history,
            move_buffer,
        ) {
            if flag_enable_qs_see_prune && !in_check && phase == MovegenPhase::MoveBadCap {
                // No more good captures
                break;
            }

            let nnue_update = unsafe {
                // Safety: mv is generated by gen_moves_avx512, so it is guaranteed to be valid
                self.chess.make_move_nnue(mv, self.tables)
            };

            let nnue_update = match nnue_update {
                Some(nnue_update) => {
                    if self.chess.in_check(self.tables, !self.chess.b_move()) {
                        self.chess = board_copy;
                        continue;
                    }
                    nnue_update
                }
                None => continue,
            };

            num_legal_moves += 1;

            self.nnue.make_move(nnue_update, &self.chess);

            self.ply += 1;

            let score = -self.quiescence(-beta, -alpha);

            self.ply -= 1;

            self.chess = board_copy;
            self.nnue.rollback_move();

            if self.is_stopping {
                return 0;
            }

            if score > best_score {
                best_score = score;
                best_move = mv;

                if score >= beta {
                    self.tt_mut().store::<true, _>(
                        self.chess.zobrist_key(),
                        Self::score_to_tt(score, self.ply),
                        store_eval,
                        0,
                        || moves.find_move_index_avx512(best_move, move_buffer),
                        BoundType::LowerBound,
                    );

                    return score;
                }

                if score > alpha {
                    alpha = score;
                }
            }
        }

        if num_legal_moves == 0 && in_check {
            best_score = -SCORE_INF + self.ply as Eval
        }

        // QS could store BoundType::Exact if best_score < beta && best_score > alpha_orig
        let bound_type = if best_score >= beta {
            BoundType::LowerBound
        } else {
            BoundType::UpperBound
        };

        self.tt_mut().store::<true, _>(
            self.chess.zobrist_key(),
            Self::score_to_tt(best_score, self.ply),
            store_eval,
            0,
            || {
                if best_move == 0 {
                    tt_move_index
                } else {
                    moves.find_move_index_avx512(best_move, move_buffer)
                }
            },
            bound_type,
        );

        best_score
    }

    #[inline(always)]
    fn get_move_buffer_index<const QS: bool>(&self, excluded_move: u16) -> usize {
        // Safety: ply*2+excluded guarantee that recursive calls will index into different slots
        // which guarantees aliasing rules are not violated.

        let index = if QS {
            PV_DEPTH * 2 + self.ply as usize
        } else {
            self.ply as usize * 2 + (excluded_move != 0) as usize
        };

        index
    }

    #[inline(always)]
    pub fn apply_pv(&mut self, depth: u8, score: Eval) {
        self.pv_length = self.pv_table.lengths[0];
        let len = self.pv_length as usize;
        self.pv[0..len].copy_from_slice(&self.pv_table.moves[0][0..len]);
        self.depth = depth;
        self.score = score;
    }

    #[inline(always)]
    fn update_correction_history(entry: &mut Eval, score: Eval, static_eval: Eval, depth: i32) {
        let mut current_value = *entry as i32;

        let diff = (score as i32) - (static_eval as i32);

        let diff_scaled = (diff * (param!(CORR_GRAIN) as i32))
            .max((-CORR_MAX_ERROR) as i32)
            .min(CORR_MAX_ERROR as i32);

        let weight_scale = param!(CORR_WEIGHT_SCALE) as i32;
        let depth_weight = (depth * depth + 2 * depth + 1).min(weight_scale);

        current_value = (current_value * (weight_scale - depth_weight)
            + diff_scaled * depth_weight)
            / weight_scale;

        current_value = current_value
            .max((-CORR_MAX_ERROR) as i32)
            .min(CORR_MAX_ERROR as i32);

        *entry = current_value as Eval;
    }

    fn update_correction_heuristics(&mut self, score: Eval, static_eval: Eval, depth: i16) {
        let depth = depth as i32;
        let stm = self.chess.b_move() as usize;
        let ntm = 1 - stm;

        let pawn_key = self.chess.pawn_key() as usize;
        Self::update_correction_history(
            &mut self.corr_hist.pawn[stm][pawn_key],
            score,
            static_eval,
            depth,
        );

        let nonpawn_key_stm = self.chess.non_pawn_key(stm) as usize;
        let nonpawn_key_ntm = self.chess.non_pawn_key(ntm) as usize;
        Self::update_correction_history(
            &mut self.corr_hist.non_pawn[stm][stm][nonpawn_key_stm],
            score,
            static_eval,
            depth,
        );
        Self::update_correction_history(
            &mut self.corr_hist.non_pawn[ntm][stm][nonpawn_key_ntm],
            score,
            static_eval,
            depth,
        );
    }

    #[inline(always)]
    pub fn eval_with_correction(&mut self, base_eval: Eval) -> Eval {
        let stm = self.chess.b_move() as usize;
        let ntm = 1 - stm;

        let mut acc: i32 = 0;

        let pawn_key = self.chess.pawn_key() as usize;
        acc += self.corr_hist.pawn[stm][pawn_key] as i32 * param!(CORR_W_PAWN) as i32;

        let nonpawn_key_stm = self.chess.non_pawn_key(stm) as usize;
        let nonpawn_key_ntm = self.chess.non_pawn_key(ntm) as usize;
        acc += self.corr_hist.non_pawn[stm][stm][nonpawn_key_stm] as i32
            * param!(CORR_W_NP_STM) as i32;
        acc += self.corr_hist.non_pawn[ntm][stm][nonpawn_key_ntm] as i32
            * param!(CORR_W_NP_NTM) as i32;

        let correction = acc / CORR_SUM_SCALE as i32;

        ((base_eval as i32) + correction)
            .max((-SCORE_INF + PV_DEPTH as Eval) as i32)
            .min((SCORE_INF - PV_DEPTH as Eval) as i32) as Eval
    }

    #[inline(always)]
    pub fn calc_board_phase(&self) -> f32 {
        const MATERIAL_QUEEN: u16 = 700;
        const MATERIAL_ROOK: u16 = 350;
        const MATERIAL_BISHOP: u16 = 210;
        const MATERIAL_KNIGHT: u16 = 210;
        const MATERIAL_PAWN: u16 = 70;
        const MATERIAL_TABLE: [u16; 16] = [
            0, // NullPieceWhite
            0, // King has no material value
            MATERIAL_QUEEN as u16,
            MATERIAL_ROOK as u16,
            MATERIAL_BISHOP as u16,
            MATERIAL_KNIGHT as u16,
            MATERIAL_PAWN as u16,
            0, // Pad
            0, // NullPieceBlack
            0, // King has no material value
            MATERIAL_QUEEN as u16,
            MATERIAL_ROOK as u16,
            MATERIAL_BISHOP as u16,
            MATERIAL_KNIGHT as u16,
            MATERIAL_PAWN as u16,
            0, // Pad
        ];

        let bitboards = self.chess.bitboards();

        let material: u16 = bitboards
            .iter()
            .enumerate()
            .map(|(i, &bb)| bb.count_ones() as u16 * MATERIAL_TABLE[i])
            .sum();

        const MAT_MAX: u16 = 5320; // 5600 - 4 pawns
        const MAT_MIN: u16 = 280; // minor piece + pawn

        (((material + MAT_MIN) as f32) / ((MAT_MAX + MAT_MIN) as f32))
            .max(0.0)
            .min(1.0)
    }

    #[inline(always)]
    fn output_bucket(&self) -> u8 {
        if NET_OSIZE == 1 {
            return 0;
        }

        let divisor = 32usize.div_ceil(NET_OSIZE);
        let occupancy = self.chess.occupancy();

        let bucket = (occupancy.count_ones() as u8 - 2) / divisor as u8;

        debug_assert!((bucket as usize) < NET_OSIZE);
        unsafe { std::hint::assert_unchecked((bucket as usize) < NET_OSIZE) };

        bucket
    }

    #[inline(always)]
    pub fn evaluate(&mut self) -> Eval {
        if EVAL_CACHE {
            if let Some(eval) = self.et.probe(self.chess.zobrist_key()) {
                return eval;
            }
        }

        let score = if EVAL_NNUE {
            self.nnue
                .evaluate(NETWORK, &self.chess, self.output_bucket()) as Eval
        } else {
            self.eval_hc()
        };

        if EVAL_CACHE {
            self.et.store(self.chess.zobrist_key(), score);
        }

        score
    }

    #[inline(always)]
    fn eval_hc(&mut self) -> Eval {
        use std::arch::x86_64::*;

        let bitboards = self.chess.bitboards();

        let mut bonuses_mg: Eval = 0;
        let mut bonuses_eg: Eval = 0;

        unsafe {
            let mut bonuses_mg_x64 = _mm512_setzero_si512();
            let mut bonuses_eg_x64 = _mm512_setzero_si512();

            macro_rules! acc_piece_bonus_avx512 {
                ($bonus_vec:ident,$is_eg:expr,$piece_id:expr) => {
                    $bonus_vec = _mm512_mask_blend_epi8(
                        bitboards[$piece_id as usize],
                        $bonus_vec,
                        _mm512_loadu_epi8(
                            EVAL_TABLES_INV_MGEG.0[$is_eg][$piece_id as usize].as_ptr()
                                as *const i8,
                        ),
                    )
                };
            }

            macro_rules! sum_bonus_avx512 {
                ($bonus_acc:ident,$bonus_vec:ident) => {
                    let bonuses_lsb = _mm512_castsi512_si256($bonus_vec);
                    let bonuses_msb = _mm512_extracti64x4_epi64($bonus_vec, 1);
                    let bonuses_lsb_i16 = _mm512_cvtepi8_epi16(bonuses_lsb);
                    let bonuses_msb_i16 = _mm512_cvtepi8_epi16(bonuses_msb);
                    let summed_bonuses = _mm512_add_epi16(bonuses_lsb_i16, bonuses_msb_i16);
                    let summed_bonuses_lsb = _mm512_castsi512_si256(summed_bonuses);
                    let summed_bonuses_msb = _mm512_extracti64x4_epi64(summed_bonuses, 1);

                    $bonus_acc += _mm256_reduce_add_epi16(summed_bonuses_lsb) as Eval;
                    $bonus_acc += _mm256_reduce_add_epi16(summed_bonuses_msb) as Eval;
                };
            }

            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::WhiteKing);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::WhiteQueen);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::WhiteRook);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::WhiteBishop);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::WhiteKnight);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::WhitePawn);

            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::BlackKing);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::BlackQueen);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::BlackRook);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::BlackBishop);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::BlackKnight);
            acc_piece_bonus_avx512!(bonuses_mg_x64, 0, PieceIndex::BlackPawn);

            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::WhiteKing);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::WhiteQueen);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::WhiteRook);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::WhiteBishop);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::WhiteKnight);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::WhitePawn);

            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::BlackKing);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::BlackQueen);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::BlackRook);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::BlackBishop);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::BlackKnight);
            acc_piece_bonus_avx512!(bonuses_eg_x64, 1, PieceIndex::BlackPawn);

            sum_bonus_avx512!(bonuses_mg, bonuses_mg_x64);
            sum_bonus_avx512!(bonuses_eg, bonuses_eg_x64);
        }

        let wb = bitboards[PieceIndex::WhiteBishop as usize].count_ones();
        let bb = bitboards[PieceIndex::BlackBishop as usize].count_ones();

        let wq_bq = bitboards[PieceIndex::WhiteQueen as usize].count_ones() as Eval
            - bitboards[PieceIndex::BlackQueen as usize].count_ones() as Eval;

        let wr_br = bitboards[PieceIndex::WhiteRook as usize].count_ones() as Eval
            - bitboards[PieceIndex::BlackRook as usize].count_ones() as Eval;

        let wb_bb = wb as Eval - bb as Eval;

        let wn_bn = bitboards[PieceIndex::WhiteKnight as usize].count_ones() as Eval
            - bitboards[PieceIndex::BlackKnight as usize].count_ones() as Eval;

        let wp_bp = bitboards[PieceIndex::WhitePawn as usize].count_ones() as Eval
            - bitboards[PieceIndex::BlackPawn as usize].count_ones() as Eval;

        let mut score_mg = bonuses_mg
            + wq_bq * WEIGHT_TABLE_MGEG[0][PieceIndex::WhiteQueen as usize]
            + wr_br * WEIGHT_TABLE_MGEG[0][PieceIndex::WhiteRook as usize]
            + wb_bb * WEIGHT_TABLE_MGEG[0][PieceIndex::WhiteBishop as usize]
            + wn_bn * WEIGHT_TABLE_MGEG[0][PieceIndex::WhiteKnight as usize]
            + wp_bp * WEIGHT_TABLE_MGEG[0][PieceIndex::WhitePawn as usize];

        let mut score_eg = bonuses_eg
            + wq_bq * WEIGHT_TABLE_MGEG[1][PieceIndex::WhiteQueen as usize]
            + wr_br * WEIGHT_TABLE_MGEG[1][PieceIndex::WhiteRook as usize]
            + wb_bb * WEIGHT_TABLE_MGEG[1][PieceIndex::WhiteBishop as usize]
            + wn_bn * WEIGHT_TABLE_MGEG[1][PieceIndex::WhiteKnight as usize]
            + wp_bp * WEIGHT_TABLE_MGEG[1][PieceIndex::WhitePawn as usize];

        let phase = self.calc_board_phase();

        if wb > 1 {
            score_mg += 20;
            score_eg += 40;
        }
        if bb > 1 {
            score_mg -= 20;
            score_eg -= 40;
        }

        let mut white_pawns = bitboards[PieceIndex::WhitePawn as usize];
        loop {
            let pawn_sq = crate::pop_ls1b!(white_pawns);
            let file = (0x101010101010101 << 8) << pawn_sq;
            let file_left = (file >> 1) & tables::EX_H_FILE;
            let file_right = (file << 1) & tables::EX_A_FILE;
            let full_mask = file | file_left | file_right;

            let rank_bonus = [10, 10, 20, 50, 90, 100, 0][(pawn_sq / 8) as usize];

            if full_mask & bitboards[PieceIndex::BlackPawn as usize] == 0 {
                score_mg += rank_bonus;
                score_eg += rank_bonus;
            }
        }

        let mut black_pawns = bitboards[PieceIndex::BlackPawn as usize];
        loop {
            let pawn_sq = crate::pop_ls1b!(black_pawns);
            let file = (0x101010101010101u64).wrapping_shr((64 - pawn_sq) as u32);
            let file_left = (file >> 1) & tables::EX_H_FILE;
            let file_right = (file << 1) & tables::EX_A_FILE;
            let full_mask = file | file_left | file_right;

            let rank_bonus = [0, 100, 90, 50, 20, 10, 10][(pawn_sq / 8) as usize];

            if full_mask & bitboards[PieceIndex::WhitePawn as usize] == 0 {
                score_mg -= rank_bonus;
                score_eg -= rank_bonus;
            }
        }

        // King safety
        let attacker_bonuses = [10, 30, 60, 100, 200];
        let attacker_bonuses_eg = [5, 10, 20, 40, 100];
        let white_king_sq = bitboards[PieceIndex::WhiteKing as usize].trailing_zeros() as u8;
        let mut white_king_surround_squares =
            tables::Tables::LT_KING_MOVE_MASKS[white_king_sq as usize];
        loop {
            let king_surround_sq = crate::pop_ls1b!(white_king_surround_squares);

            let num_attackers = self.chess.count_king_square_attackers_slow(
                king_surround_sq as u8,
                false,
                self.tables,
            );

            score_mg -= attacker_bonuses[num_attackers.min(4)];
            score_eg -= attacker_bonuses_eg[num_attackers.min(4)];
        }
        let black_king_sq = bitboards[PieceIndex::BlackKing as usize].trailing_zeros() as u8;
        let mut black_king_surround_squares =
            tables::Tables::LT_KING_MOVE_MASKS[black_king_sq as usize];
        loop {
            let king_surround_sq = crate::pop_ls1b!(black_king_surround_squares);

            let num_attackers = self.chess.count_king_square_attackers_slow(
                king_surround_sq as u8,
                true,
                self.tables,
            );

            score_mg += attacker_bonuses[num_attackers.min(4)];
            score_eg += attacker_bonuses_eg[num_attackers.min(4)];
        }

        let w_moves = self.chess.estimate_move_count(false, &self.tables);
        let b_moves = self.chess.estimate_move_count(true, &self.tables);
        let move_ratio = w_moves as Eval - b_moves as Eval;

        // let all_pawns =
        //     bitboards[PieceIndex::WhitePawn as usize] | bitboards[PieceIndex::BlackPawn as usize];

        let mut score =
            ((score_mg as f32 * phase + score_eg as f32 * (1.0 - phase)) as Eval) + move_ratio * 5;

        score += if self.chess.b_move() { -5 } else { 5 };

        let final_score = score * if self.chess.b_move() { -1 } else { 1 };

        // assert!(
        //     self.evaluate_legacy() == final_score,
        //     "Legacy and simd evaluation mismatch for {} != {}. b_move= {}",
        //     self.evaluate_legacy(),
        //     final_score,
        //     self.chess.b_move()
        // );

        final_score
    }

    #[inline(always)]
    fn update_history_heuristic(&mut self, piece_index: usize, dst_sq: usize, bonus: i16) {
        let entry = &mut self.history_moves[piece_index][dst_sq];
        let ratio = ((*entry as i64) * bonus.abs() as i64 / HISTORY_MAX as i64) as i16;
        let value = (*entry + (bonus - ratio)).clamp(-HISTORY_MAX, HISTORY_MAX);
        *entry = value;
    }

    #[inline(always)]
    fn update_cont_history(&mut self, ply: usize, cur_piece: usize, cur_dst: usize, bonus: i16) {
        unsafe {
            debug_assert!(cur_piece < 16);
            debug_assert!(cur_dst < 64);
            std::hint::assert_unchecked(cur_piece < 16);
            std::hint::assert_unchecked(cur_dst < 64);
        }

        let cur_piece_comp = util::compress_piece_index_nonzero(cur_piece);

        if ply >= 1 {
            let (p, d) = self.move_stack[ply - 1];
            let idx = p as usize * 64 + d as usize;

            unsafe {
                debug_assert!(idx < 768);
                std::hint::assert_unchecked(idx < 768);
            }

            let entry = &mut self.cont_history[0][idx][cur_piece_comp * 64 + cur_dst];
            let ratio = ((*entry as i64) * bonus.abs() as i64 / HISTORY_MAX as i64) as i16;
            *entry = (*entry + (bonus - ratio)).clamp(-HISTORY_MAX, HISTORY_MAX);
        }

        if ply >= 2 {
            let (p, d) = self.move_stack[ply - 2];
            let idx = p as usize * 64 + d as usize;

            unsafe {
                debug_assert!(idx < 768);
                std::hint::assert_unchecked(idx < 768);
            }

            let entry = &mut self.cont_history[1][idx][cur_piece_comp * 64 + cur_dst];
            let ratio = ((*entry as i64) * bonus.abs() as i64 / HISTORY_MAX as i64) as i16;
            *entry = (*entry + (bonus - ratio)).clamp(-HISTORY_MAX, HISTORY_MAX);
        }
    }

    #[inline(always)]
    fn update_cap_history(
        &mut self,
        cut_move: u16,
        cut_is_capture: bool,
        failed_caps: &[u16],
        depth: u8,
    ) {
        let bonus = (param!(CAP_HIST_BONUS_DEPTH) * depth as i32).min(param!(CAP_HIST_BONUS_MAX));
        let penalty = bonus * param!(CAP_HIST_PENALTY_SCALE) / 16;

        if cut_is_capture {
            self.cap_history.update(self.chess.spt(), cut_move, bonus);
        }

        for &mv in failed_caps {
            self.cap_history.update(self.chess.spt(), mv, -penalty);
        }
    }

    #[inline(always)]
    fn score_to_tt(score: Eval, ply: u8) -> Eval {
        if is_mate(score) {
            score.saturating_add(score.signum() * ply as Eval)
        } else {
            score
        }
    }

    #[inline(always)]
    fn score_from_tt(score: Eval, ply: u8) -> Eval {
        if is_mate(score) {
            score.saturating_sub(score.signum() * ply as Eval)
        } else {
            score
        }
    }

    #[inline(always)]
    pub fn check_abort(&mut self) -> bool {
        if self.node_count & 0x7FF != 0 {
            return false;
        }

        return self.tm_mut().check_abort(self.node_count);
    }

    pub fn check_root_moves(&self) -> (Option<u16>, Option<u16>) {
        let mut legal_move = None;
        let mut board = self.chess.clone();

        let mut move_list = [0u16; 256];
        let move_count = board.gen_moves_avx512::<false, _>(&mut move_list);

        for i in 0..move_count {
            if !unsafe { board.make_move(move_list[i], self.tables) } {
                continue;
            }

            if board.in_check(self.tables, !board.b_move()) {
                board = self.chess.clone();
                continue;
            }

            if legal_move.is_some() {
                return (None, legal_move);
            }

            legal_move = Some(move_list[i]);
            board = self.chess.clone();
        }

        return (legal_move, legal_move);
    }

    pub fn extend_pv_from_tt(&self, out: &mut Vec<u16>) {
        let mut board = self.chess.clone();
        let mut rt = self.rt.clone();

        assert!(
            rt.top() != Some(board.zobrist_key()),
            "the repetition table must not contain the root when extending the PV"
        );

        rt.push_hash(board.zobrist_key());

        let mut board_keys = [0u64; PV_DEPTH];
        let mut board_keys_cursor = 0usize;

        let mut terminated_at = None;

        for (index, &mv) in out.iter().enumerate() {
            if !unsafe { board.make_move(mv, self.tables) }
                || board.in_check(self.tables, !board.b_move())
            {
                return;
            }

            if board.half_moves() >= 100
                || rt.is_repeated_search::<2>(
                    board.zobrist_key(),
                    board.half_moves() as usize,
                    usize::MAX,
                )
            {
                terminated_at = Some(index + 1);
                break;
            }

            rt.push_hash(board.zobrist_key());

            board_keys[board_keys_cursor] = board.zobrist_key();
            board_keys_cursor += 1;
        }

        if let Some(len) = terminated_at {
            out.truncate(len);
            return;
        }

        while out.len() < PV_DEPTH {
            let mv_index = match self
                .tt_mut()
                .probe(board.zobrist_key(), 0, -SCORE_INF, SCORE_INF)
            {
                Some(p) if p.mv_index != 0xFF => p.mv_index,
                _ => break,
            };

            let mv = match Self::move_from_tt_index(&mut board, mv_index) {
                Some(mv) => mv,
                None => break,
            };

            if !unsafe { board.make_move(mv, self.tables) }
                || board.in_check(self.tables, !board.b_move())
                || board_keys[..board_keys_cursor].contains(&board.zobrist_key())
            {
                break;
            }

            if board.half_moves() >= 100
                || rt.is_repeated_search::<2>(
                    board.zobrist_key(),
                    board.half_moves() as usize,
                    usize::MAX,
                )
            {
                break;
            }

            rt.push_hash(board.zobrist_key());

            board_keys[board_keys_cursor] = board.zobrist_key();
            board_keys_cursor += 1;
            out.push(mv);
        }
    }

    fn move_from_tt_index(board: &mut ChessGame, tt_index: u8) -> Option<u16> {
        let mut move_list = [0u16; 256];
        let move_count = board.gen_moves_avx512::<false, _>(&mut move_list);
        ((tt_index as usize) < move_count).then(|| move_list[tt_index as usize])
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_tt_mate_score() {
        let to_tt = |s: Eval, p: u8| Search::<{ EngineForm::Strategy }>::score_to_tt(s, p);
        let from_tt = |s: Eval, p: u8| Search::<{ EngineForm::Strategy }>::score_from_tt(s, p);

        for s in [
            0,
            1,
            -1,
            100,
            -100,
            1000,
            -1000,
            SCORE_INF - 64,
            -(SCORE_INF - 64),
        ] {
            assert!(!is_mate(s));
            for ply in 0u8..64 {
                assert_eq!(
                    to_tt(s, ply),
                    s,
                    "non-mate {s} changed on store at ply {ply}"
                );
                assert_eq!(
                    from_tt(s, ply),
                    s,
                    "non-mate {s} changed on probe at ply {ply}"
                );
            }
        }

        for ply in 0u8..64 {
            for d in 0..(64 - ply as i32) {
                let mag = (SCORE_INF as i32) - (ply as i32 + d);
                for s in [mag as Eval, -(mag as Eval)] {
                    assert!(is_mate(s), "constructed score {s} should be a mate");

                    let tt = to_tt(s, ply);
                    assert!(
                        is_mate(tt),
                        "TT-space score {tt} must still classify as a mate"
                    );
                    assert_eq!(
                        from_tt(tt, ply),
                        s,
                        "round trip failed at ply {ply}, distance {d}"
                    );
                }
            }
        }
    }
}
