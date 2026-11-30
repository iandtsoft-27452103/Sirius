module AlphaBeta

let mutable TTT:TT = TT()
let futility_margin = 768
let mutable limit_table = Array.init (Ply_Max + 1) (fun _ -> 0)
let mutable ext_table = Array.init Moves_Max (fun _ -> 0)
let mutable thread_num = 1
let mutable rest_thread_num = 0

type NodeState =  |node_pv = 1 | node_do_null_move = 2 | node_do_delta = 4 | node_do_razoring = 8 | node_do_futility = 16 | node_do_probcut = 32 | node_mate_threat = 128 | node_slave = 256

let CapExTable = [| 0; 1; 2; 2; 4; 4; 8; 8; 0; 2; 3; 3; 4; 0; 8; 8 |]

type AlphaBetaTree =
    struct
        val mutable moves:ResizeArray<uint32>[]
        val mutable bt: BoardTree
        val mutable tt: TT
        val mutable task_number: int
        val mutable current_move: uint32[]
        //val mutable eval:int[]
        val mutable pv:ResizeArray<uint32>
        val mutable pv_length:int
        val mutable size_tt:uint
        val mutable mas_before:MoveAndScore[,]
        val mutable mas_after:MoveAndScore[,]
        val mutable iteration_max:int
        val mutable root_move_num:int
        val mutable is_check:bool[]
        val mutable is_abort:bool
        val mutable is_finished:bool
        val mutable num_node_searched:uint64
        val mutable null_move_cut:uint64
        val mutable futility_cut:uint64
        val mutable hash_cut:uint64
        val mutable best_value:int
    end
    new(size_tt:uint,iteration_max:int,task_number:int) =
        {
            moves = Array.init Ply_Max (fun _ -> ResizeArray<uint32>())
            bt = Board.Init()
            tt = TT()// ※タスク毎で同じインスタンスにした方が良い。後で変更する。
            task_number = task_number
            current_move = Array.zeroCreate<uint32>(task_number)
            //eval = Array.init Ply_Max (fun _ -> 0)
            pv = ResizeArray<uint32>()
            pv_length = 0
            size_tt = size_tt
            mas_before = Array2D.init Ply_Max Moves_Max (fun _ _ -> MoveAndScore())
            mas_after = Array2D.init Ply_Max Moves_Max (fun _ _ -> MoveAndScore())
            iteration_max = iteration_max
            root_move_num = 0
            is_check = Array.init Ply_Max (fun _ -> false)
            is_abort = false
            is_finished = false
            num_node_searched = 0UL
            null_move_cut = 0UL
            futility_cut = 0UL
            hash_cut = 0UL
            best_value = 0
        }

let mutable tlp_abt:AlphaBetaTree[] = Array.init thread_num (fun i -> AlphaBetaTree(uint(0),0,i))

let InitLimitTable() =
    for i = 0 to Ply_Max do
        if i <= 8 then
            limit_table.[i] <- 6
        elif i >= 9 && i <= 16 then
            limit_table.[i] <- 9
        elif i >= 17 && i <= 24 then
            limit_table.[i] <- 12
        elif i >= 25 && i <= 32 then
            limit_table.[i] <- 15
        elif i >= 33 && i <= 40 then
            limit_table.[i] <- 18
        elif i >= 41 && i <= 48 then
            limit_table.[i] <- 21
        elif i >= 49 && i <= 56 then
            limit_table.[i] <- 24
        elif i >= 57 && i <= 64 then
            limit_table.[i] <- 27
        else
            limit_table.[i] <- 30
    for i = 0 to ext_table.Length - 1 do
        if i >= 0 && i < 4 then
            ext_table[i] <- ext_table[i] + (Ply_Inc / 2)
        elif i >= 4 && i < 8 then
            ext_table[i] <- ext_table[i] + (Ply_Inc / 4)
        elif i >= 8 && i < 16 then
            ext_table[i] <- ext_table[i]
        elif i >= 16 && i < 18 then
            ext_table[i] <- ext_table[i] - (Ply_Inc / 4)
        elif i >= 18 then
            ext_table[i] <- ext_table[i] - (Ply_Inc / 2)

let SetThreadNum(n_threads:int) =
    thread_num <- n_threads
    rest_thread_num <- n_threads - 1

let InitTlpAbt(n_threads:int, size_tt:uint, iteration_max:int) = 
   tlp_abt <- Array.init n_threads (fun i -> AlphaBetaTree(size_tt,iteration_max,i))

let rec Search(abt:AlphaBetaTree ref, color:int, alpha:int, beta:int, depth:int, ply:int, state_node:uint, prev_value:int, return_value:int ref) = 
    abt.contents.moves.[ply].Clear()
    let mutable moves = abt.contents.moves.[ply]
    let mutable m = 0u
    let mutable thread_index = 0
    let mutable alpha_old = 0
    let mutable current_alpha = 0
    let mutable temp_value = 0
    let mutable flag = false
    let mutable this_node_value = 0
    let mutable v = 0

    abt.contents.num_node_searched <- abt.contents.num_node_searched + 1UL
    if CapPiece(abt.contents.current_move.[ply - 1]) <> uint32(Piece.Empty) then
        if abt.contents.is_check.[ply - 1] = false && depth < Ply_Inc then
            return_value.contents <- EvalWrapper(ref abt.contents.bt, color, ply, abt.contents.current_move[ply - 1], false)
            flag <- true
        if abt.contents.is_check.[ply - 1] = false && ply >= 64 then
            return_value.contents <- EvalWrapper(ref abt.contents.bt, color, ply, abt.contents.current_move[ply - 1], false)
            flag <- true
    else
        if abt.contents.is_check[ply - 1] = false && depth < Ply_Inc then
            StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, return_value.contents, color ^^^ 1, abt.contents.is_check[ply - 1], abt.contents.current_move[ply - 1], int16(ply))|>ignore
            return_value.contents <- EvalWrapper(ref abt.contents.bt, color, ply, abt.contents.current_move[ply - 1], false)
            flag <- true
        if abt.contents.is_check[ply - 1] = false && ply >= 64 then
            StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, return_value.contents, color ^^^ 1, abt.contents.is_check[ply - 1], abt.contents.current_move[ply - 1], int16(ply))|>ignore
            return_value.contents <- EvalWrapper(ref abt.contents.bt, color, ply, abt.contents.current_move[ply - 1], false)
            flag <- true

    // ply > 1は取りあえず入れていない。
    // 前の手が王手だったら1手詰めは発動できない。
    if flag = false then
        if abt.contents.is_check[ply - 1] = false then
            let mate_move = IsMateIn1Ply(abt.contents.bt, color)
            if mate_move > 0u then
                return_value.contents <- Value_Max
                abt.contents.current_move.[ply] <- mate_move
                StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, return_value.contents, color, true, mate_move, int16(ply))|>ignore
                if alpha < return_value.contents && return_value.contents < beta then
                    for i = 0 to ply do
                        abt.contents.pv[i] <- abt.contents.current_move[i]
                    abt.contents.pv_length <- ply
                    abt.contents.pv[ply] <- mate_move
                abt.contents.bt.EvalArray.[ply] <- return_value.contents
                return_value.contents <- return_value.contents
                flag <- true

    if flag = false then
        // 宣言勝ちできるかどうかを調べる
        // 0:宣言勝ちの局面ではない→スルーする
        // 1:先手の勝ち
        // 2:後手の勝ち
        let iret = IsDeclarationWin(abt.contents.bt)
        if iret = 1 then
            if color = 0 then
                return_value.contents <- Value_Max
            else
                return_value.contents <- Value_Min
            StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, return_value.contents, color, false, m, int16(ply))|>ignore
            abt.contents.bt.EvalArray.[ply] <- return_value.contents
            flag <- true
        elif iret = 2 then
            if color = 1 then
                return_value.contents <- Value_Max
            else
                return_value.contents <- Value_Min
            StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, return_value.contents, color, false, m, int16(ply))|>ignore
            abt.contents.bt.EvalArray.[ply] <- return_value.contents
            flag <- true

    alpha_old <- alpha
    current_alpha <- alpha

    if flag = false then
        if abt.contents.tt.value.ContainsKey(abt.contents.bt.CurrentHash)  && abt.contents.tt.color.ContainsKey(abt.contents.bt.CurrentHash) && abt.contents.tt.ply.ContainsKey(abt.contents.bt.CurrentHash) then
            let c = abt.contents.tt.color[abt.contents.bt.CurrentHash]
            let temp_ply = int(abt.contents.tt.ply[abt.contents.bt.CurrentHash])
            if c = color && ply > temp_ply then // 前回plyより大きくないと、探索なしで終わってしまう。
                // ハッシュ値と手番が一致した場合
                abt.contents.hash_cut <- abt.contents.hash_cut + 1UL
                return_value.contents <- abt.contents.tt.value[abt.contents.bt.CurrentHash]
                abt.contents.bt.EvalArray.[ply] <- return_value.contents;
                flag <- true

    if flag = false then
        if abt.contents.current_move[ply - 1] = (uint32(1) <<< int32(23)) then
            temp_value <- -abt.contents.bt.EvalArray[ply - 1]
        else
            temp_value <- prev_value

    let mutable state_node_new:uint = 0u

    // Null Move Pruning
    if flag = false && abt.contents.is_check[ply - 1] = false && (2 * Ply_Inc) <= depth && (state_node &&& uint(NodeState.node_do_null_move)) <> 0u && beta <= temp_value then
        // PVノードではないので枝刈りは実行しない。
        state_node_new <- 0u
        m <- InitNull()
        abt.contents.current_move[ply] <- m
        abt.contents.is_check[ply] <- false // Null Moveの時は王手フラグを立てない。
        let mutable temp_bt = DoNull(ref abt.contents.bt)
        abt.contents.bt <- temp_bt.contents
        let mutable null_value = 0
        Search(ref abt.contents, color ^^^ 1, -beta, 1 - beta, 1 * Ply_Inc, ply + 1, state_node_new, -prev_value, ref null_value)// ※null_valueの反転漏れに注意
        temp_bt <- DoNull(ref abt.contents.bt)
        abt.contents.bt <- temp_bt.contents
        abt.contents.current_move[ply] <- 0u
        if beta <= null_value then
            abt.contents.null_move_cut <- abt.contents.null_move_cut + 1UL
            let null_move = InitNull()
            StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, null_value, color, false, null_move, int16(ply))|>ignore
            return_value.contents <- null_value
            flag <- true

    // Razoringは後回しにする。

    let mutable move_count = 0
    // Generate Moves
    if flag = false then
        if abt.contents.is_check[ply - 1] = false then
            move_count <- GenDrop(abt.contents.bt, color, ref moves)
            move_count <- move_count + GenNoCap(abt.contents.bt, color, ref moves)
            move_count <- move_count + GenCap(abt.contents.bt, color, ref moves)
        else
            move_count <- GenEvasion(ref abt.contents.bt, color, ref moves)

        if move_count = 0 then
            return_value.contents <- Value_Min
            StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, return_value.contents, color, false, m, int16(ply))|>ignore
            abt.contents.bt.EvalArray.[ply] <- return_value.contents
            flag <- true

    if flag = false then
        let mutable v = 0
        for i = 0 to move_count - 1 do
            let result =  Do(ref abt.contents.bt, moves.[i], color)
            abt.contents.bt <- result.contents
            // 自玉がDiscovered Checkになってしまった場合
            if IsAttacked(abt.contents.bt, int(abt.contents.bt.SQ_King[color]), color) > System.UInt128() then
                v <- Value_Max
            else
                v <- EvalWrapper(ref abt.contents.bt, color, ply, moves.[i], false)
            let mutable temp_mas = MoveAndScore()
            temp_mas.move <- moves.[i]
            temp_mas.score <- v
            abt.contents.mas_before.[ply, i] <- temp_mas
            let result = UnDo(ref abt.contents.bt, moves.[i], color)
            abt.contents.bt <- result.contents

            if move_count > 1 then
                Sort.MergeSort(ref abt.contents.mas_before, ref abt.contents.mas_after, 0, move_count, ply)
            else
                abt.contents.mas_after[ply, 0] <- abt.contents.mas_before[ply, 0]
        let mutable limit = limit_table.[ply]
        let score_first = -abt.contents.mas_after[ply, 0].score
        let this_prev_value =  -prev_value
        let tlp_flag = false
        let mutable break_flag = false
        let mutable i = 0
        while i < move_count && break_flag = false do
            if i = limit then
                abt.contents.futility_cut <- abt.contents.futility_cut + 1UL
                break_flag <- true

            if break_flag = false then
                let current_score = -abt.contents.mas_after[ply, i].score
                let score_diff = this_prev_value - current_score
                if i > 0 && score_diff >= futility_margin then
                    abt.contents.futility_cut <- abt.contents.futility_cut + 1UL
                    break_flag <- true

            if break_flag = false then
                let current_score = -abt.contents.mas_after[ply, i].score
                let score_diff_prev = this_prev_value - current_score
                if i > 0 && score_diff_prev >= futility_margin then
                    abt.contents.futility_cut <- abt.contents.futility_cut + 1UL
                    break_flag <- true

            let current_move = abt.contents.mas_after[ply, i].move
            if break_flag = false then
                abt.contents.bt.EvalArray[ply] <- -abt.contents.mas_after[ply,i].score
                abt.contents.current_move[ply] <- current_move
                // 1手進める。
                let result =  Do(ref abt.contents.bt, current_move, color)
                abt.contents.bt <- result.contents
                // 自玉がDiscovered Checkになってしまった場合
                if IsAttacked(abt.contents.bt, int(abt.contents.bt.SQ_King[color]), color) > System.UInt128() then
                    limit <- limit + 1
                    i <- i + 1
                    let result =  UnDo(ref abt.contents.bt, current_move, color)
                    abt.contents.bt <- result.contents
                    break_flag <- true

            abt.contents.is_check[ply] <- false
            let ifrom = int(From(current_move))
            let ito = int(To(current_move))
            let icap_pc = int(CapPiece(current_move))
            if break_flag = false then
                if ifrom < Square_NB then
                    // PIN駒を動かしてしまった場合
                    let idirec = Adirec[ifrom, ito]
                    if IsPinnedOnKing(abt.contents.bt, ifrom, idirec, color) > System.UInt128() then
                        limit <- limit + 1
                        i <- i + 1
                        let result =  UnDo(ref abt.contents.bt, current_move, color)
                        abt.contents.bt <- result.contents
                        break_flag <- true
                    else
                        if icap_pc <> int(Piece.Empty) then
                            i <- i + 1
                            let result =  UnDo(ref abt.contents.bt, current_move, color)
                            abt.contents.bt <- result.contents
                            break_flag <- true

            if break_flag = false then
                // 玉を取ってしまった場合
                if icap_pc = int(Piece.King) then
                    i <- i + 1
                    let result =  UnDo(ref abt.contents.bt, current_move, color)
                    abt.contents.bt <- result.contents
                    break_flag <- true

            // 指した手が王手だったら王手フラグを立てる。
            if break_flag = false && IsAttacked(abt.contents.bt, int(abt.contents.bt.SQ_King[color ^^^ 1]), color ^^^ 1) > System.UInt128() then
                abt.contents.is_check[ply] <- true

            let a = 0|||1
            let mutable extension = 0
            let mutable state_node_new = 0u
            if break_flag = false && (state_node &&& uint(NodeState.node_pv)) <> 0u then
                state_node_new <- (uint32(NodeState.node_pv) ||| uint32(NodeState.node_do_null_move)
                        ||| uint32(NodeState.node_do_delta) ||| uint32(NodeState.node_do_razoring)
                        ||| uint32(NodeState.node_do_futility) ||| uint32(NodeState.node_do_probcut))
                extension <- extension + ext_table[i]
            else
               if break_flag = false then
                   state_node_new <- 0u

            let prev_move = abt.contents.current_move[ply]
            let prev_ito = int(To(prev_move))
            if ito = prev_ito && extension <= 0 then
                // 前の手とTo位置が同じ場合は、0.25手延長する。
                extension <- extension + Ply_Inc / 4

            // ※ここにマルチタスクの処理を書く

            // 次のノードを展開する。
            Search(ref abt.contents, color ^^^ 1, -beta, -current_alpha, ply, depth - Ply_Inc + extension,  state_node_new, -abt.contents.mas_after[ply, i].score, ref this_node_value)
            return_value.contents <- this_node_value// ※this_node_valueの反転漏れに注意

            // 1手戻す
            let result =  UnDo(ref abt.contents.bt, current_move, color)
            abt.contents.bt <- result.contents

            current_alpha <- max current_alpha return_value.contents

            if i = 0 then
                abt.contents.bt.EvalArray.[ply] <- current_alpha

            // マルチタスク用の分岐 => 未完成
            if (state_node &&& uint(NodeState.node_pv)) <> uint(0) then
                if return_value.contents > current_alpha && return_value.contents > abt.contents.bt.EvalArray.[ply] then
                    current_alpha <- max alpha return_value.contents
                    v <- return_value.contents
                    if color <> int(abt.contents.bt.RootColor) then
                        v <- -v
                    if v > abt.contents.best_value then
                        abt.contents.best_value <- v // ここを実行するのはRootのみよい気がするが。
                        abt.contents.pv.Clear()
                        let mutable j = 1
                        while j < ply do
                            abt.contents.pv.Add(abt.contents.current_move[j])
                        abt.contents.pv_length <- ply
                        if return_value.contents = Value_Min && abt.contents.current_move[ply + 1] <> uint32(0) then
                            abt.contents.pv[ply + 1] <- abt.contents.current_move[ply + 1]
                            abt.contents.pv_length <- abt.contents.pv_length + 1
                        abt.contents.bt.EvalArray[ply] <- current_alpha
                        StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, return_value.contents, color, false, abt.contents.current_move[ply], int16(ply))|>ignore

            // βカット
            if current_alpha >= beta then
                break_flag <- true
            else
                if alpha > alpha_old && alpha > abt.contents.bt.EvalArray.[ply] && ply > abt.contents.pv_length then
                    v <- return_value.contents
                    if color <> int(abt.contents.bt.RootColor) then
                       v <- -v
                    if v > abt.contents.best_value then
                        abt.contents.best_value <- v
                        abt.contents.pv.Clear()
                        let mutable j = 1
                        while j < ply do
                            abt.contents.pv.Add(abt.contents.current_move[j])
                            j <- j + 1
                        if return_value.contents = Value_Min && abt.contents.current_move.[ply + 1] <> uint32(0) then
                            abt.contents.pv.[ply + 1] <- abt.contents.current_move.[ply + 1]
                            abt.contents.pv_length <- abt.contents.pv_length + 1
                        abt.contents.bt.EvalArray.[ply] <- current_alpha
                        StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, return_value.contents, color, false, abt.contents.current_move[ply], int16(ply))|>ignore
                if ply = 1 && i = 0 then
                    v <- return_value.contents
                    if color <> int(abt.contents.bt.RootColor) then
                        v <- -v
                        abt.contents.best_value <- v
                        abt.contents.pv.Clear()
                        abt.contents.pv.Add(abt.contents.current_move.[0])
                        abt.contents.pv_length <- ply
                        abt.contents.bt.EvalArray.[ply] <- current_alpha
                        StoreHash(ref abt.contents.tt, abt.contents.bt.CurrentHash, return_value.contents, color, false, abt.contents.current_move[ply], int16(ply))|>ignore
                
                alpha_old <- current_alpha
                i <- i + 1
    return_value.contents <- current_alpha
