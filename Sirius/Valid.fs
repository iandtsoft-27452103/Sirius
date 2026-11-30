module Valid

let IsMoveValid(bt:BoardTree ref, m:uint32, color:int):bool = 
    let ifrom = int(Move.From(m))
    let ito = int(Move.To(m))
    let pc = int(Move.PieceType(m))
    let cap_pc = int(Move.CapPiece(m))
    let flagPromo = Move.FlagPromo(m)
    let sgn = Sign_Table.[color]
    let mutable return_value = true
    if ifrom < 0 || ifrom > Square_NB + int(Piece.Bishop) then
        return_value <- false
    else
        if ifrom >= Square_NB then
            if (bt.contents.Hand.[color] &&& Hand_Mask[pc]) = 0 then
                return_value <- false
        else
            if pc <> abs(int(bt.contents.Board.[ifrom])) then
                return_value <- false
    if ito < 0 || ito >= Square_NB then
        return_value <- false
    if pc = 0 || pc > int(Piece.Dragon) then
        return_value <- false
    if color = 0 && ifrom >= 0 && ifrom < Square_NB && int(bt.contents.Board.[ifrom]) < 0 then
        return_value <- false
    if color = 1 && ifrom >= 0 && ifrom < Square_NB && int(bt.contents.Board.[ifrom]) > 0 then
        return_value <- false
    if cap_pc <> 0  && int(bt.contents.Board[ito])<> sgn * cap_pc then
        return_value <- false
    if int(bt.contents.Board[ito]) <> 0 then
        if color = 0 && int(bt.contents.Board[ito]) > 0 then
            return_value <- false
        if color = 1 && int(bt.contents.Board[ito]) < 0 then
            return_value <- false
    if return_value = false then
        let temp_bt = Do(ref bt.contents, m, color)
        bt.contents <- temp_bt.contents
        // The case of discovered check.
        if IsAttacked(bt.contents, int(bt.contents.SQ_King.[color]), color) <> System.UInt128() then
            return_value <- false
        if ifrom < Square_NB then
            let idirec = Adirec.[ifrom, ito]
            // The case of moving a pinned piece.
            if IsPinnedOnKing(bt.contents, ifrom, idirec, color) <> System.UInt128() then
                return_value <- false
        else
            // The case of drop move but capture.
            if cap_pc <> 0 then
                return_value <- false
        // The case of king capture.
        if cap_pc = int(Piece.King) then
            return_value <- false
        // Not UnDo move.
        let temp_bt2 = UnDo(ref bt.contents, m, color)
        bt.contents <- temp_bt2.contents
    return_value