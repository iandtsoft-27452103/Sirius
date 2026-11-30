[<AutoOpen>]
module Feature2
open System
open TorchSharp
open type TorchSharp.torch
open type TorchSharp.torch.nn
open type TorchSharp.torch.Tensor
let PieceList = [|1;2;3;4;5;6;7;8;9;10;11;12;14;15|]
//let PieceList2 = [|1;2;3;4;5;6;7;9;10;11;12;14;15|]
let Hand_Limit = [|0; 18; 4; 4; 4; 4; 2; 2|]

// 駒の配置と持ち駒を手番毎に計算するように変更した方がよい。
let MakeInputFeature(bt: BoardTree ref, color:int, inputs:TorchSharp.torch.Tensor, index:int) =
    let mutable ch = 0
    // 駒の配置 (14 x 2 = 28ch)
    for c = 0 to 1 do
        for i = 0 to PieceList.Length - 1 do
            let mutable bb = bt.contents.BB_Piece[c, PieceList.[i]]
            while bb > System.UInt128() do
                let sq = Square(bb)
                bb <- bb ^^^ ABB_Mask.[sq]
                inputs.[index, ch, sq] <- 1.0f
            ch <- ch + 1
    // 持ち駒 (38 x 2 = 76ch)
    for c = 0 to 1 do
        for pc = 1 to Piece_Can_Drop_NB do
            let n = (bt.contents.Hand.[c] &&& Hand_Mask.[pc]) >>> Hand_Rev_Bit.[pc];
            for i = 0 to n - 1 do
                let t:torch.Tensor = torch.ones(81, dtype=torch.ScalarType.Float32)
                inputs.[index, ch] <- t
                ch <- ch + 1
            for i = n to Hand_Limit[pc] - 1 do
                let t:torch.Tensor = torch.zeros(81, dtype=torch.ScalarType.Float32)
                inputs.[index, ch] <- t
                ch <- ch + 1
    // 手番 (1ch)
    if color = 0 then
        let t:torch.Tensor = torch.ones(81, dtype=torch.ScalarType.Float32)
        inputs.[index, ch] <- t
    else
        let t:torch.Tensor = torch.zeros(81, dtype=torch.ScalarType.Float32)
        inputs.[index, ch] <- t
    inputs

let MakeInputFeature2(bt: BoardTree ref, color:int, inputs:float32[]) =
    let mutable ch = 0
    for c = 0 to 1 do
        // 駒の配置 (14 x 2 = 28ch)
        for i = 0 to PieceList.Length - 1 do
            let mutable bb = bt.contents.BB_Piece[c, PieceList.[i]]
            while bb > System.UInt128() do
                let sq = Square(bb)
                bb <- bb ^^^ ABB_Mask.[sq]
                inputs.[ch + sq] <- 1.0f
            ch <- ch + Square_NB
        // 持ち駒 (38 x 2 = 76ch)
        for pc = 1 to Piece_Can_Drop_NB do
            let n = (bt.contents.Hand.[c] &&& Hand_Mask.[pc]) >>> Hand_Rev_Bit.[pc];
            for i = 0 to n - 1 do
                for j = 0 to Square_NB - 1 do
                    inputs.[ch + j] <- 1.0f
                ch <- ch + Square_NB
            for i = n to Hand_Limit[pc] - 1 do
                for j = 0 to Square_NB - 1 do
                    inputs.[ch + j] <- 0.0f
                ch <- ch + Square_NB
    // 手番 (1ch)
    if color = 0 then
        for i = 0 to Square_NB - 1 do
            inputs.[ch + i] <- 1.0f
    else
        for i = 0 to Square_NB - 1 do
            inputs.[ch + i] <- 0.0f
    inputs

let MakeOutputLabel(move:uint32, color:int, idirec:int) =
    //let output_label_num = 32
    let delta = 12
    let ifrom = Move.From(move)
    let ito = Move.To(move)
    //let outputs = torch.zeros(size=[12; 81], dtype=torch.ScalarType.Float64)
    //let data = Array2D.init output_label_num Square_NB (fun i j -> 0f)
    let data = Array.init Square_NB (fun i -> 0f)
    let mutable outputs = torch.tensor(data, dtype=torch.long)
    let mutable index = 0
    if ifrom >= uint32(Square_NB) then
        let piece_type = Move.PieceType(move)
        if piece_type = uint32(Piece.Pawn) then
            index <- 25
        elif piece_type = uint32(Piece.Lance) then
            index <- 26
        elif piece_type = uint32(Piece.Knight) then
            index <- 27
        elif piece_type = uint32(Piece.Silver) then
            index <- 28
        elif piece_type = uint32(Piece.Gold) then
            index <- 29
        elif piece_type = uint32(Piece.Bishop) then
            index <- 30
        elif piece_type = uint32(Piece.Rook) then
            index <- 31
    else
        let flag_promo = Move.FlagPromo(move)
        if flag_promo = 0u then
            if idirec = 8 then
                index <- 6
            elif idirec = -8 then
                index <- 3
            elif idirec = 10 then
                index <- 8
            elif idirec = -10 then
                index <- 1
            elif idirec = 9 then
                index <- 7
            elif idirec = -9 then
                index <- 2
            elif idirec = 1 then
                index <- 5
            elif idirec = -1 then
                index <- 4
            elif idirec = 19 then
                index <- 12
            elif idirec = 17 then
                index <- 11
            elif idirec = -17 then
                index <- 10
            elif idirec = -19 then
                index <- 9
        if flag_promo <> 0u then
            index <- index + delta
    //outputs <- outputs.reshape([| 1L; 81L |])
    outputs.[Operators.int(ito)] <- index
    outputs

let MakeOutputDirec(move:uint32, color:int, idirec:int) =
    //let output_label_num = 32
    let delta = 12
    let ifrom = Move.From(move)
    let ito = Move.To(move)
    let mutable index = 0
    if ifrom >= uint32(Square_NB) then
        let piece_type = Move.PieceType(move)
        if piece_type = uint32(Piece.Pawn) then
            index <- 25
        elif piece_type = uint32(Piece.Lance) then
            index <- 26
        elif piece_type = uint32(Piece.Knight) then
            index <- 27
        elif piece_type = uint32(Piece.Silver) then
            index <- 28
        elif piece_type = uint32(Piece.Gold) then
            index <- 29
        elif piece_type = uint32(Piece.Bishop) then
            index <- 30
        elif piece_type = uint32(Piece.Rook) then
            index <- 31
    else
        let flag_promo = Move.FlagPromo(move)
        if flag_promo = 0u then
            if idirec = 8 then
                index <- 6
            elif idirec = -8 then
                index <- 3
            elif idirec = 10 then
                index <- 8
            elif idirec = -10 then
                index <- 1
            elif idirec = 9 then
                index <- 7
            elif idirec = -9 then
                index <- 2
            elif idirec = 1 then
                index <- 5
            elif idirec = -1 then
                index <- 4
            elif idirec = 19 then
                index <- 12
            elif idirec = 17 then
                index <- 11
            elif idirec = -17 then
                index <- 10
            elif idirec = -19 then
                index <- 9
        if flag_promo <> 0u then
            index <- index + delta
    index