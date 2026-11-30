# About Pull Request

This repository is read-only, so Pull Request is not accepted. Thank you for your understanding.

# Caution

If you use this software for commercial, you must pay fees to NVIDIA.

# Sirius

Sirius is a shogi engine , written by F#.

Shogi is game like chess.

This software uses follwing technologies.

(1) Convolutional Neural Network

(2) Monte Carlo Tree Search

(1) and (2) are written by F#.

## Neural Network

Convolutional Neural Network is composed of Policy Network. Policy Network predicts best move of current position.

### Input Features of Convolutional Neural Network

(1) position of pieces

(2) hand pieces

(3) turn

### Output Labels of Policy Neural Network

(1) position of move to

(2) move direction

The number of move directions are 32.

## Learning functions

Learning functions are written by F# and TorchSharp. Policy Neural Network learns multi task classification. This source code is packed together with Asklepios. Learned models are converted to ONNX.

### Record format for learning

Record format for learning is as below.

B,119,2726FU,3334FU,7776FU,4344FU, ...

First column is game result. Second Column is game ply. The following columns are moves. When learning Value Neural Network, you use first column. And learning Policy Neural Network, you use columns from third column to last column.

This software use the records created by Gikou-2.0.1.

## Predictions

This software can predict best move with using Policy Neural Network which are composed of both TorchSharp model and ONNX model.

## Source Code Explanation

(1) AlphaBeta.fs : Functions of alpha-beta search. This module did not debugged yet.

(2) Analyze.fs : Functions of analyzing a record with deep policy network.

(3) AttacksOperation.fs : Functions of piece attacks.

(4) BitOperation.fs : Functions of bit operations.

(5) Board.fs : Functions of shogi board.

(6) CNN.fs : Functions of executing deep CNN models with using ONNX.

(7) Common.fs : Common constants and variables.

(8) CSA.fs : Functions of CSA format.

(9) Evaluate.fs : Evaluation Functions.

(10) Feature.fs : Constants and variables for feature vector for alpha-beta search.

(11) Feature2.fs : Functions for making input features for deep CNN.

(12) GenMoves.fs : Functions for generating moves.

(13) IO.fs : Functions for reading records.

(14) Mate.fs : Functions for mate search. This module contains a few bugs.

(15) Mate1Ply.fs : Function for mate in one ply.

(16) Move.fs : Functions for moves.

(17) Program.fs: The entry point of this software.

(18) SFEN.fs : Functions for SFEN.

(19) Sort.fs : Functions for sorting moves.

(20) Test.fs : Functions for testing.

(21) Test2.fs : Functions for testing for ONNX prediction.

(22) TrainDeep.fs : Functions for training deep CNN models. This modle uses TorchSharp.

(23) Valid.fs : Function for validating moves.

## Operating environment

(1) OS: Windows 11 Pro

(2) .NET Version: .NET 9.0

(3) Microsoft.ML.OnnxRuntime.Gpu: 1.24.1

(4) TorchSharp-cuda-windows: 0.105.2

(5) Memory usage on Go side: Sorry, I didn't measured.

(6) It is necessary that CUDA and cuDNN corresponding to TorchSharp-cuda-windows are installed.

## How to build

Double click "Sirius.sln" and build with using Visual Studio. 

## How to use

If you navigate to the same directory as Sirius.exe and execute it, the specified game record will be analyzed. The command-line arguments are as follows:

(1) Executing mode   0: Analyzing Record by CNN with using Policy Neural Network learned by TorchSharp, 1: Analyzing Record by CNN with using Policy Neural Network learned by ONNX

(2) Record file name for analyzing

(3) Game date

(4) Match name

(5) Black Player name

(6) White Player name

for example,

./Sirius.exe 1 20220410_nhk_hai.txt 2022/04/10 第72回NHK杯1回戦 池永天志五段 澤田真吾七段

## Known problems

(1) Compared to top-class software, the recognition accuracy of Policy Network is poor.

(2) This software does not support USI.

(3) If you create an executable file in a release build, you will get a deadlock when searching.

(4) Search functions are not debugged yet.

## References

I developed this software referring to the softwares as below.

(1) Bonanza

(2) Apery

(3) YaneuraOu

(4) Gikou

(5) dlshogi

As far as I know, the source code for Bonanza and dlshogi is currently not publicly available.

I think I'll add search functions and analyze records functions.

I developed this software referring to the books as below. All books are written in Japanese, so I write the name of the books in Japanese.

(1) 山岡忠夫(2018),『将棋AIで学ぶディープラーニング』マイナビ出版 

(2) 山岡忠夫、加納邦彦(2021), 『強い将棋ソフトの創りかた　Pythonで実装するディープラーニング将棋AI』マイナビ出版

(3) 大槻知史(著)、三宅陽一郎(監修)(2018), 『最強囲碁AI アルファ碁解体新書　増補改訂版』翔泳社

(4) 原田達也(2017), 機械学習プロフェッショナルシリーズ『画像認識』講談社

## About the future

I think I'll add search functions.
