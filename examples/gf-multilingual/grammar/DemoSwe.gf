concrete DemoSwe of Demo = GrammarSwe [Phr,Utt,S,Cl,NP,VP,VPSlash,CN,N,V2,Det,Quant,Num,Temp,Pol,Comp,PredVP,DetCN,DetQuant,IndefArt,DefArt,NumSg,UseN,ComplSlash,SlashV2a,UseComp,CompCN,UseCl,PPos,every_Det] ** open (G = GrammarSwe), ParadigmsSwe, IrregSwe in {
lin
  Sentence s = G.PhrUtt G.NoPConj (G.UttS s) G.NoVoc ;
  Past = G.TTAnt G.TPast G.ASimul ;
  Present = G.TTAnt G.TPres G.ASimul ;
  swede_N = mkN "svensk" utrum ;
  scandinavian_N = mkN "skandinav" "skandinaver" ;
  nobel_prize_N = mkN "nobelpris" neutrum ;
  win_V2 = mkV2 vinna_V ;
}
