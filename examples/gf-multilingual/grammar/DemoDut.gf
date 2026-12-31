concrete DemoDut of Demo = GrammarDut [Phr,Utt,S,Cl,NP,VP,VPSlash,CN,N,V2,Det,Quant,Num,Temp,Pol,Comp,PredVP,DetCN,DetQuant,IndefArt,DefArt,NumSg,UseN,ComplSlash,SlashV2a,UseComp,CompCN,UseCl,PPos,every_Det] ** open (G = GrammarDut), ParadigmsDut, IrregDut in {
lin
  Sentence s = G.PhrUtt G.NoPConj (G.UttS s) G.NoVoc ;
  Past = G.TTAnt G.TPast G.ASimul ;
  Present = G.TTAnt G.TPres G.ASimul ;
  swede_N = mkN "Zweed" ;
  scandinavian_N = mkN "Scandinaviër" ;
  nobel_prize_N = mkN "Nobelprijs" ;
  win_V2 = mkV2 winnen_V ;
}
