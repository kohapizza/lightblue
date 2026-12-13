concrete DemoFre of Demo = GrammarFre [Phr,Utt,S,Cl,NP,VP,VPSlash,CN,N,V2,Det,Quant,Num,Temp,Pol,Comp,PredVP,DetCN,DetQuant,IndefArt,DefArt,NumSg,UseN,ComplSlash,SlashV2a,UseComp,CompCN,UseCl,PPos,every_Det] ** open (G = GrammarFre), ParadigmsFre in {
lin
  Sentence s = G.PhrUtt G.NoPConj (G.UttS s) G.NoVoc ;
  Past = G.TTAnt G.TPres G.AAnter ;
  Present = G.TTAnt G.TPres G.ASimul ;
  swede_N = mkN "Suédois" masculine ;
  scandinavian_N = mkN "Scandinave" masculine ;
  nobel_prize_N = mkN "prix Nobel" masculine ;
  win_V2 = mkV2 (mkV "gagner") ;
}
