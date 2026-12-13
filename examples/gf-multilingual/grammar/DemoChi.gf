concrete DemoChi of Demo = GrammarChi [Phr,Utt,S,Cl,NP,VP,VPSlash,CN,N,V2,Det,Quant,Num,Temp,Pol,Comp,PredVP,DetCN,DetQuant,IndefArt,DefArt,NumSg,UseN,ComplSlash,SlashV2a,UseComp,CompCN,UseCl,PPos,every_Det] ** open (G = GrammarChi), ParadigmsChi in {
lin
  Sentence s = G.PhrUtt G.NoPConj (G.UttS s) G.NoVoc ;
  Past = G.TTAnt G.TPast G.ASimul ;
  Present = G.TTAnt G.TPres G.ASimul ;
  swede_N = mkN "瑞典人" ;
  scandinavian_N = mkN "斯堪的纳维亚人" ;
  nobel_prize_N = mkN "诺贝尔奖" ;
  win_V2 = mkV2 "获得" ;
}
