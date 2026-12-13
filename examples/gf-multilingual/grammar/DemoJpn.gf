concrete DemoJpn of Demo = GrammarJpn [Phr,Utt,S,Cl,NP,VP,VPSlash,CN,N,V2,Det,Quant,Num,Temp,Pol,Comp,PredVP,DetCN,DetQuant,IndefArt,DefArt,NumSg,UseN,ComplSlash,SlashV2a,UseComp,CompCN,UseCl,PPos,every_Det] ** open (G = GrammarJpn), ParadigmsJpn in {
lin
  Sentence s = G.PhrUtt G.NoPConj (G.UttS s) G.NoVoc ;
  Past = G.TTAnt G.TPast G.ASimul ;
  Present = G.TTAnt G.TPres G.ASimul ;
  swede_N = mkN "スウェーデン人" animate ;
  scandinavian_N = mkN "スカンジナビア人" animate ;
  nobel_prize_N = mkN "ノーベル賞" ;
  win_V2 = mkV2 "取る" ;
}
