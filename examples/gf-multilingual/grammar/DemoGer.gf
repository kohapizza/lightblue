concrete DemoGer of Demo = GrammarGer [Phr,Utt,S,Cl,NP,VP,VPSlash,CN,N,V2,Det,Quant,Num,Temp,Pol,Comp,PredVP,DetCN,DetQuant,IndefArt,DefArt,NumSg,UseN,ComplSlash,SlashV2a,UseComp,CompCN,UseCl,PPos,every_Det] ** open (G = GrammarGer), ParadigmsGer, IrregGer in {
lin
  Sentence s = G.PhrUtt G.NoPConj (G.UttS s) G.NoVoc ;
  Past = G.TTAnt G.TPast G.ASimul ;
  Present = G.TTAnt G.TPres G.ASimul ;
  swede_N = mkN "Schwede" "Schweden" masculine ;
  scandinavian_N = mkN "Skandinavier" "Skandinavier" masculine ;
  nobel_prize_N = mkN "Nobelpreis" "Nobelpreise" masculine ;
  win_V2 = mkV2 gewinnen_V ;
}
