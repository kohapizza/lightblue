concrete DemoSpa of Demo = GrammarSpa [Phr,Utt,S,Cl,NP,VP,VPSlash,CN,N,V2,Det,Quant,Num,Temp,Pol,Comp,PredVP,DetCN,DetQuant,IndefArt,DefArt,NumSg,UseN,ComplSlash,SlashV2a,UseComp,CompCN,UseCl,PPos,every_Det] ** open (G = GrammarSpa), ParadigmsSpa in {
lin
  Sentence s = G.PhrUtt G.NoPConj (G.UttS s) G.NoVoc ;
  Past = G.TTAnt G.TPres G.AAnter ;
  Present = G.TTAnt G.TPres G.ASimul ;
  swede_N = mkN "sueco" ;
  scandinavian_N = mkN "escandinavo" ;
  nobel_prize_N = mkN "premio Nobel" ;
  win_V2 = mkV2 (mkV "ganar") ;
}
