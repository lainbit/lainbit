module Lainbit.Exam.Careers (careerName, fgvPaper) where

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe, fromMaybe)
import Data.Tuple (Tuple(..))

careerName :: String -> Maybe String
careerName exam = Map.lookup exam names

fgvPaper :: String -> Int -> Boolean
fgvPaper exam year = Array.elem year (fromMaybe [] (Map.lookup exam fgvYears))

names :: Map String String
names = Map.fromFoldable
  [ Tuple "abinagente" "ABIN (Agente)"
  , Tuple "abinoficial" "ABIN (Oficial)"
  , Tuple "abreuelimaassistente" "Pref. Abreu e Lima (Assistente Social)"
  , Tuple "abreuelimacontrole" "Pref. Abreu e Lima (Técnico em Controle Interno)"
  , Tuple "abreuelimaenfermagem" "Pref. Abreu e Lima (Técnico em Enfermagem)"
  , Tuple "abreuelimaprocurador" "Pref. Abreu e Lima (Procurador)"
  , Tuple "adabfiscal" "ADAB (Fiscal Agropecuário)"
  , Tuple "adabtecnico" "ADAB (Técnico em Fiscalização)"
  , Tuple "adaparprassistente" "ADAPAR-PR (Assistente)"
  , Tuple "adaparprfiscal" "ADAPAR-PR (Fiscal)"
  , Tuple "aebanalista" "AEB (Analista)"
  , Tuple "agemgprocurador" "AGE-MG (Procurador do Estado)"
  , Tuple "agenersaanalista" "AGENERSA (Analista Técnico)"
  , Tuple "agenersaassistente" "AGENERSA (Assistente Técnico)"
  , Tuple "agenersaespecialista" "AGENERSA (Especialista em Regulação)"
  , Tuple "agermtadministrador" "AGER-MT (Administrador)"
  , Tuple "agermtanalista" "AGER-MT (Analista)"
  , Tuple "agermtcontador" "AGER-MT (Contador)"
  , Tuple "agermtdireito" "AGER-MT (Direito)"
  , Tuple "agermttecnico" "AGER-MT (Técnico)"
  , Tuple "agesanadministrativo" "AGESAN-RS (Agente Administrativo)"
  , Tuple "agesancontrole" "AGESAN-RS (Agente de Controle Financeiro)"
  , Tuple "aguadvogado" "AGU (Advogado da União)"
  , Tuple "agupfnprocurador" "AGU (Procurador da Fazenda)"
  , Tuple "aguprocurador" "AGU (Procurador Federal)"
  , Tuple "albaadministrador" "ALBA (Técnico Superior, Administração)"
  , Tuple "albaassessor" "ALBA (Técnico Superior, Assessoria Legislativa)"
  , Tuple "albaauditor" "ALBA (Auditor)"
  , Tuple "albacontabilidade" "ALBA (Técnico, Contabilidade)"
  , Tuple "albacontador" "ALBA (Técnico Superior, Contábeis)"
  , Tuple "albarevisor" "ALBA (Técnico Superior, Revisão)"
  , Tuple "albatecnico" "ALBA (Técnico, Administrativa)"
  , Tuple "alceadministrador" "AL-CE (Administrador)"
  , Tuple "alceanalista" "AL-CE (Analista)"
  , Tuple "alceconsultor" "AL-CE (Consultor)"
  , Tuple "alcecontador" "AL-CE (Contador)"
  , Tuple "alcecontrole" "AL-CE (Controle Interno)"
  , Tuple "alcedireito" "AL-CE (Direito)"
  , Tuple "alceeconomista" "AL-CE (Economista)"
  , Tuple "alcerevisor" "AL-CE (Revisor)"
  , Tuple "alcetecnico" "AL-CE (Técnico)"
  , Tuple "aleamagente" "ALE-AM (Agente Legislativo)"
  , Tuple "aleamanalista" "ALE-AM (Analista Legislativo)"
  , Tuple "aleamassessor" "ALE-AM (Assessor Jurídico)"
  , Tuple "aleamcontador" "ALE-AM (Contador)"
  , Tuple "aleamcontrole" "ALE-AM (Analista de Controle)"
  , Tuple "aleamprocurador" "ALE-AM (Procurador)"
  , Tuple "aleamsistemas" "ALE-AM (Analista de Sistema)"
  , Tuple "alemaadministrador" "ALEMA (Administrador)"
  , Tuple "alemaadvogado" "ALEMA (Advogado)"
  , Tuple "alemaagente" "ALEMA (Agente Legislativo)"
  , Tuple "alemaauxiliar" "ALE-MA (Auxiliar Legislativo)"
  , Tuple "alemaconsultor" "ALEMA (Consultor Legislativo)"
  , Tuple "alemaconsultororcamento" "ALE-MA (Consultor, Orçamento)"
  , Tuple "alemaconsultortributario" "ALE-MA (Consultor, Tributário)"
  , Tuple "alemacontador" "ALEMA (Contador)"
  , Tuple "alemacontrolador" "ALEMA (Controlador)"
  , Tuple "alemaeconomista" "ALEMA (Economista)"
  , Tuple "alemafinancas" "ALEMA (Finanças Públicas)"
  , Tuple "alemarevisor" "ALEMA (Revisor)"
  , Tuple "alemarh" "ALEMA (Recursos Humanos)"
  , Tuple "alepadministrador" "ALEP (Analista, Administrador)"
  , Tuple "alepadvogado" "ALEP (Analista, Advogado)"
  , Tuple "alepassessor" "ALEP (Analista, Assessor Legislativo)"
  , Tuple "alepcontador" "ALEP (Analista, Contador)"
  , Tuple "alepeconomista" "ALEP (Analista, Economista)"
  , Tuple "alepprocurador" "ALEP (Procurador)"
  , Tuple "aleprevisor" "ALEP (Analista, Revisor)"
  , Tuple "aleptecnico" "ALEP (Técnico Legislativo)"
  , Tuple "aleptecnicoadm" "ALEP (Técnico, Administrativo)"
  , Tuple "aleptecnicocontabil" "ALEP (Técnico, Contabilidade)"
  , Tuple "alerjcontador" "ALERJ (Especialista, Contábeis)"
  , Tuple "alerjdebates" "ALERJ (Especialista, Registro de Debates)"
  , Tuple "alerjelaboracao" "ALERJ (Elaboração Legislativa)"
  , Tuple "alerjespecialista" "ALERJ (Especialista Legislativo)"
  , Tuple "alerjespecialistamedio" "ALERJ (Especialista Legislativo, Nível III)"
  , Tuple "alerjorcamento" "ALERJ (Orçamento e Finanças)"
  , Tuple "alerjprocurador" "ALERJ (Procurador)"
  , Tuple "alerjrecursoshumanos" "ALERJ (Recursos Humanos)"
  , Tuple "aleroadvocacia" "ALE-RO (Analista, Apoio à Advocacia)"
  , Tuple "aleroadvogado" "ALE-RO (Advogado)"
  , Tuple "aleroanalista" "ALE-RO (Analista Legislativo)"
  , Tuple "aleroanalistacontabil" "ALE-RO (Analista, Contabilidade)"
  , Tuple "aleroanalistaestatistica" "ALE-RO (Analista, Estatística)"
  , Tuple "aleroanalistaprocesso" "ALE-RO (Analista, Processo Legislativo)"
  , Tuple "aleroanalistarevisao" "ALE-RO (Analista, Redação e Revisão)"
  , Tuple "aleroanalistati" "ALE-RO (Analista, TI)"
  , Tuple "aleroareaadministrativa" "ALE-RO (Analista, Área Administrativa)"
  , Tuple "aleroassistente" "ALE-RO (Assistente Legislativo)"
  , Tuple "aleroassistentecontabil" "ALE-RO (Assistente, Contabilidade)"
  , Tuple "aleroassistenteeletro" "ALE-RO (Assistente, Eletroeletrônica)"
  , Tuple "aleroassistenteinformatica" "ALE-RO (Assistente, Informática)"
  , Tuple "aleroconsultor" "ALE-RO (Consultor Legislativo)"
  , Tuple "aleroconsultororcamento" "ALE-RO (Consultor, Orçamento)"
  , Tuple "alerocontabilidade" "ALE-RO (Analista, Contabilidade)"
  , Tuple "aleroestatistica" "ALE-RO (Analista, Estatística)"
  , Tuple "aleromatematica" "ALE-RO (Analista, Matemática)"
  , Tuple "aleroprocessolegislativo" "ALE-RO (Analista, Processo Legislativo)"
  , Tuple "alerorevisor" "ALE-RO (Analista, Redação e Revisão)"
  , Tuple "alerotecnicocontabil" "ALE-RO (Técnico em Contabilidade)"
  , Tuple "alerotecnicoinformatica" "ALE-RO (Técnico em Informática)"
  , Tuple "alescadministrador" "ALESC (Administrador)"
  , Tuple "alescanalista" "ALESC (Analista Legislativo)"
  , Tuple "alesccontador" "ALESC (Contador)"
  , Tuple "alescdireito" "ALESC (Analista, Direito)"
  , Tuple "alesceconomista" "ALESC (Economista)"
  , Tuple "aletoadministrador" "ALETO (Analista, Administração)"
  , Tuple "aletoanalista" "ALETO (Analista Legislativo)"
  , Tuple "aletocontador" "ALETO (Analista, Contábeis)"
  , Tuple "aletodireito" "ALETO (Analista, Direito)"
  , Tuple "aletoeconomista" "ALETO (Analista, Economia)"
  , Tuple "aletojuridico" "ALETO (Analista, Técnico Jurídico)"
  , Tuple "aletopolicial" "ALETO (Policial Legislativo)"
  , Tuple "aletoprocurador" "ALETO (Procurador Jurídico)"
  , Tuple "aletorevisor" "ALETO (Analista, Revisão)"
  , Tuple "aletotecnico" "ALETO (Técnico Legislativo)"
  , Tuple "almtalmoxarife" "AL-MT (Nível Fundamental)"
  , Tuple "almtcontador" "AL-MT (Contador)"
  , Tuple "almtoperador" "AL-MT (Nível Médio Técnico)"
  , Tuple "almtprocurador" "AL-MT (Procurador Legislativo)"
  , Tuple "almttecnico" "AL-MT (Técnico Legislativo)"
  , Tuple "almttecnicosuperior" "AL-MT (Técnico Legislativo Superior)"
  , Tuple "amazuladvogado" "AMAZUL (Advogado)"
  , Tuple "amazulanalista" "AMAZUL (Analista de Administração)"
  , Tuple "amazulassistente" "AMAZUL (Assistente Administrativo)"
  , Tuple "amazulauditor" "AMAZUL (Auditor)"
  , Tuple "amazulcontador" "AMAZUL (Contador)"
  , Tuple "amazulestatistico" "AMAZUL (Estatístico)"
  , Tuple "amazulnegocios" "AMAZUL (Analista de Negócios)"
  , Tuple "amazulrh" "AMAZUL (Analista de Recursos Humanos)"
  , Tuple "amazulsecretariado" "AMAZUL (Técnico de Secretariado)"
  , Tuple "amazultecnicocontabil" "AMAZUL (Técnico em Contabilidade)"
  , Tuple "anacformacao" "ANAC (Curso de Formação)"
  , Tuple "anaformacao" "ANA (Curso de Formação)"
  , Tuple "anateldados" "Anatel (Especialista, Ciência de Dados)"
  , Tuple "anateleconomia" "Anatel (Especialista, Economia)"
  , Tuple "anatelformacao" "Anatel (Curso de Formação)"
  , Tuple "angrabercarista" "Pref. Angra dos Reis (Berçarista)"
  , Tuple "angradesportos" "Pref. Angra dos Reis (Especialista em Desportos)"
  , Tuple "angradocente" "Pref. Angra dos Reis (Docente I, Conhecimentos Gerais)"
  , Tuple "angradocentearte" "Pref. Angra dos Reis (Docente II, Conhecimentos Gerais)"
  , Tuple "angrainspetor" "Pref. Angra dos Reis (Inspetor de Alunos)"
  , Tuple "angramonitor" "Pref. Angra dos Reis (Monitor de Educação Especial)"
  , Tuple "anm" "ANM"
  , Tuple "anmespecialista" "ANM (Especialista)"
  , Tuple "antteconomia" "ANTT (Especialista, Economia)"
  , Tuple "anttformacao" "ANTT (Curso de Formação)"
  , Tuple "anvisaespecialista" "Anvisa (Especialista em Regulação)"
  , Tuple "anvisatecnico" "Anvisa (Técnico)"
  , Tuple "apexanalista" "Apex-Brasil (Analista)"
  , Tuple "apexanalistacontabil" "Apex-Brasil (Analista Contábil)"
  , Tuple "apexassistente" "ApexBrasil (Assistente Administrativo)"
  , Tuple "apexauditoria" "Apex-Brasil (Auditoria)"
  , Tuple "apexbrasilanalista" "Apex-Brasil (Analista)"
  , Tuple "apexbrasilcontabil" "Apex-Brasil (Analista Contábil)"
  , Tuple "apexcontabil" "Apex-Brasil (Contabilidade)"
  , Tuple "apexgestao" "Apex-Brasil (Gestão)"
  , Tuple "apexmarketing" "ApexBrasil (Analista, Marketing)"
  , Tuple "apexnegocios" "ApexBrasil (Analista, Negócios Internacionais)"
  , Tuple "apexpessoal" "Apex-Brasil (Administração de Pessoal)"
  , Tuple "arsaladministrador" "ARSAL (Administrador)"
  , Tuple "arsalanalista" "ARSAL (Analista)"
  , Tuple "arsaldireito" "ARSAL (Direito)"
  , Tuple "banesetecnico" "Banese (Técnico Bancário)"
  , Tuple "banestesanalista" "Banestes (Analista)"
  , Tuple "banestesanalistati" "Banestes (Analista de TI)"
  , Tuple "banestessecuritario" "Banestes (Assistente Securitário)"
  , Tuple "banestestecnico" "Banestes (Técnico Bancário)"
  , Tuple "banrisultecnico" "Banrisul (Técnico em TI)"
  , Tuple "banrisulti" "Banrisul (TI)"
  , Tuple "bbtsanalista" "BBTS (Analista)"
  , Tuple "bbtstecnico" "BBTS (Técnico)"
  , Tuple "bcbanalista" "BCB (Analista, Curso de Formação)"
  , Tuple "bdmganalista" "BDMG (Analista)"
  , Tuple "bnbanalista" "BNB (Analista Bancário)"
  , Tuple "bnbespecialista" "BNB (Especialista Técnico)"
  , Tuple "caesbadministrador" "CAESB (Administrador)"
  , Tuple "caesbadvogado" "CAESB (Advogado)"
  , Tuple "caesbassistente" "CAESB (Assistente)"
  , Tuple "caesbcontador" "CAESB (Contador)"
  , Tuple "caesbestatistico" "CAESB (Estatístico)"
  , Tuple "caesboperador" "CAESB (Operador)"
  , Tuple "cagepaadministrador" "CAGEPA (Administrador)"
  , Tuple "cagepaadvogado" "CAGEPA (Advogado)"
  , Tuple "cagepaatuario" "CAGEPA (Atuário)"
  , Tuple "cagepacontador" "CAGEPA (Contador)"
  , Tuple "cagepatecnico" "CAGEPA (Técnico)"
  , Tuple "cagersauditor" "CAGE-RS (Auditor do Estado)"
  , Tuple "cagersauditortarde" "CAGE-RS (Auditor do Estado, Prova 2)"
  , Tuple "camaramaceioanalista" "Câmara de Maceió (Analista)"
  , Tuple "camaramaceioapoio" "Câmara de Maceió (Apoio Administrativo)"
  , Tuple "camaramaceioapoiolegislativo" "Câmara de Maceió (Apoio Legislativo)"
  , Tuple "camaramaceiolegislativo" "Câmara de Maceió (Analista Legislativo)"
  , Tuple "camaramaceioprocurador" "Câmara de Maceió (Procurador)"
  , Tuple "camarasalvadoradministrativo" "CM Salvador (Analista, Administrativa)"
  , Tuple "camarasalvadoradvogado" "CM Salvador (Advogado Legislativo)"
  , Tuple "camarasalvadorassistente" "CM Salvador (Assistente Legislativo)"
  , Tuple "camarasalvadorcontratos" "CM Salvador (Analista, Licitação e Contratos)"
  , Tuple "camarasalvadorcontroladoria" "CM Salvador (Analista, Controladoria)"
  , Tuple "camarasalvadordesenvolvimento" "CM Salvador (Analista, Desenvolvimento de Pessoas)"
  , Tuple "camarasalvadorlegislativo" "CM Salvador (Analista, Área Legislativa)"
  , Tuple "camarasalvadorouvidoria" "CM Salvador (Analista, Ouvidoria)"
  , Tuple "camarasalvadorpessoas" "CM Salvador (Analista, Gestão de Pessoas)"
  , Tuple "camarasalvadorqualidade" "CM Salvador (Analista, Gestão da Qualidade)"
  , Tuple "camarasalvadortaquigrafia" "CM Salvador (Analista, Taquigrafia)"
  , Tuple "camarasalvadortramitacao" "CM Salvador (Analista, Tramitação)"
  , Tuple "canaaadministrativo" "Pref. Canaã dos Carajás (Agente Administrativo)"
  , Tuple "canaaagente" "Pref. Canaã dos Carajás (Agente de Serviços, Médio)"
  , Tuple "canaacontrole" "Pref. Canaã dos Carajás (Analista de Controle Interno)"
  , Tuple "canaaenfermeiro" "Pref. Canaã dos Carajás (Enfermeiro, Conhecimentos Gerais)"
  , Tuple "canaafundamental" "Pref. Canaã dos Carajás (Agente de Serviços, Fundamental)"
  , Tuple "canaageral" "Pref. Canaã dos Carajás (Agente de Serviços Gerais)"
  , Tuple "canaapedagogo" "Pref. Canaã dos Carajás (Pedagogo, Conhecimentos Gerais)"
  , Tuple "canaaprocurador" "Pref. Canaã dos Carajás (Procurador)"
  , Tuple "canaaprofessor" "Pref. Canaã dos Carajás (Professor, Conhecimentos Gerais)"
  , Tuple "canaasaude" "Pref. Canaã dos Carajás (Farmacêutico, Conhecimentos Gerais)"
  , Tuple "canaaseguranca" "Pref. Canaã dos Carajás (Segurança Patrimonial)"
  , Tuple "canaatecnico" "Pref. Canaã dos Carajás (Agente de Serviços Técnicos)"
  , Tuple "capesestatistico" "Capes (Analista, Estatística)"
  , Tuple "caraguatatubaadvogado" "Pref. Caraguatatuba (Advogado)"
  , Tuple "caraguatatubaagente" "Pref. Caraguatatuba (Agente Administrativo)"
  , Tuple "caraguatatubaauxiliar" "Pref. Caraguatatuba (Auxiliar de Serviços Gerais)"
  , Tuple "caraguatatubacontabilidade" "Pref. Caraguatatuba (Técnico em Contabilidade)"
  , Tuple "caraguatatubacontador" "Pref. Caraguatatuba (Contador)"
  , Tuple "caraguatatubacontrolador" "Pref. Caraguatatuba (Controlador Interno)"
  , Tuple "caraguatatubafiscal" "Pref. Caraguatatuba (Fiscal Municipal)"
  , Tuple "caraguatatubamotorista" "Pref. Caraguatatuba (Motorista)"
  , Tuple "caraguatatubapeb" "Pref. Caraguatatuba (Professor, Conhecimentos Gerais)"
  , Tuple "caraguatatubaposturas" "Pref. Caraguatatuba (Fiscal de Posturas)"
  , Tuple "caraguatatubaprocurador" "Pref. Caraguatatuba (Procurador)"
  , Tuple "caraguatatubatributos" "Pref. Caraguatatuba (Fiscal de Tributos)"
  , Tuple "caruaruadministracao" "CM Caruaru (Analista, Administração)"
  , Tuple "caruarucontabilidade" "CM Caruaru (Analista, Contabilidade)"
  , Tuple "caruarudireito" "CM Caruaru (Analista, Direito)"
  , Tuple "caruarutecnico" "CM Caruaru (Técnico Legislativo)"
  , Tuple "caubradvogado" "CAU-BR (Advogado)"
  , Tuple "caubranalista" "CAU-BR (Analista Técnico)"
  , Tuple "caubrassistente" "CAU-BR (Assistente Administrativo)"
  , Tuple "caubrassistenteti" "CAU-BR (Assistente de TI)"
  , Tuple "caubrcontador" "CAU-BR (Contador)"
  , Tuple "caubrfinanceiro" "CAU-BR (Assistente Financeiro)"
  , Tuple "caubrti" "CAU-BR (Analista de TI)"
  , Tuple "caumgadvogado" "CAU-MG (Advogado)"
  , Tuple "caumgassistente" "CAU-MG (Assistente Administrativo)"
  , Tuple "caumgcontador" "CAU-MG (Contador)"
  , Tuple "caumgfiscalizacao" "CAU-MG (Assistente de Fiscalização)"
  , Tuple "cbmaloficial" "CBM-AL (Oficial)"
  , Tuple "cbmalsoldado" "CBM-AL (Soldado)"
  , Tuple "cbmamoficial" "CBM-AM (Oficial)"
  , Tuple "cbmamsoldado" "CBM-AM (Soldado)"
  , Tuple "cbmerjcadete" "CBMERJ (Cadete)"
  , Tuple "cbmpacfo" "CBM-PA (Oficial)"
  , Tuple "cbmpasoldado" "CBM-PA (Soldado)"
  , Tuple "cbmroengenheiro" "CBM-RO (Engenheiro)"
  , Tuple "cbmrooficial" "CBM-RO (Oficial)"
  , Tuple "cbmtocadete" "CBM-TO (Cadete)"
  , Tuple "cbmtopraca" "CBM-TO (Praça)"
  , Tuple "cdanalista" "Câmara dos Deputados (Analista)"
  , Tuple "cdeputadoscoff" "Câmara dos Deputados (Consultor de Orçamento)"
  , Tuple "cdeputadosconsultorarea1" "Câmara dos Deputados (Consultor, Área I)"
  , Tuple "cdeputadosconsultorarea10" "Câmara dos Deputados (Consultor, Área X)"
  , Tuple "cdeputadosconsultorarea12" "Câmara dos Deputados (Consultor, Área XII)"
  , Tuple "cdeputadosconsultorarea13" "Câmara dos Deputados (Consultor, Área XIII)"
  , Tuple "cdeputadosconsultorarea14" "Câmara dos Deputados (Consultor, Área XIV)"
  , Tuple "cdeputadosconsultorarea15" "Câmara dos Deputados (Consultor, Área XV)"
  , Tuple "cdeputadosconsultorarea16" "Câmara dos Deputados (Consultor, Área XVI)"
  , Tuple "cdeputadosconsultorarea17" "Câmara dos Deputados (Consultor, Área XVII)"
  , Tuple "cdeputadosconsultorarea19" "Câmara dos Deputados (Consultor, Área XIX)"
  , Tuple "cdeputadosconsultorarea2" "Câmara dos Deputados (Consultor, Área II)"
  , Tuple "cdeputadosconsultorarea20" "Câmara dos Deputados (Consultor, Área XX)"
  , Tuple "cdeputadosconsultorarea21" "Câmara dos Deputados (Consultor, Área XXI)"
  , Tuple "cdeputadosconsultorarea22" "Câmara dos Deputados (Consultor, Área XXII)"
  , Tuple "cdeputadosconsultorarea3" "Câmara dos Deputados (Consultor, Área III)"
  , Tuple "cdeputadosconsultorarea4" "Câmara dos Deputados (Consultor, Área IV)"
  , Tuple "cdeputadosconsultorarea5" "Câmara dos Deputados (Consultor, Área V)"
  , Tuple "cdeputadosconsultorarea7" "Câmara dos Deputados (Consultor, Área VII)"
  , Tuple "cdeputadosconsultorarea8" "Câmara dos Deputados (Consultor, Área VIII)"
  , Tuple "cdeputadosconsultorarea9" "Câmara dos Deputados (Consultor, Área IX)"
  , Tuple "cdeputadosconsultorgerais" "Câmara dos Deputados (Consultor Legislativo)"
  , Tuple "cdeputadoscontador" "Câmara dos Deputados (Contador)"
  , Tuple "cdeputadosgerais" "Câmara dos Deputados (Analista Legislativo)"
  , Tuple "cdeputadosinformatica" "Câmara dos Deputados (Informática Legislativa)"
  , Tuple "cdeputadosmaterial" "Câmara dos Deputados (Material e Patrimônio)"
  , Tuple "cdeputadossaude" "Câmara dos Deputados (Analista, Saúde e Assistência)"
  , Tuple "cdeputadostecnica" "Câmara dos Deputados (Técnico Legislativo, Específica)"
  , Tuple "cdeputadostecnicagerais" "Câmara dos Deputados (Técnico Legislativo)"
  , Tuple "cdtecnico" "Câmara dos Deputados (Técnico)"
  , Tuple "cgealanalista" "CGE-AL (Analista)"
  , Tuple "cgeceauditor" "CGE-CE (Auditor)"
  , Tuple "cgeceauditorcontrolesocial" "CGE-CE (Auditor, Controle Social)"
  , Tuple "cgeceauditorcorreicao" "CGE-CE (Auditor, Correição)"
  , Tuple "cgemaauditor" "CGE-MA (Auditor do Estado)"
  , Tuple "cgemaauditorbasicos" "CGE-MA (Auditor do Estado, Básicos)"
  , Tuple "cgepbauditor" "CGE-PB (Auditor de Contas Públicas)"
  , Tuple "cgepbgovernamental" "CGE-PB (Auditor Governamental)"
  , Tuple "cgepbobras" "CGE-PB (Auditor de Obras)"
  , Tuple "cgerjauditor" "CGE-RJ (Auditor)"
  , Tuple "cgescadministracao" "CGE-SC (Auditor, Administração)"
  , Tuple "cgescauditor" "CGE-SC (Auditor do Estado)"
  , Tuple "cgesccontabeis" "CGE-SC (Auditor, Contábeis)"
  , Tuple "cgescdireito" "CGE-SC (Auditor, Direito)"
  , Tuple "cgesceconomia" "CGE-SC (Auditor, Economia)"
  , Tuple "cgespauditor" "CGE-SP (Auditor)"
  , Tuple "cgespauditoria" "CGE-SP (Auditor, Auditoria)"
  , Tuple "cgespcontabilidade" "CGE-SP (Auditor, Contabilidade)"
  , Tuple "cgespcorreicao" "CGE-SP (Auditor, Correição)"
  , Tuple "cgespobras" "CGE-SP (Auditor, Obras)"
  , Tuple "cgmcuiabaauditor" "CGM Cuiabá (Auditor Interno)"
  , Tuple "cgmportovelhoauditor" "CGM Porto Velho (Auditor)"
  , Tuple "cgmportovelhocontador" "CGM Porto Velho (Contador)"
  , Tuple "cgmportovelhotecnico" "CGM Porto Velho (Técnico de Controle Interno)"
  , Tuple "cgmrjcontador" "CGM-RJ (Contador)"
  , Tuple "cgmrjtecnico" "CGM-RJ (Técnico de Controle Interno)"
  , Tuple "cguauditor" "CGU (Auditor Federal)"
  , Tuple "cguauditorcontabil" "CGU (Auditor, Contabilidade)"
  , Tuple "cguauditorcorreicao" "CGU (Auditor, Correição)"
  , Tuple "cgutecnico" "CGU (Técnico Federal)"
  , Tuple "cmaanalista" "CM Aracaju (Analista Administrativo)"
  , Tuple "cmaanalistalegislativo" "CM Aracaju (Analista Legislativo)"
  , Tuple "cmaassistente" "CM Aracaju (Assistente Administrativo)"
  , Tuple "cmaassistentelegislativo" "CM Aracaju (Assistente Legislativo)"
  , Tuple "cmacontador" "CM Aracaju (Contador)"
  , Tuple "cmaprocurador" "CM Aracaju (Procurador)"
  , Tuple "cmaredator" "CM Aracaju (Redator)"
  , Tuple "cmataquigrafo" "CM Aracaju (Técnico em Taquigrafia)"
  , Tuple "cmboavistaprocurador" "Câmara de Boa Vista (Procurador)"
  , Tuple "cmforadvogado" "CM Fortaleza (Advogado)"
  , Tuple "cmforagente" "CM Fortaleza (Agente Administrativo)"
  , Tuple "cmforconsultoradm" "CM Fortaleza (Consultor, Administração Pública)"
  , Tuple "cmforconsultordh" "CM Fortaleza (Consultor, Direitos Humanos)"
  , Tuple "cmforconsultorlegislativo" "CM Fortaleza (Consultor, Processo Legislativo)"
  , Tuple "cmforconsultororcamento" "CM Fortaleza (Consultor, Orçamento)"
  , Tuple "cmforcontador" "CM Fortaleza (Contador)"
  , Tuple "cmforengenheiro" "CM Fortaleza (Engenheiro Civil)"
  , Tuple "cmforgestaopessoas" "CM Fortaleza (Analista de Gestão de Pessoas)"
  , Tuple "cmforredacao" "CM Fortaleza (Analista de Redação)"
  , Tuple "cmforrevisao" "CM Fortaleza (Analista de Revisão)"
  , Tuple "cmrecifeassessor" "CM Recife (Assessor Jurídico)"
  , Tuple "cmrecifeassistente" "CM Recife (Assistente Administrativo)"
  , Tuple "cmrecifeconsultor" "CM Recife (Consultor, Administração e Tributação)"
  , Tuple "cmrecifeconsultorseg" "CM Recife (Consultor, Segurança Pública)"
  , Tuple "cmrecifecontador" "CM Recife (Contador)"
  , Tuple "cmrecifegestor" "CM Recife (Gestor de Controle Interno)"
  , Tuple "cmspadministracao" "CM São Paulo (Consultor, Administração)"
  , Tuple "cmspcontador" "CM São Paulo (Consultor, Contador)"
  , Tuple "cmspeconomia" "CM São Paulo (Consultor, Economia)"
  , Tuple "cmspprocurador" "CM São Paulo (Procurador Legislativo)"
  , Tuple "cmsprevisao" "CM São Paulo (Consultor, Registro e Revisão)"
  , Tuple "cmsptaquigrafia" "CM São Paulo (Técnico, Taquigrafia)"
  , Tuple "cmsptecnico" "CM São Paulo (Técnico Legislativo)"
  , Tuple "cmsptecnicocontabil" "CM São Paulo (Técnico, Contabilidade)"
  , Tuple "cnjanalista" "CNJ (Analista Judiciário)"
  , Tuple "cnjtecnico" "CNJ (Técnico Judiciário)"
  , Tuple "cnjtecnicoti" "CNJ (Técnico de Programação)"
  , Tuple "cnmpcontabilidade" "CNMP (Analista, Contabilidade)"
  , Tuple "cnmpgestao" "CNMP (Analista, Gestão Pública)"
  , Tuple "cnmpseguranca" "CNMP (Técnico, Segurança Institucional)"
  , Tuple "cnmptecnico" "CNMP (Técnico)"
  , Tuple "cnmpti" "CNMP (Analista de TI)"
  , Tuple "cnpqadministracao" "CNPq (Analista, Administração)"
  , Tuple "cnpqanalista" "CNPq (Analista)"
  , Tuple "cnpqcontabil" "CNPq (Analista, Contabilidade)"
  , Tuple "cnpqpessoal" "CNPq (Administração de Pessoal)"
  , Tuple "cnpqpoliticas" "CNPq (Gestão de Projetos)"
  , Tuple "codebaadministrador" "CODEBA (Analista, Administração)"
  , Tuple "codebaadvogado" "CODEBA (Analista, Advogado)"
  , Tuple "codebacontador" "CODEBA (Analista, Contador)"
  , Tuple "codebaeconomista" "CODEBA (Analista, Economista)"
  , Tuple "codebagestao" "CODEBA (Analista, Gestão Portuária)"
  , Tuple "codebaguarda" "CODEBA (Guarda Portuário)"
  , Tuple "codebatecnico" "CODEBA (Técnico Portuário)"
  , Tuple "codemigadvogado" "CODEMIG (Advogado)"
  , Tuple "codemiganalista" "CODEMIG (Analista)"
  , Tuple "codemigcontador" "CODEMIG (Contador)"
  , Tuple "codemigestrategico" "CODEMIG (Analista Estratégico)"
  , Tuple "codemigestrategicoprojetos" "CODEMIG (Analista Estratégico de Projetos)"
  , Tuple "codemignegocios" "CODEMIG (Analista de Negócios)"
  , Tuple "codemigparticipacoes" "CODEMIG (Analista de Participações)"
  , Tuple "codemigprojetos" "CODEMIG (Analista de Projetos)"
  , Tuple "codevasfadm" "Codevasf (Analista, Administração)"
  , Tuple "codevasfadministrador" "Codevasf (Analista, Administração)"
  , Tuple "codevasfassessor" "Codevasf (Assessor Jurídico)"
  , Tuple "codevasfcontabil" "Codevasf (Analista, Contabilidade)"
  , Tuple "codevasfcontador" "Codevasf (Analista, Contabilidade)"
  , Tuple "codevasfestatistico" "Codevasf (Analista, Estatística)"
  , Tuple "compesaadministrador" "COMPESA (Administrador)"
  , Tuple "compesaadvogado" "COMPESA (Advogado)"
  , Tuple "compesaagente" "COMPESA (Agente de Saneamento)"
  , Tuple "compesaanalista" "COMPESA (Analista de Gestão)"
  , Tuple "compesaanalistapessoas" "COMPESA (Analista de Gestão de Pessoas)"
  , Tuple "compesaassistente" "COMPESA (Assistente de Saneamento)"
  , Tuple "compesaassistenteti" "COMPESA (Assistente, TI)"
  , Tuple "compesacomercial" "COMPESA (Assistente Comercial)"
  , Tuple "compesacontabilidade" "COMPESA (Técnico, Contabilidade)"
  , Tuple "compesacontador" "COMPESA (Contador)"
  , Tuple "compesaeconomista" "COMPESA (Economista)"
  , Tuple "compesagestaopessoas" "COMPESA (Gestão de Pessoas)"
  , Tuple "compesatecnicocontabil" "COMPESA (Técnico em Contabilidade)"
  , Tuple "conderadministrador" "CONDER (Administrador)"
  , Tuple "conderadvogado" "CONDER (Advogado)"
  , Tuple "condercontador" "CONDER (Contador)"
  , Tuple "condertecnicoadm" "CONDER (Técnico em Administração)"
  , Tuple "condertecnicocontabil" "CONDER (Técnico em Contabilidade)"
  , Tuple "corencefiscal" "COREN-CE (Enfermeiro Fiscal)"
  , Tuple "corencetecnico" "COREN-CE (Técnico Administrativo)"
  , Tuple "corensefiscal" "COREN-SE (Enfermeiro Fiscal)"
  , Tuple "corensetecnico" "COREN-SE (Técnico Administrativo)"
  , Tuple "cpnujeadministrativo" "CPNU Justiça Eleitoral (Analista Administrativo)"
  , Tuple "cpnujecontabilidade" "CPNU Justiça Eleitoral (Analista, Contabilidade)"
  , Tuple "cpnujeestatistica" "CPNU Justiça Eleitoral (Analista, Estatística)"
  , Tuple "cpnujepolicial" "CPNU Justiça Eleitoral (Polícia Judicial)"
  , Tuple "cprmanalista" "CPRM (Analista, Administração)"
  , Tuple "cprmassistente" "CPRM (Técnico, Assistente Administrativo)"
  , Tuple "cprmcontabil" "CPRM (Analista, Contabilidade)"
  , Tuple "cprmdireito" "CPRM (Analista, Direito)"
  , Tuple "cprmpesquisador" "CPRM (Pesquisador)"
  , Tuple "cprmtecnico" "CPRM (Técnico)"
  , Tuple "ctitecnologista" "CTI Renato Archer (Tecnologista)"
  , Tuple "cuiabaadministrador" "Pref. Cuiabá (Administrador Hospitalar)"
  , Tuple "cuiabaauditor" "Pref. Cuiabá (Auditor Fiscal)"
  , Tuple "cuiabaauditortarde" "Pref. Cuiabá (Auditor Fiscal, Prova 2)"
  , Tuple "cuiabafazendaauditor" "Pref. Cuiabá (Auditor Fiscal, 2014)"
  , Tuple "cuiabafazendatributario" "Pref. Cuiabá (Auditor Fiscal, 2014, Prova 2)"
  , Tuple "cuiabasaudemedico" "Pref. Cuiabá (Médico, Conhecimentos Gerais)"
  , Tuple "cuiabasaudetecnico" "Pref. Cuiabá (Técnico de Enfermagem)"
  , Tuple "cvmanalista" "CVM (Analista)"
  , Tuple "cvmanalistagestao" "CVM (Analista, Gestão)"
  , Tuple "cvminspetor" "CVM (Inspetor)"
  , Tuple "cvminspetorcontabil" "CVM (Inspetor, Contabilidade)"
  , Tuple "dataprevadministracao" "DATAPREV (Analista, Administração e Governança)"
  , Tuple "dataprevadministrador" "DATAPREV (Analista, Administração)"
  , Tuple "dataprevadvogado" "DATAPREV (Analista, Advocacia)"
  , Tuple "dataprevauxiliar" "DATAPREV (Nível Médio)"
  , Tuple "dataprevcontabil" "DATAPREV (Analista, Contabilidade, 2026)"
  , Tuple "dataprevcontabilidade" "DATAPREV (Analista, Contabilidade, 2024)"
  , Tuple "dataprevcontador" "DATAPREV (Analista, Contabilidade)"
  , Tuple "dataprevengeletrica" "DATAPREV (Analista, Engenharia Elétrica)"
  , Tuple "dataprevengenharia" "DATAPREV (Analista, Engenharia Civil)"
  , Tuple "dataprevfinancas" "DATAPREV (Analista, Finanças)"
  , Tuple "dataprevfinanceiro" "DATAPREV (Analista, Finanças, 2026)"
  , Tuple "dataprevgovernanca" "DATAPREV (Analista, Governança)"
  , Tuple "dataprevlogistica" "DATAPREV (Analista, Logística)"
  , Tuple "dataprevnegocio" "DATAPREV (Analista, Negócio)"
  , Tuple "dataprevpessoas" "DATAPREV (Analista, Gestão de Pessoas)"
  , Tuple "dataprevseguranca" "DATAPREV (Analista, Segurança do Trabalho)"
  , Tuple "depen" "DEPEN"
  , Tuple "depenagente" "DEPEN (Agente)"
  , Tuple "depencfp" "DEPEN (Curso de Formação, 1ª prova)"
  , Tuple "depencfp2" "DEPEN (Curso de Formação, 2ª prova)"
  , Tuple "depenespecialista" "DEPEN (Especialista)"
  , Tuple "depenespecialista2" "DEPEN (Especialista em Execução Penal)"
  , Tuple "depentecnico" "DEPEN (Técnico)"
  , Tuple "dnitanalista" "DNIT (Analista Administrativo)"
  , Tuple "dpdfadministrador" "DPDF (Analista, Administração)"
  , Tuple "dpdfanalista" "DPDF (Analista, Área Judiciária)"
  , Tuple "dpdfassistente" "DPDF (Analista, Serviço Social)"
  , Tuple "dpdfcontador" "DPDF (Analista, Contabilidade)"
  , Tuple "dpdfdefensor" "DPDF (Defensor)"
  , Tuple "dpdfeconomista" "DPDF (Analista, Economia)"
  , Tuple "dpdfinformatica" "DPDF (Analista, Informática)"
  , Tuple "dpdfpsicologo" "DPDF (Analista, Psicologia)"
  , Tuple "dpeacdefensor" "DPE-AC (Defensor)"
  , Tuple "dpealdefensor" "DPE-AL (Defensor)"
  , Tuple "dpepadefensor" "DPE-PA (Defensor)"
  , Tuple "dpepedefensor" "DPE-PE (Defensor)"
  , Tuple "dperjdefensor" "DPE-RJ (Defensor Público)"
  , Tuple "dperjestatistico" "DPE-RJ (Técnico Superior, Estatística)"
  , Tuple "dperjjuridico" "DPE-RJ (Técnico Superior Jurídico)"
  , Tuple "dperjtecnico" "DPE-RJ (Técnico Médio)"
  , Tuple "dperjtecnicosuperior" "DPE-RJ (Técnico Superior)"
  , Tuple "dperoadministracao" "DPE-RO (Analista, Administração)"
  , Tuple "dperoadministrador" "DPE-RO (Analista, Administração)"
  , Tuple "dperoadministrador2" "DPE-RO (Analista, Administração)"
  , Tuple "dperoassistente" "DPE-RO (Analista, Assistência Social)"
  , Tuple "dperocontabil" "DPE-RO (Analista Contábil)"
  , Tuple "dperocontador" "DPE-RO (Analista, Contabilidade)"
  , Tuple "dperodefensor" "DPE-RO (Defensor)"
  , Tuple "dperoengenheiro" "DPE-RO (Analista, Engenharia)"
  , Tuple "dperojuridico" "DPE-RO (Analista Jurídico)"
  , Tuple "dperooficial" "DPE-RO (Oficial de Diligência)"
  , Tuple "dperopsicologo" "DPE-RO (Analista, Psicologia)"
  , Tuple "dperoredacao" "DPE-RO (Analista, Redação)"
  , Tuple "dperotecnicoadm" "DPE-RO (Técnico Administrativo)"
  , Tuple "dperotecnicocontabil" "DPE-RO (Técnico, Contabilidade)"
  , Tuple "dperotecnicocontabil2" "DPE-RO (Técnico, Contabilidade)"
  , Tuple "dperotecnicoinformatica" "DPE-RO (Técnico, Informática)"
  , Tuple "dpersadministracao" "DPE-RS (Analista Administrativo)"
  , Tuple "dpersanalista" "DPE-RS (Analista Jurídico)"
  , Tuple "dperscontador" "DPE-RS (Analista Contábil)"
  , Tuple "dperstecnico" "DPE-RS (Técnico)"
  , Tuple "dpetodefensor" "DPE-TO (Defensor)"
  , Tuple "dpgemsdefensor" "DPE-MS (Defensor Público)"
  , Tuple "dpgerjadministrador" "DPE-RJ (Técnico Superior, Administração)"
  , Tuple "dpgerjcontador" "DPE-RJ (Técnico Superior, Contábeis)"
  , Tuple "dpgerjdefensor" "DPE-RJ (Defensor Público)"
  , Tuple "dpgerjestatistico" "DPE-RJ (Técnico Superior, Estatística)"
  , Tuple "dpgerjjuridico" "DPE-RJ (Técnico Superior Jurídico)"
  , Tuple "dpgerjtecnico" "DPE-RJ (Técnico Médio)"
  , Tuple "dpmtadministrador" "DPE-MT (Analista Administrador)"
  , Tuple "dpmtadvogado" "DPE-MT (Analista Advogado)"
  , Tuple "dpmtassistente" "DPE-MT (Assistente Administrativo)"
  , Tuple "dpmtcontador" "DPE-MT (Analista Contador)"
  , Tuple "dpmtgabinete" "DPE-MT (Assistente de Gabinete)"
  , Tuple "dpuagente" "DPU (Agente Administrativo)"
  , Tuple "dpuanalista" "DPU (Analista Administrativo)"
  , Tuple "dpucontador" "DPU (Contador)"
  , Tuple "dpupsicologo" "DPU (Psicólogo)"
  , Tuple "dputecnicoeducacional" "DPU (Técnico em Assuntos Educacionais)"
  , Tuple "ebserhadvogado" "EBSERH (Advogado)"
  , Tuple "ebserhanalistageral" "EBSERH (Analista Administrativo)"
  , Tuple "ebserhassistencial" "EBSERH (Área Assistencial, Superior)"
  , Tuple "ebserhassistente" "EBSERH (Assistente Administrativo)"
  , Tuple "ebserhcontador" "EBSERH (Analista, Contabilidade)"
  , Tuple "ebserheconomia" "EBSERH (Analista, Economia e Estatística)"
  , Tuple "ebserhgestao" "EBSERH (Analista Administrativo)"
  , Tuple "ebserhgestaohospitalar" "EBSERH (Analista, Gestão Hospitalar)"
  , Tuple "ebserhmedico" "EBSERH (Médico, Conhecimentos Básicos)"
  , Tuple "ebserhmedico2" "EBSERH (Médico, 2026)"
  , Tuple "ebserhtecnicocontabil" "EBSERH (Técnico, Contabilidade)"
  , Tuple "ebserhtecnicosaude" "EBSERH (Área Assistencial, Técnico)"
  , Tuple "ebserhtecnologo" "EBSERH (Tecnólogo em Gestão Pública)"
  , Tuple "emapadministrativo" "EMAP (Administrativo)"
  , Tuple "emapassistente" "EMAP (Assistente)"
  , Tuple "emapfinanceiro" "EMAP (Financeiro)"
  , Tuple "emapjuridico" "EMAP (Jurídico)"
  , Tuple "embrapaanalista" "Embrapa (Analista)"
  , Tuple "embrapaanalista2" "Embrapa (Analista)"
  , Tuple "embrapaassistente" "Embrapa (Assistente)"
  , Tuple "embrapapesquisador" "Embrapa (Pesquisador)"
  , Tuple "embrapatecnico" "Embrapa (Técnico)"
  , Tuple "emprelanalista" "Emprel (Analista de Infraestrutura)"
  , Tuple "emprelsistemas" "Emprel (Analista de Sistemas)"
  , Tuple "enamjuiz" "ENAM (Magistratura)"
  , Tuple "enamjuizreaplicacao" "ENAM (Magistratura, Reaplicação)"
  , Tuple "epeadministracao" "EPE (Analista, Administração)"
  , Tuple "epeadvogado" "EPE (Advogado)"
  , Tuple "epecontabilidade" "EPE (Analista, Contabilidade)"
  , Tuple "epegovernanca" "EPE (Analista, Governança Corporativa)"
  , Tuple "epepesquisa" "EPE (Analista de Pesquisa Energética)"
  , Tuple "eperh" "EPE (Analista, Recursos Humanos)"
  , Tuple "fbnassistente" "Biblioteca Nacional (Assistente Administrativo)"
  , Tuple "fbnassistentetarde" "Biblioteca Nacional (Assistente Administrativo, Prova 2)"
  , Tuple "fbntecnico" "Biblioteca Nacional (Assistente Técnico)"
  , Tuple "fhemigadministrador" "FHEMIG (Analista, Administrador)"
  , Tuple "fhemigauxiliar" "FHEMIG (Auxiliar Administrativo)"
  , Tuple "fhemigcontador" "FHEMIG (Analista, Contador)"
  , Tuple "fhemigdireito" "FHEMIG (Analista, Direito)"
  , Tuple "finepcredito" "FINEP (Crédito)"
  , Tuple "finepgestao" "FINEP (Gestão)"
  , Tuple "finepjuridico" "FINEP (Jurídico)"
  , Tuple "fndeespecialista" "FNDE (Especialista)"
  , Tuple "fndeespecialistaespecificos" "FNDE (Especialista)"
  , Tuple "fpsadvogado" "Fundação Pró-Sangue (Advogado)"
  , Tuple "fpsanalista" "Fundação Pró-Sangue (Analista Administrativo)"
  , Tuple "fpsauditor" "Fundação Pró-Sangue (Auditor)"
  , Tuple "fpsauxiliar" "Fundação Pró-Sangue (Auxiliar Administrativo)"
  , Tuple "fpsservicosgerais" "Fundação Pró-Sangue (Auxiliar de Serviços Gerais)"
  , Tuple "fub18administrador" "FUB (Administrador)"
  , Tuple "fub18assistente" "FUB (Assistente em Administração)"
  , Tuple "fub18tecnicocontabil" "FUB (Técnico, Contabilidade)"
  , Tuple "fubadministracao" "FUB (Administração)"
  , Tuple "fubadministrador" "FUB (Administrador)"
  , Tuple "fubassistente" "FUB (Assistente)"
  , Tuple "fubauditor" "FUB (Auditor)"
  , Tuple "fubauxiliar" "FUB (Auxiliar)"
  , Tuple "fubcontador" "FUB (Contador)"
  , Tuple "fubestatistico" "FUB (Estatístico)"
  , Tuple "fubmedio" "FUB (Nível Médio)"
  , Tuple "fubmusico" "FUB (Músico)"
  , Tuple "fubsuperior" "FUB (Nível Superior)"
  , Tuple "fubsuperior2" "FUB (Nível Superior)"
  , Tuple "fubtecnico" "FUB (Técnico)"
  , Tuple "fubtecnicocontabil" "FUB (Técnico em Contabilidade)"
  , Tuple "fubtecnicoti" "FUB (Técnico de TI)"
  , Tuple "funarteassistenteadm" "FUNARTE (Nível Médio)"
  , Tuple "funarteplanejamento" "FUNARTE (Administração e Planejamento)"
  , Tuple "funprespatuaria" "Funpresp-Exe (Atuária)"
  , Tuple "funprespcomercial" "Funpresp-Exe (Comercial)"
  , Tuple "funprespcontabil" "Funpresp-Exe (Contabilidade)"
  , Tuple "funprespestatistica" "Funpresp-Exe (Estatística)"
  , Tuple "funprespexeatuaria" "Funpresp-Exe (Analista, Atuária)"
  , Tuple "funprespexeauditoria" "Funpresp-Exe (Analista, Auditoria)"
  , Tuple "funprespexecomercial" "Funpresp-Exe (Analista, Comercial)"
  , Tuple "funprespexecontabil" "Funpresp-Exe (Analista, Contábil)"
  , Tuple "funprespexeinvestimentos" "Funpresp-Exe (Analista, Investimentos)"
  , Tuple "funprespexeprevidencia" "Funpresp-Exe (Analista, Previdência)"
  , Tuple "funprespinvestimentos" "Funpresp-Exe (Investimentos)"
  , Tuple "funprespjudadvogado" "Funpresp-Jud (Advogado)"
  , Tuple "funprespjudanalista" "Funpresp-Jud (Analista, Seguridade)"
  , Tuple "funprespjudassistente" "Funpresp-Jud (Assistente)"
  , Tuple "funprespjudauditoria" "Funpresp-Jud (Auditoria)"
  , Tuple "funprespjudcontabil" "Funpresp-Jud (Contabilidade)"
  , Tuple "funprespjudcontabilidade" "Funpresp-Jud (Contabilidade)"
  , Tuple "funprespjudcontador" "Funpresp-Jud (Contador)"
  , Tuple "funprespjuddireito" "Funpresp-Jud (Direito)"
  , Tuple "funprespjudgestao" "Funpresp-Jud (Gestão)"
  , Tuple "funprespjudinvestimentos" "Funpresp-Jud (Investimentos)"
  , Tuple "funprespjuridico" "Funpresp-Exe (Analista Jurídico)"
  , Tuple "funprespprevidencia" "Funpresp-Exe (Previdência)"
  , Tuple "gestorsegurancario" "Pref. Rio de Janeiro (Gestor de Segurança)"
  , Tuple "ibamaadministrativo" "IBAMA (Analista Administrativo)"
  , Tuple "ibamaambiental" "IBAMA (Analista Ambiental)"
  , Tuple "ibamatecnico" "IBAMA (Técnico Ambiental)"
  , Tuple "ibgeanalista" "IBGE (Analista, Auditoria)"
  , Tuple "ibgedesenvolvimento" "IBGE (Analista, Desenvolvimento de Pessoas)"
  , Tuple "ibgedisciplinar" "IBGE (Analista, Processos Disciplinares)"
  , Tuple "ibgeeducacao" "IBGE (Analista, Educação Corporativa)"
  , Tuple "ibgeestatistica" "IBGE (Tecnologista, Estatística)"
  , Tuple "ibgegestao" "IBGE (Analista, Planejamento e Gestão)"
  , Tuple "ibgelogistica" "IBGE (Analista, Logística)"
  , Tuple "ibgeorcamento" "IBGE (Analista, Orçamento)"
  , Tuple "ibgepessoal" "IBGE (Analista, Administração de Pessoal)"
  , Tuple "ibgeprojetos" "IBGE (Analista, Projetos)"
  , Tuple "ibgetecnico" "IBGE (Técnico em Informações)"
  , Tuple "icmbioambiental" "ICMBio (Analista Ambiental)"
  , Tuple "icmbioanalista" "ICMBio (Analista)"
  , Tuple "icmbiotecnico" "ICMBio (Técnico Ambiental)"
  , Tuple "iffadministrador" "IFF (Administrador)"
  , Tuple "iffassistente" "IFF (Assistente de Aluno)"
  , Tuple "iffauxiliar" "IFF (Auxiliar em Administração)"
  , Tuple "ihbdfsuperior" "IHB-DF (Nível Superior)"
  , Tuple "ihbdftecnico" "IHB-DF (Técnico)"
  , Tuple "ineaadvogado" "INEA-RJ (Advogado)"
  , Tuple "ineacontador" "INEA-RJ (Contador)"
  , Tuple "ineaestatistico" "INEA-RJ (Estatístico)"
  , Tuple "ineatecnico" "INEA-RJ (Técnico Administrativo)"
  , Tuple "infrasaadministrador" "Infra S.A. (Administrador)"
  , Tuple "infrasaanalista" "Infra S.A. (Analista)"
  , Tuple "infrasacontador" "Infra S.A. (Contador)"
  , Tuple "infrasaeconomista" "Infra S.A. (Economista)"
  , Tuple "inoversasuladmprojetos" "InoversaSul (Analista de Projetos Administrativos)"
  , Tuple "inoversasulanalista" "InoversaSul (Analista, Comunicação)"
  , Tuple "inoversasulapoio" "InoversaSul (Auxiliar de Apoio)"
  , Tuple "inoversasulcomprador" "InoversaSul (Comprador)"
  , Tuple "inoversasulpatrimonio" "InoversaSul (Analista de Patrimônio)"
  , Tuple "inoversasulplanejamento" "InoversaSul (Analista de Planejamento)"
  , Tuple "inoversasulprofessor" "InoversaSul (Professor)"
  , Tuple "inoversasulprojetos" "InoversaSul (Analista de Projetos)"
  , Tuple "inoversasulsecretaria" "InoversaSul (Secretária Administrativa)"
  , Tuple "inpianalista" "INPI (Analista)"
  , Tuple "inpianalistaadm" "INPI (Analista Administrativo)"
  , Tuple "inpianalistacontabil" "INPI (Analista Contábil)"
  , Tuple "inpianalistaeconomia" "INPI (Analista de Economia)"
  , Tuple "inpitecnologista" "INPI (Tecnologista)"
  , Tuple "insapesquisador" "INSA (Pesquisador)"
  , Tuple "insstecnicocf" "INSS (Técnico, Curso de Formação)"
  , Tuple "insstecnicoguarulhos" "INSS (Técnico, GEX Guarulhos)"
  , Tuple "ipaamadministracao" "IPAAM (Administração)"
  , Tuple "ipaamassistente" "IPAAM (Assistente)"
  , Tuple "ipaamdireito" "IPAAM (Direito)"
  , Tuple "iphananalista" "IPHAN (Analista)"
  , Tuple "iphantecnico" "IPHAN (Técnico)"
  , Tuple "irbrdiplomata" "IRBr (Diplomata)"
  , Tuple "itaipuadministrador" "Itaipu (Administrador)"
  , Tuple "itaipuadministrativo" "Itaipu (Técnico Administrativo)"
  , Tuple "itaipuadvogado" "Itaipu (Advogado)"
  , Tuple "itaipucontador" "Itaipu (Contador)"
  , Tuple "itaipuseguranca" "Itaipu (Agente de Segurança)"
  , Tuple "jaboataoprofessori" "Pref. Jaboatão (Professor I, Conhecimentos Gerais)"
  , Tuple "jaboataoprofessorii" "Pref. Jaboatão (Professor II, Português)"
  , Tuple "macaeanalista" "Pref. Macaé (Analista de Gestão Governamental)"
  , Tuple "macaeassistentesocial" "Pref. Macaé (Assistente Social, Conhecimentos Gerais)"
  , Tuple "macaeauditorfiscal" "Pref. Macaé (Auditor Fiscal)"
  , Tuple "macaeauxiliar" "Pref. Macaé (Auxiliar Escolar)"
  , Tuple "macaecontador" "Pref. Macaé (Contador)"
  , Tuple "macaecontrole" "Pref. Macaé (Auditor de Controle Interno)"
  , Tuple "macaedentista" "Pref. Macaé (Nível Superior)"
  , Tuple "macaemedico" "Pref. Macaé (Médico, Conhecimentos Gerais)"
  , Tuple "macaeprev" "MacaéPrev (Analista Previdenciário)"
  , Tuple "macaeprevadm" "MacaéPrev (Analista, Administração)"
  , Tuple "macaeprevarquivo" "MacaéPrev (Assistente, Arquivo)"
  , Tuple "macaeprevassistente" "MacaéPrev (Assistente Previdenciário)"
  , Tuple "macaeprevatuaria" "MacaéPrev (Analista, Atuária)"
  , Tuple "macaeprevauditoria" "MacaéPrev (Analista, Auditoria)"
  , Tuple "macaeprevcontabil" "MacaéPrev (Analista, Contabilidade)"
  , Tuple "macaeprevdireito" "MacaéPrev (Analista, Direito)"
  , Tuple "macaepreveconomia" "MacaéPrev (Analista, Economia)"
  , Tuple "macaeprevinformatica" "MacaéPrev (Assistente, Informática)"
  , Tuple "macaeprevouvidoria" "MacaéPrev (Analista, Ouvidoria)"
  , Tuple "macaeprocurador" "Pref. Macaé (Procurador)"
  , Tuple "macaeprofessor" "Pref. Macaé (Professor A, Conhecimentos Gerais)"
  , Tuple "macaeprofessorc" "Pref. Macaé (Professor C, Conhecimentos Gerais)"
  , Tuple "macaetecnico" "Pref. Macaé (Nível Médio)"
  , Tuple "maringaanalista" "Pref. Maringá (Analista Municipal)"
  , Tuple "maringaauditor" "Pref. Maringá (Auditor Tributário)"
  , Tuple "maringacontador" "Pref. Maringá (Contador)"
  , Tuple "maringaprocurador" "Pref. Maringá (Procurador)"
  , Tuple "maringapsf" "Pref. Maringá (Médico PSF)"
  , Tuple "maringasuperior" "Pref. Maringá (Nível Superior)"
  , Tuple "mectecnico" "MEC (Técnico)"
  , Tuple "mmaanalista" "MMA (Analista Ambiental)"
  , Tuple "mmeadministrador" "MME (Administrador)"
  , Tuple "mpacpromotor" "MPE-AC (Promotor)"
  , Tuple "mpalanalista" "MP-AL (Analista, Gestão Pública)"
  , Tuple "mpalanalistajuridico" "MP-AL (Analista, Jurídica)"
  , Tuple "mpalauditor" "MP-AL (Auditor)"
  , Tuple "mpalcontador" "MP-AL (Contador)"
  , Tuple "mpaltecnico" "MP-AL (Técnico)"
  , Tuple "mpaltecnicoti" "MP-AL (Técnico, TI)"
  , Tuple "mpampromotor" "MPE-AM (Promotor)"
  , Tuple "mpapanalista" "MP-AP (Analista)"
  , Tuple "mpappromotor" "MP-AP (Promotor)"
  , Tuple "mpaptecnico" "MP-AP (Técnico)"
  , Tuple "mpbaanalista" "MP-BA (Analista Técnico)"
  , Tuple "mpbaassistente" "MP-BA (Assistente Técnico-Administrativo)"
  , Tuple "mpbaestatistico" "MP-BA (Analista, Estatística)"
  , Tuple "mpbaletras" "MP-BA (Analista, Letras)"
  , Tuple "mpbapromotor" "MP-BA (Promotor)"
  , Tuple "mpceanalista" "MP-CE (Analista)"
  , Tuple "mpceanalistaadm" "MP-CE (Analista, Administração)"
  , Tuple "mpceanalistacontabil" "MP-CE (Analista, Contabilidade)"
  , Tuple "mpcecontabil" "MP-CE (Analista, Contábeis)"
  , Tuple "mpceengenharia" "MP-CE (Analista, Engenharia Civil)"
  , Tuple "mpcepromotor" "MP-CE (Promotor)"
  , Tuple "mpcetecnico2" "MP-CE (Técnico)"
  , Tuple "mpcmpasubprocurador" "MPCM-PA (Subprocurador)"
  , Tuple "mpcpaadministrador" "MPC-PA (Analista, Administração)"
  , Tuple "mpcpaassistente" "MPC-PA (Assistente de Controle Externo)"
  , Tuple "mpcpacontrole" "MPC-PA (Analista, Controle Externo)"
  , Tuple "mpcpaprocurador" "MPC-PA (Procurador)"
  , Tuple "mpcscanalista" "MPC-SC (Analista de Contas Públicas)"
  , Tuple "mpcscprocurador" "MPC-SC (Procurador)"
  , Tuple "mpcsctecnico" "MPC-SC (Técnico Administrativo)"
  , Tuple "mpcsctecnicocontas" "MPC-SC (Técnico em Contas Públicas)"
  , Tuple "mpesadministrador" "MP-ES (Administrador)"
  , Tuple "mpesagente" "MP-ES (Agente de Apoio)"
  , Tuple "mpesatuarial" "MP-ES (Atuarial)"
  , Tuple "mpescontador" "MP-ES (Contador)"
  , Tuple "mpeseconomista" "MP-ES (Economista)"
  , Tuple "mpesestatistico" "MP-ES (Estatístico)"
  , Tuple "mpesinovacao" "MP-ES (Inovação)"
  , Tuple "mpespromotor" "MP-ES (Promotor)"
  , Tuple "mpgoanalistacontabil" "MP-GO (Analista Contábil)"
  , Tuple "mpgoanalistajuridico" "MP-GO (Analista Jurídico)"
  , Tuple "mpgoassistente" "MP-GO (Assistente Administrativo)"
  , Tuple "mpgoinformatica" "MP-GO (Analista, Informática)"
  , Tuple "mpgopromotor" "MP-GO (Promotor)"
  , Tuple "mpgosecretario" "MP-GO (Secretário Assistente)"
  , Tuple "mpmsanalista" "MP-MS (Analista, Administração)"
  , Tuple "mpmscontador" "MP-MS (Analista, Contabilidade)"
  , Tuple "mpmsdireito" "MP-MS (Analista, Direito)"
  , Tuple "mpmsmotorista" "MP-MS (Motorista)"
  , Tuple "mpmstecnico" "MP-MS (Técnico, Contabilidade)"
  , Tuple "mpmstecnicoadm" "MP-MS (Técnico Administrativo)"
  , Tuple "mpmstecnicoii" "MP-MS (Técnico II Administrativo)"
  , Tuple "mpmtpromotor" "MP-MT (Promotor)"
  , Tuple "mpodesenvolvimento" "MPO (Analista, Desenvolvimento Institucional)"
  , Tuple "mpogeral" "MPO (Analista de Planejamento)"
  , Tuple "mppapromotor" "MP-PA (Promotor)"
  , Tuple "mppianalista" "MP-PI (Analista)"
  , Tuple "mppiprocessual" "MP-PI (Analista Processual)"
  , Tuple "mppipromotor" "MP-PI (Promotor)"
  , Tuple "mppitecnico" "MP-PI (Técnico)"
  , Tuple "mprjanalista" "MP-RJ (Analista Administrativo)"
  , Tuple "mprjnotificacao" "MP-RJ (Técnico de Notificação)"
  , Tuple "mprjoficial" "MP-RJ (Oficial do Ministério Público)"
  , Tuple "mprjprocessual" "MP-RJ (Analista Processual)"
  , Tuple "mprjpromotor" "MP-RJ (Promotor)"
  , Tuple "mprjtecnico" "MP-RJ (Técnico Administrativo)"
  , Tuple "mproauditoria" "MPE-RO (Analista, Auditoria)"
  , Tuple "mprojornalismo" "MPE-RO (Analista, Jornalismo)"
  , Tuple "mprrpromotor" "MP-RR (Promotor)"
  , Tuple "mpscadministracao" "MP-SC (Analista, Administração)"
  , Tuple "mpscanalista" "MP-SC (Analista)"
  , Tuple "mpscauxiliar" "MP-SC (Auxiliar)"
  , Tuple "mpsccontabilidade" "MP-SC (Analista, Contabilidade)"
  , Tuple "mpscpromotor" "MP-SC (Promotor)"
  , Tuple "mpscpromotorp2" "MP-SC (Promotor, P2)"
  , Tuple "mpscpromotortarde" "MP-SC (Promotor, P2)"
  , Tuple "mpsepromotor" "MP-SE (Promotor)"
  , Tuple "mpspanalista" "MP-SP (Analista de Promotoria)"
  , Tuple "mpspoficial" "MP-SP (Oficial de Promotoria)"
  , Tuple "mptocontabeis" "MP-TO (Analista, Contábeis)"
  , Tuple "mptoletras" "MP-TO (Analista, Letras)"
  , Tuple "mptopromotor" "MPE-TO (Promotor)"
  , Tuple "mptotecnicocontabil" "MP-TO (Técnico, Contabilidade)"
  , Tuple "mpu" "MPU"
  , Tuple "mpuanalista" "MPU (Analista)"
  , Tuple "mpuanalistafinancas" "MPU (Analista, Finanças)"
  , Tuple "mpuanalistageral" "MPU (Analista)"
  , Tuple "mpuatuarial" "MPU (Analista, Atuarial)"
  , Tuple "mpudireito" "MPU (Analista, Direito)"
  , Tuple "mpueconomia" "MPU (Perito em Economia)"
  , Tuple "mpuperito" "MPU (Perito em Contabilidade)"
  , Tuple "mpupolicia" "MPU (Polícia Institucional)"
  , Tuple "mputecnico" "MPU (Técnico)"
  , Tuple "mputecnicoadm" "MPU (Técnico Administrativo)"
  , Tuple "mreoficial" "MRE (Oficial de Chancelaria)"
  , Tuple "mteauditor" "MTE (Auditor-Fiscal do Trabalho)"
  , Tuple "navbrasilpedagogo" "NAV Brasil (Nível Superior)"
  , Tuple "niteroiagente" "SMF Niterói (Agente Fazendário)"
  , Tuple "niteroiarquiteto" "Pref. Niterói (Nível Superior, Conhecimentos Gerais)"
  , Tuple "niteroicontador" "SMF Niterói (Contador)"
  , Tuple "niteroicontrole" "CGM Niterói (Auditor de Controle Interno)"
  , Tuple "niteroidireito" "CGM Niterói (Auditor, Direito)"
  , Tuple "niteroifiscal" "SMF Niterói (Fiscal de Tributos)"
  , Tuple "niteroigestao" "Pref. Niterói (Gestor Governamental)"
  , Tuple "niteroiposturas" "SMF Niterói (Fiscal de Posturas)"
  , Tuple "nittransadministrador" "NITTRANS (Administrador)"
  , Tuple "nittransadvogado" "NITTRANS (Advogado)"
  , Tuple "nittransagente" "NITTRANS (Agente de Trânsito)"
  , Tuple "nittransassistente" "NITTRANS (Assistente Administrativo)"
  , Tuple "nittranscontador" "NITTRANS (Contador)"
  , Tuple "novaiguacuanalista" "Pref. Nova Iguaçu (Analista Tributário)"
  , Tuple "novaiguacuauditor" "Pref. Nova Iguaçu (Auditor Fiscal)"
  , Tuple "novaiguacucontador" "Pref. Nova Iguaçu (Contador)"
  , Tuple "osascoagentefunerario" "Pref. Osasco (Agente Funerário)"
  , Tuple "osascoagentetransito" "Pref. Osasco (Agente de Trânsito)"
  , Tuple "osascoajudante" "Pref. Osasco (Ajudante Geral)"
  , Tuple "osascoanalistarh" "Pref. Osasco (Analista de RH)"
  , Tuple "osascoanestesista" "Pref. Osasco (Médico, Conhecimentos Gerais)"
  , Tuple "osascoatendente" "Pref. Osasco (Atendente)"
  , Tuple "osascoauxiliarcopa" "Pref. Osasco (Auxiliar de Copa e Cozinha)"
  , Tuple "osascoauxiliarservicos" "Pref. Osasco (Auxiliar de Serviços Gerais)"
  , Tuple "osascobibliotecario" "Pref. Osasco (Bibliotecário)"
  , Tuple "osascocardiologista" "Pref. Osasco (Médico Diarista, Raciocínio Lógico)"
  , Tuple "osascocarpinteiro" "Pref. Osasco (Nível Fundamental, Ofícios)"
  , Tuple "osascodefesacivil" "Pref. Osasco (Agente de Defesa Civil)"
  , Tuple "osascoenfermeiroobstetrico" "Pref. Osasco (Enfermeiro, Conhecimentos Gerais)"
  , Tuple "osascofiscalposturas" "Pref. Osasco (Agente Fiscal de Posturas)"
  , Tuple "osascofiscaltributario" "Pref. Osasco (Fiscal Tributário)"
  , Tuple "osascoguardacivil" "Pref. Osasco (Guarda Civil Municipal)"
  , Tuple "osascomotoristaambulancia" "Pref. Osasco (Motorista de Ambulância)"
  , Tuple "osascomotoristafuneraria" "Pref. Osasco (Motorista de Funerária)"
  , Tuple "osascomotoristaleves" "Pref. Osasco (Motorista, Veículos Leves)"
  , Tuple "osascomotoristapesados" "Pref. Osasco (Motorista, Veículos Pesados)"
  , Tuple "osascooficialadm" "Pref. Osasco (Oficial Administrativo)"
  , Tuple "osascooficialescola" "Pref. Osasco (Oficial de Escola)"
  , Tuple "osascoprofessorauditiva" "Pref. Osasco (Professor PEB II, Português)"
  , Tuple "osascoprofessorpdi" "Pref. Osasco (Professor PDI, Português)"
  , Tuple "osascoprofessorpebi" "Pref. Osasco (Professor PEB I, Português)"
  , Tuple "osascotecnicoenfermagem" "Pref. Osasco (Técnico de Enfermagem, Conhecimentos Gerais)"
  , Tuple "osascovigia" "Pref. Osasco (Vigia)"
  , Tuple "pauliniaagente" "Pref. Paulínia (Agente de Administração)"
  , Tuple "pauliniacontador" "Pref. Paulínia (Contador)"
  , Tuple "pauliniadiretor" "Pref. Paulínia (Diretor Escolar)"
  , Tuple "pauliniafiscal" "Pref. Paulínia (Agente de Fiscalização)"
  , Tuple "pauliniaguarda" "Pref. Paulínia (Guarda Municipal)"
  , Tuple "pauliniaprocurador" "Pref. Paulínia (Procurador)"
  , Tuple "pbhagente" "Pref. Belo Horizonte (Agente Executivo)"
  , Tuple "pbhanalistaadm" "Pref. Belo Horizonte (Analista de Gestão, Administração)"
  , Tuple "pbhanalistacontabil" "Pref. Belo Horizonte (Analista de Gestão, Contábeis)"
  , Tuple "pbhanalistaeconomia" "Pref. Belo Horizonte (Analista de Gestão, Economia)"
  , Tuple "pbhauditor" "Pref. Belo Horizonte (Auditor Interno, Direito)"
  , Tuple "pbhauditoradm" "Pref. Belo Horizonte (Auditor Interno, Administração)"
  , Tuple "pbhengenheiro" "Pref. Belo Horizonte (Engenheiro)"
  , Tuple "pcalagente" "PC-AL (Agente)"
  , Tuple "pcalescrivao" "PC-AL (Escrivão)"
  , Tuple "pcamescrivao" "PC-AM (Escrivão)"
  , Tuple "pcaminvestigador" "PC-AM (Investigador)"
  , Tuple "pcamperito" "PC-AM (Perito Criminal)"
  , Tuple "pcdfanalista" "PC-DF (Analista)"
  , Tuple "pcdfcontador" "PC-DF (Gestor, Contador)"
  , Tuple "pcdfgestor" "PC-DF (Gestor)"
  , Tuple "pcmadelegado" "PC-MA (Delegado)"
  , Tuple "pcmainvestigador" "PC-MA (Investigador)"
  , Tuple "pcmalegista" "PC-MA (Médico Legista)"
  , Tuple "pcmaperito" "PC-MA (Perito Criminal)"
  , Tuple "pcmgdelegado" "PC-MG (Delegado)"
  , Tuple "pcmginvestigador" "PC-MG (Investigador)"
  , Tuple "pcmgmedico" "PC-MG (Médico-Legista)"
  , Tuple "pcmgperito" "PC-MG (Perito Criminal)"
  , Tuple "pcmgtpag" "PC-MG (Técnico-Assistente)"
  , Tuple "pcpbdelegado" "PC-PB (Delegado)"
  , Tuple "pcpbescrivao" "PC-PB (Escrivão)"
  , Tuple "pcpbperito" "PC-PB (Perito Oficial)"
  , Tuple "pcpbtecnico" "PC-PB (Técnico em Perícia)"
  , Tuple "pcpedelegado" "PC-PE (Delegado)"
  , Tuple "pcpeescrivao" "PC-PE (Escrivão)"
  , Tuple "pcpidelegado" "PC-PI (Delegado)"
  , Tuple "pcpragente" "PC-PR (Agente)"
  , Tuple "pcprdelegado" "PC-PR (Delegado)"
  , Tuple "pcprpapiloscopista" "PC-PR (Papiloscopista)"
  , Tuple "pcrjauxiliar" "PC-RJ (Auxiliar de Necropsia)"
  , Tuple "pcrjinspetor" "PC-RJ (Inspetor)"
  , Tuple "pcrjinvestigador" "PC-RJ (Investigador)"
  , Tuple "pcrjperito" "PC-RJ (Perito Criminal)"
  , Tuple "pcrjtecnico" "PC-RJ (Técnico de Necropsia)"
  , Tuple "pcrnagente" "PC-RN (Agente e Escrivão)"
  , Tuple "pcrndelegado" "PC-RN (Delegado)"
  , Tuple "pcscdelegado" "PC-SC (Delegado)"
  , Tuple "pcscpsicologo" "PC-SC (Psicólogo Policial)"
  , Tuple "pcseescrivao" "PC-SE (Escrivão)"
  , Tuple "petrobrasadministracao" "Petrobras (Administração)"
  , Tuple "petrobrascomercio" "Petrobras (Comércio e Suprimento)"
  , Tuple "petrobraseconomia" "Petrobras (Economia)"
  , Tuple "petrobrasmaritimo" "Petrobras (Transporte Marítimo)"
  , Tuple "petrobrassuperior" "Petrobras (Nível Superior)"
  , Tuple "petrobrassuprimento" "Petrobras (Técnico, Suprimento)"
  , Tuple "petrobrastecnico" "Petrobras (Técnico)"
  , Tuple "pfadministrador" "PF (Administrador)"
  , Tuple "pfagenteadm" "PF (Agente Administrativo)"
  , Tuple "pfcontador" "PF (Contador)"
  , Tuple "pfdelegado" "PF (Delegado)"
  , Tuple "pfescrivao" "PF (Escrivão)"
  , Tuple "pfestatistico" "PF (Estatístico)"
  , Tuple "pfpapiloscopista" "PF (Papiloscopista)"
  , Tuple "pfperito" "PF (Perito Criminal)"
  , Tuple "pgdfadministrador" "PGDF (Analista, Administração)"
  , Tuple "pgdfanalista" "PGDF (Analista Jurídico)"
  , Tuple "pgdfprocurador" "PGDF (Procurador)"
  , Tuple "pgdftecnico" "PGDF (Técnico Jurídico)"
  , Tuple "pgeacprocurador" "PGE-AC (Procurador)"
  , Tuple "pgealprocurador" "PGE-AL (Procurador)"
  , Tuple "pgeamprocurador" "PGE-AM (Procurador)"
  , Tuple "pgeceprocurador" "PGE-CE (Procurador)"
  , Tuple "pgeesprocurador" "PGE-ES (Procurador)"
  , Tuple "pgemsprocurador" "PGE-MS (Procurador)"
  , Tuple "pgepaprocurador" "PGE-PA (Procurador)"
  , Tuple "pgepbprocurador" "PGE-PB (Procurador)"
  , Tuple "pgepeanalista" "PGE-PE (Analista Administrativo)"
  , Tuple "pgepeassistente" "PGE-PE (Assistente de Procuradoria)"
  , Tuple "pgepecalculista" "PGE-PE (Calculista)"
  , Tuple "pgepegestao" "PGE-PE (Gestão Pública)"
  , Tuple "pgeperh" "PGE-PE (Recursos Humanos)"
  , Tuple "pgepiprocurador" "PGE-PI (Procurador)"
  , Tuple "pgeprprocurador" "PGE-PR (Procurador)"
  , Tuple "pgerjanalista" "PGE-RJ (Analista Processual)"
  , Tuple "pgerjcontabil" "PGE-RJ (Analista Contábil)"
  , Tuple "pgerjtecnico" "PGE-RJ (Técnico Processual)"
  , Tuple "pgernanalista" "PGE-RN (Analista Jurídico)"
  , Tuple "pgernprocurador" "PGE-RN (Procurador)"
  , Tuple "pgeroadministrador" "PGE-RO (Administrador)"
  , Tuple "pgeroanalista" "PGE-RO (Analista Processual)"
  , Tuple "pgerocontador" "PGE-RO (Contador)"
  , Tuple "pgeroprocurador" "PGE-RO (Procurador)"
  , Tuple "pgerorelacoes" "PGE-RO (Relações Públicas)"
  , Tuple "pgerotecnico" "PGE-RO (Técnico da Procuradoria)"
  , Tuple "pgerrprocurador" "PGE-RR (Procurador)"
  , Tuple "pgeseprocurador" "PGE-SE (Procurador)"
  , Tuple "pgmaracajuprocurador" "PGM Aracaju (Procurador)"
  , Tuple "pgmcuiabaprocurador" "PGM Cuiabá (Procurador)"
  , Tuple "pgmfortalezaprocurador" "PGM Fortaleza (Procurador)"
  , Tuple "pgmjpprocurador" "PGM João Pessoa (Procurador)"
  , Tuple "pgmmanausprocurador" "PGM Manaus (Procurador)"
  , Tuple "pgmmsprocurador" "PGM Campo Grande (Procurador)"
  , Tuple "pgmniteroianalista" "PGM Niterói (Analista Processual)"
  , Tuple "pgmniteroicontador" "PGM Niterói (Analista Contábil)"
  , Tuple "pgmniteroiprocurador" "PGM Niterói (Procurador)"
  , Tuple "pgmniteroitecnico" "PGM Niterói (Técnico de Procuradoria)"
  , Tuple "pgmrecifeprocurador" "PGM Recife (Procurador)"
  , Tuple "pgmrioadministrativa" "PGM Rio (Analista Administrativo)"
  , Tuple "pgmrioanalista" "PGM Rio (Analista, Direito)"
  , Tuple "pgmriogestao" "PGM Rio (Analista, Gestão)"
  , Tuple "pgmrnprocurador" "PGM Natal (Procurador)"
  , Tuple "pgmrrprocurador" "PGM Boa Vista (Procurador)"
  , Tuple "pgmspprocurador" "PGM São Paulo (Procurador)"
  , Tuple "pmacoficial" "PM-AC (Oficial)"
  , Tuple "pmacsaude" "PM-AC (Oficial de Saúde)"
  , Tuple "pmalsoldado" "PM-AL (Soldado)"
  , Tuple "pmamoficial" "PM-AM (Oficial)"
  , Tuple "pmamsaude" "PM-AM (Oficial de Saúde)"
  , Tuple "pmamsoldado" "PM-AM (Soldado)"
  , Tuple "pmbcassistente" "Prefeitura de Barra dos Coqueiros (Assistente)"
  , Tuple "pmbcauditor" "Prefeitura de Barra dos Coqueiros (Auditor Fiscal)"
  , Tuple "pmbcfiscal" "Prefeitura de Barra dos Coqueiros (Fiscal de Tributos)"
  , Tuple "pmcesoldado" "PM-CE (Soldado)"
  , Tuple "pmerjcabo" "PM-RJ (Cabo, Enfermagem)"
  , Tuple "pmerjmedico" "PM-RJ (Oficial Médico)"
  , Tuple "pmerjoficial" "PM-RJ (Oficial)"
  , Tuple "pmerjsoldado" "PMERJ (Soldado)"
  , Tuple "pmespcabo" "PM-SP (Cabo)"
  , Tuple "pmespoficial" "PM-SP (Aluno-Oficial)"
  , Tuple "pmespsoldado" "PM-SP (Soldado)"
  , Tuple "pmfadministrador" "Pref. Florianópolis (Administrador)"
  , Tuple "pmffiscal" "Pref. Florianópolis (Fiscal de Serviços Públicos)"
  , Tuple "pmmaoficial" "PM-MA (Oficial de Saúde)"
  , Tuple "pmmasoldado" "PM-MA (Soldado)"
  , Tuple "pmpaoficial" "PM-PA (Oficial)"
  , Tuple "pmpapraca" "PM-PA (Praça)"
  , Tuple "pmpboficial" "PM-PB (Oficial)"
  , Tuple "pmscoficial" "PM-SC (Oficial)"
  , Tuple "pmtocadete" "PM-TO (Cadete)"
  , Tuple "pmtoenfermagem" "PM-TO (Soldado de Saúde)"
  , Tuple "pmtomusico" "PM-TO (Músico)"
  , Tuple "pmtopraca" "PM-TO (Soldado)"
  , Tuple "pmtosoldado" "PM-TO (Soldado)"
  , Tuple "polcalpapiloscopista" "Polícia Científica-AL (Papiloscopista)"
  , Tuple "polcalperito" "Polícia Científica-AL (Perito)"
  , Tuple "polcalperitocontabil" "Polícia Científica-AL (Perito Contábil)"
  , Tuple "polcaltecnico" "Polícia Científica-AL (Técnico Forense)"
  , Tuple "politecroagente" "POLITEC-RO (Agente)"
  , Tuple "politecroperito" "POLITEC-RO (Perito)"
  , Tuple "prefandradinaprocurador" "Prefeitura de Andradina (Procurador)"
  , Tuple "prefaracajuauditor" "Prefeitura de Aracaju (Auditor de Tributos)"
  , Tuple "prefbhprocurador" "Prefeitura de Belo Horizonte (Procurador)"
  , Tuple "prefboavistaanalista" "Pref. Boa Vista (Analista, Saúde)"
  , Tuple "prefboavistaassistente" "Pref. Boa Vista (Assistente Administrativo)"
  , Tuple "prefboavistaguarda" "Prefeitura de Boa Vista (Guarda)"
  , Tuple "prefcachoeiroagente" "Prefeitura de Cachoeiro de Itapemirim (Agente)"
  , Tuple "prefcachoeiroauditor" "Prefeitura de Cachoeiro de Itapemirim (Auditor)"
  , Tuple "prefcachoeiroauxiliar" "Prefeitura de Cachoeiro de Itapemirim (Auxiliar)"
  , Tuple "prefcachoeirocontador" "Prefeitura de Cachoeiro de Itapemirim (Contador)"
  , Tuple "prefcachoeiroengenheiro" "Prefeitura de Cachoeiro de Itapemirim (Engenheiro)"
  , Tuple "prefcachoeiroguarda" "Prefeitura de Cachoeiro de Itapemirim (Guarda)"
  , Tuple "prefcachoeiroposturas" "Prefeitura de Cachoeiro de Itapemirim (Fiscal de Posturas)"
  , Tuple "prefcachoeiroprocurador" "Prefeitura de Cachoeiro de Itapemirim (Procurador)"
  , Tuple "prefcachoeiroprofessor" "Prefeitura de Cachoeiro de Itapemirim (Nível Superior)"
  , Tuple "prefcachoeirosaude" "Prefeitura de Cachoeiro de Itapemirim (Nível Superior, Saúde)"
  , Tuple "prefcachoeirotecnico" "Prefeitura de Cachoeiro de Itapemirim (Nível Médio)"
  , Tuple "prefcamacariassistente" "Prefeitura de Camaçari (Assistente)"
  , Tuple "prefcamacarimedico" "Prefeitura de Camaçari (Nível Superior, Saúde)"
  , Tuple "prefcamacariprocurador" "Prefeitura de Camaçari (Procurador)"
  , Tuple "prefcamacaritecnico" "Prefeitura de Camaçari (Técnico Fazendário)"
  , Tuple "prefestanciaadministrador" "Prefeitura de Estância (Administrador)"
  , Tuple "prefestanciacontador" "Prefeitura de Estância (Contador)"
  , Tuple "prefestanciainformatica" "Prefeitura de Estância (Técnico de Informática)"
  , Tuple "prefestanciamotorista" "Prefeitura de Estância (Motorista)"
  , Tuple "prefestanciaprofessor" "Prefeitura de Estância (Nível Superior)"
  , Tuple "prefestanciatecnico" "Prefeitura de Estância (Nível Médio)"
  , Tuple "prefjoinvilleauxiliar" "Prefeitura de Joinville (Auxiliar)"
  , Tuple "prefjoinvillematematica" "Prefeitura de Joinville (Professor de Matemática)"
  , Tuple "prefjoinvilleportugues" "Prefeitura de Joinville (Professor de Português)"
  , Tuple "prefjoinvilleprofessor" "Prefeitura de Joinville (Professor)"
  , Tuple "prefjpauditor" "CGM João Pessoa (Auditor)"
  , Tuple "prefjptecnico" "CGM João Pessoa (Técnico)"
  , Tuple "prefmossoroanalista" "Prefeitura de Mossoró (Analista)"
  , Tuple "prefmossoroanalistacontabil" "Prefeitura de Mossoró (Analista Contábil)"
  , Tuple "prefmossoroauditor" "Prefeitura de Mossoró (Auditor)"
  , Tuple "prefmossoroauditorcontabil" "Prefeitura de Mossoró (Auditor Fiscal, Contabilidade)"
  , Tuple "prefmossoroauditordireito" "Prefeitura de Mossoró (Auditor Fiscal, Direito)"
  , Tuple "prefmossoroprocurador" "Prefeitura de Mossoró (Procurador)"
  , Tuple "prefpiresrioprocurador" "Prefeitura de Pires do Rio (Procurador)"
  , Tuple "prefportoalegreanalista" "PGM Porto Alegre (Analista)"
  , Tuple "prefsaocristovaoguarda" "Prefeitura de São Cristóvão (Guarda)"
  , Tuple "prefsaocristovaoprof" "Pref. São Cristóvão (Professor)"
  , Tuple "prefsaocristovaosuperior" "Prefeitura de São Cristóvão (Nível Superior)"
  , Tuple "prefsaoluistecnico" "Prefeitura de São Luís (Nível Superior)"
  , Tuple "prefsaoluistecnicomedio" "Prefeitura de São Luís (Nível Médio)"
  , Tuple "prefsjcguarda" "Pref. São José dos Campos (Guarda Municipal)"
  , Tuple "prfformacaodois" "PRF (Curso de Formação, 2ª prova)"
  , Tuple "prfformacaoum" "PRF (Curso de Formação, 1ª prova)"
  , Tuple "procempaadvogado" "PROCEMPA (Advogado)"
  , Tuple "procempaassistente" "PROCEMPA (Técnico Administrativo)"
  , Tuple "procempacontador" "PROCEMPA (Contador)"
  , Tuple "procempafinanceiro" "PROCEMPA (Analista Financeiro)"
  , Tuple "procempalogistica" "PROCEMPA (Analista, Logística)"
  , Tuple "procemparh" "PROCEMPA (Analista, Recursos Humanos)"
  , Tuple "recifeagente" "Pref. Recife (Agente de Apoio Escolar)"
  , Tuple "recifeanalista" "Pref. Recife (Analista de Controle Interno)"
  , Tuple "recifeauditor" "Pref. Recife (Auditor do Tesouro)"
  , Tuple "recifeauditorb" "Pref. Recife (Auditor do Tesouro, Prova 2)"
  , Tuple "rfbauditor" "Receita Federal (Auditor-Fiscal)"
  , Tuple "rfbformacao" "Receita Federal (Curso de Formação)"
  , Tuple "salvadoragentefiscal" "Pref. Salvador (Agente de Fiscalização)"
  , Tuple "salvadoranalista" "Pref. Salvador (Analista)"
  , Tuple "salvadorcoordenador" "Pref. Salvador (Coordenador Pedagógico)"
  , Tuple "salvadorespecialista" "Pref. Salvador (Especialista em Políticas Públicas)"
  , Tuple "salvadorfiscal" "Pref. Salvador (Fiscal de Serviços)"
  , Tuple "salvadorguarda" "Pref. Salvador (Guarda Civil Municipal)"
  , Tuple "salvadorprofessor" "Pref. Salvador (Professor)"
  , Tuple "salvadortecnico" "Pref. Salvador (Técnico)"
  , Tuple "salvadortransito" "Pref. Salvador (Agente de Trânsito)"
  , Tuple "santoandreagente" "Pref. Santo André (Agente de Políticas Públicas)"
  , Tuple "saolourencoprofessor" "Pref. São Lourenço da Mata (Professor, Português)"
  , Tuple "saolourencoprofessormulti" "Pref. São Lourenço da Mata (Professor Multidisciplinar, Português)"
  , Tuple "sasdhassistente" "SASDH Niterói (Nível Superior, Conhecimentos Gerais)"
  , Tuple "sasdhauxiliar" "SASDH Niterói (Auxiliar Administrativo)"
  , Tuple "sdspeagente" "Polícia Civil-PE (Agente)"
  , Tuple "sdspeauxiliar" "Polícia Científica-PE (Auxiliar)"
  , Tuple "sdspedelegado" "Polícia Civil-PE (Delegado)"
  , Tuple "sdspeescrivao" "Polícia Civil-PE (Escrivão)"
  , Tuple "sdspeperito" "Polícia Científica-PE (Perito)"
  , Tuple "seadapauxiliar" "SEAD-AP (Auxiliar Técnico Pericial)"
  , Tuple "seadapcuidador" "SEAD-AP (Cuidador)"
  , Tuple "seadappedagogo" "SEAD-AP (Pedagogo)"
  , Tuple "seadapperito" "SEAD-AP (Perito Criminal)"
  , Tuple "seadapprofessor" "SEAD-AP (Professor, Português)"
  , Tuple "seadaptecnico" "SEAD-AP (Técnico Pericial)"
  , Tuple "seadaptradutor" "SEAD-AP (Tradutor de Libras)"
  , Tuple "seadseespecialista" "SEAD-SE (Gestor Governamental)"
  , Tuple "seadsemodulo1" "SEAD-SE (Curso de Formação, Módulo 1)"
  , Tuple "seadsemodulo4" "SEAD-SE (Curso de Formação, Módulo 4)"
  , Tuple "seadsemodulo5" "SEAD-SE (Curso de Formação, Módulo 5)"
  , Tuple "seapbaagente" "SEAP-BA (Agente Penitenciário)"
  , Tuple "seapprauditor" "SEAP-PR (Auditor Fiscal)"
  , Tuple "seapprauditortarde" "SEAP-PR (Auditor Fiscal, Prova 2)"
  , Tuple "seasicanalista" "SEASIC-SE (Nível Superior, Português)"
  , Tuple "secadtoprofessor" "SEDUC-TO (Professor, Conhecimentos Gerais)"
  , Tuple "secontesauditor" "SECONT-ES (Auditor)"
  , Tuple "secontescontabil" "SECONT-ES (Contabilidade)"
  , Tuple "seconteseconomista" "SECONT-ES (Economista)"
  , Tuple "secontesjuridico" "SECONT-ES (Jurídico)"
  , Tuple "seducalprofessor" "SEDUC-AL (Professor)"
  , Tuple "seducamassistente" "SEDUC-AM (Assistente Técnico)"
  , Tuple "seducamcontador" "SEDUC-AM (Contador)"
  , Tuple "seducamestatistico" "SEDUC-AM (Estatístico)"
  , Tuple "seducammerendeiro" "SEDUC-AM (Merendeiro)"
  , Tuple "seducamprofessor" "SEDUC-AM (Professor, Conhecimentos Gerais)"
  , Tuple "seecrnprofessor" "SEEC-RN (Professor, Conhecimentos Gerais)"
  , Tuple "seedfanalista" "SEE-DF (Analista, Administração)"
  , Tuple "seedfcontador" "SEE-DF (Analista, Contabilidade)"
  , Tuple "seedfdireito" "SEE-DF (Analista, Direito)"
  , Tuple "seedfmonitor" "SEE-DF (Monitor)"
  , Tuple "seedfprofessor" "SEE-DF (Professor)"
  , Tuple "seedfprofessor2" "SEE-DF (Professor, Atividades)"
  , Tuple "seedfsecretario" "SEE-DF (Secretário Escolar)"
  , Tuple "seedftecnico" "SEE-DF (Técnico, Apoio Administrativo)"
  , Tuple "seemganalista" "SEE-MG (Analista Educacional)"
  , Tuple "seemginspetor" "SEE-MG (Inspetor Escolar)"
  , Tuple "seemgprofessor" "SEE-MG (Professor, Conhecimentos Gerais)"
  , Tuple "seemgtecnico" "SEE-MG (Técnico da Educação)"
  , Tuple "seepeanalista" "SEE-PE (Analista em Gestão Educacional)"
  , Tuple "seepeassistente" "SEE-PE (Assistente Administrativo)"
  , Tuple "seepecontador" "SEE-PE (Analista, Contábeis)"
  , Tuple "seepedireito" "SEE-PE (Analista, Direito)"
  , Tuple "seepeespecial" "SEE-PE (Professor Braillista, Médio)"
  , Tuple "seepeespecialsuperior" "SEE-PE (Professor Braillista, Superior)"
  , Tuple "seepeprofessor" "SEE-PE (Professor)"
  , Tuple "seepeprofessor2" "SEE-PE (Professor, Básicos)"
  , Tuple "seepeprofissional" "SEE-PE (Professor de Educação Profissional)"
  , Tuple "sefapradministrador" "SEFA-PR (Agente Fazendário, Administrador)"
  , Tuple "sefapreconomista" "SEFA-PR (Agente Fazendário, Economista)"
  , Tuple "sefaprestatistico" "SEFA-PR (Agente Fazendário, Estatístico)"
  , Tuple "sefazaccontador" "SEFAZ-AC (Contador)"
  , Tuple "sefazacespecialista" "SEFAZ-AC (Especialista da Fazenda)"
  , Tuple "sefazactecnico" "SEFAZ-AC (Técnico da Fazenda)"
  , Tuple "sefazalauditor" "Sefaz-AL (Auditor Fiscal)"
  , Tuple "sefazalauditorfinancas" "Sefaz-AL (Auditor de Finanças)"
  , Tuple "sefazamanalistati" "SEFAZ-AM (Analista de TI)"
  , Tuple "sefazamarrecadacao" "SEFAZ-AM (Técnico de Arrecadação)"
  , Tuple "sefazamassistente" "SEFAZ-AM (Assistente Administrativo)"
  , Tuple "sefazamauditorfinancas" "SEFAZ-AM (Auditor de Finanças e Controle)"
  , Tuple "sefazamauditorfinancasp2" "SEFAZ-AM (Auditor de Finanças, Prova 2)"
  , Tuple "sefazamauditorfiscal" "SEFAZ-AM (Auditor Fiscal, Prova 1)"
  , Tuple "sefazamauditorfiscalp2" "SEFAZ-AM (Auditor Fiscal, Prova 2)"
  , Tuple "sefazamtecnico" "SEFAZ-AM (Técnico da Fazenda)"
  , Tuple "sefazamtecnicop2" "SEFAZ-AM (Técnico da Fazenda, Prova 2)"
  , Tuple "sefazbaagente" "SEFAZ-BA (Agente de Tributos)"
  , Tuple "sefazbaagenteti" "SEFAZ-BA (Agente de Tributos, TI)"
  , Tuple "sefazbaagentetrib" "SEFAZ-BA (Agente de Tributos, Tributária)"
  , Tuple "sefazceauditor" "SEFAZ-CE (Auditor Fiscal)"
  , Tuple "sefazcejuridico" "SEFAZ-CE (Auditor Fiscal Jurídico)"
  , Tuple "sefazesconsultor" "SEFAZ-ES (Consultor do Tesouro)"
  , Tuple "sefazesconsultorcontabil" "SEFAZ-ES (Consultor, Contábeis)"
  , Tuple "sefazesconsultoreconomia" "SEFAZ-ES (Consultor, Economia)"
  , Tuple "sefazmtfiscal" "SEFAZ-MT (Fiscal de Tributos)"
  , Tuple "sefazmtfiscaltarde" "SEFAZ-MT (Fiscal de Tributos, Prova 2)"
  , Tuple "sefazrjanalista" "Sefaz-RJ (Analista)"
  , Tuple "sefazrjanalistaadm" "Sefaz-RJ (Analista Administrativo)"
  , Tuple "sefazrjanalistacontabil" "Sefaz-RJ (Analista Contábil)"
  , Tuple "sefazrrauditor" "Sefaz-RR (Auditor Fiscal)"
  , Tuple "sefazrsassistente" "Sefaz-RS (Assistente)"
  , Tuple "sefazrsauditor" "Sefaz-RS (Auditor)"
  , Tuple "sefazrstecnico" "Sefaz-RS (Técnico Tributário)"
  , Tuple "sefazrstecnico2" "Sefaz-RS (Técnico Tributário)"
  , Tuple "sefazseauditormodulo2" "SEFAZ-SE (Curso de Preparação, Módulo 2)"
  , Tuple "sefazseauditormodulo3" "SEFAZ-SE (Curso de Preparação, Módulo 3)"
  , Tuple "sefinfortalezaadm" "Sefin Fortaleza (Administração)"
  , Tuple "sefinfortalezaanalista" "Sefin Fortaleza (Analista, Direito)"
  , Tuple "sefinfortalezaauditor" "Sefin Fortaleza (Auditor)"
  , Tuple "sefinfortalezacontabil" "Sefin Fortaleza (Contabilidade)"
  , Tuple "sefinfortalezaeconomia" "Sefin Fortaleza (Economia)"
  , Tuple "sefinroauditor" "SEFIN-RO (Auditor Fiscal)"
  , Tuple "sefinrocontador" "SEFIN-RO (Contador)"
  , Tuple "sefinrotecnico" "SEFIN-RO (Técnico Tributário)"
  , Tuple "sefmgauditor" "SEF-MG (Auditor Fiscal)"
  , Tuple "sefmgauditoria" "SEF-MG (Auditor Fiscal, Auditoria)"
  , Tuple "sefmgtributacao" "SEF-MG (Auditor Fiscal, Tributação)"
  , Tuple "segepmaauxiliar" "PC-MA (Auxiliar de Perícia)"
  , Tuple "segepmadelegado" "PC-MA (Delegado)"
  , Tuple "segepmaescrivao" "PC-MA (Escrivão)"
  , Tuple "segepmainvestigador" "PC-MA (Investigador)"
  , Tuple "segepmasoldado" "PM-MA (Soldado)"
  , Tuple "sejapmaagente" "SEJAP-MA (Agente Penitenciário)"
  , Tuple "semaamanalista" "SEMA-AM (Analista Ambiental)"
  , Tuple "semaamassistente" "SEMA-AM (Assistente)"
  , Tuple "semaamjuridico" "SEMA-AM (Jurídico)"
  , Tuple "semaamtecnico" "SEMA-AM (Técnico)"
  , Tuple "semadassistente" "SEMSA Manaus (Assistente Administrativo)"
  , Tuple "semadassistente30h" "SEMSA Manaus (Assistente Administrativo, 30h)"
  , Tuple "semadcondutor" "SEMSA Manaus (Condutor de Ambulância)"
  , Tuple "semadmedico" "SEMSA Manaus (Nível Superior, Conhecimentos Gerais)"
  , Tuple "semadmotolancia" "SEMSA Manaus (Condutor de Motolância)"
  , Tuple "semecportovelhoassistente" "SEMEC Porto Velho (Assistente de Arrecadação)"
  , Tuple "semecportovelhoassistentecg" "SEMEC Porto Velho (Assistente, Gerais)"
  , Tuple "semecportovelhoauditor" "SEMEC Porto Velho (Auditor Fiscal)"
  , Tuple "semecportovelhoauditorcg" "SEMEC Porto Velho (Auditor Fiscal, Gerais)"
  , Tuple "semedaracajuprofessor" "SEMED Aracaju (Professor)"
  , Tuple "semusniagente" "SEMUS Nova Iguaçu (Agente de Saúde)"
  , Tuple "semusnijuridico" "SEMUS Nova Iguaçu (Analista Jurídico)"
  , Tuple "senadoadvogado" "Senado (Advogado)"
  , Tuple "senadoanalista" "Senado (Analista Legislativo)"
  , Tuple "senadoanalistacontabil" "Senado (Analista, Contabilidade)"
  , Tuple "senadoanalistaprocesso" "Senado (Analista, Processo Legislativo)"
  , Tuple "senadoconsultorcivil" "Senado (Consultor, Civil)"
  , Tuple "senadoconsultorconstitucional" "Senado (Consultor, Constitucional)"
  , Tuple "senadoconsultordh" "Senado (Consultor, Direitos Humanos)"
  , Tuple "senadoconsultoreconomico" "Senado (Consultor, Direito Econômico)"
  , Tuple "senadoconsultorfinanceiro" "Senado (Consultor, Sistema Financeiro)"
  , Tuple "senadoconsultorpenal" "Senado (Consultor, Penal)"
  , Tuple "senadoconsultorprevidencia" "Senado (Consultor, Previdência)"
  , Tuple "senadoconsultorpronunciamentos" "Senado (Consultor, Pronunciamentos)"
  , Tuple "senadoconsultortrabalho" "Senado (Consultor, Trabalho)"
  , Tuple "senadoconsultortributario" "Senado (Consultor, Tributário)"
  , Tuple "senadopolicial" "Senado (Policial Legislativo)"
  , Tuple "senadoredacao" "Senado (Analista, Registro e Redação)"
  , Tuple "sepladdfformacaofinancas" "SEPLAD-DF (Curso de Formação, Finanças)"
  , Tuple "sepladdfformacaoplanejamento" "SEPLAD-DF (Curso de Formação, Planejamento)"
  , Tuple "sepladdfformacaoturma" "SEPLAD-DF (Curso de Formação, 2ª turma)"
  , Tuple "sepladdfplanejamento" "SEPLAD-DF (Auditor, Planejamento e Orçamento)"
  , Tuple "sepladdfplanejamentoesp" "SEPLAD-DF (Auditor, Planejamento, Especializados)"
  , Tuple "seplagalcontador" "SEPLAG-AL (Contador)"
  , Tuple "seplagalespecialista" "SEPLAG-AL (Especialista)"
  , Tuple "seplagalplanejamento" "SEPLAG-AL (Planejamento)"
  , Tuple "seplagceanalista" "SEPLAG-CE (Analista)"
  , Tuple "seplagcecontador" "SEPLAG-CE (Contador)"
  , Tuple "seplagcegovernanca" "SEPLAG-CE (Governança)"
  , Tuple "seplagcepessoas" "SEPLAG-CE (Gestão de Pessoas)"
  , Tuple "seplagceplanejamento" "SEPLAG-CE (Planejamento)"
  , Tuple "seplagniteroianalista" "SEPLAG Niterói (Analista de Políticas Públicas)"
  , Tuple "seplagniteroiauditor" "CGM Niterói (Auditor, Auditoria Governamental)"
  , Tuple "seplagniteroicontroladoria" "CGM Niterói (Auditor, Controladoria)"
  , Tuple "seplagniteroigovernanca" "SEPLAG Niterói (Curso de Formação, Semana 1)"
  , Tuple "seplagniteroiinovacao" "SEPLAG Niterói (Curso de Formação, Semana 4, Analista)"
  , Tuple "seplagniteroiintegridade" "SEPLAG Niterói (Curso de Formação, Semana 4, Auditor)"
  , Tuple "seplagniteroipoliticas" "SEPLAG Niterói (Curso de Formação, Semana 3)"
  , Tuple "seplagniteroiprocessos" "SEPLAG Niterói (Curso de Formação, Semana 2)"
  , Tuple "seplagniteroiti" "SEPLAG Niterói (Analista, Tecnologia)"
  , Tuple "seplanrranalista" "SEPLAN-RR (Analista)"
  , Tuple "seplanrranalistati" "SEPLAN-RR (Analista de TI)"
  , Tuple "sepogroanalista" "SEPOG-RO (Analista de Planejamento e Finanças)"
  , Tuple "sepogroespecialista" "SEPOG-RO (Especialista em Políticas Públicas)"
  , Tuple "sepogroformacaoanalista" "SEPOG-RO (Curso de Formação, Analista)"
  , Tuple "sepogroformacaoanalistati" "SEPOG-RO (Curso de Formação, Analista de TI)"
  , Tuple "sepogroformacaoespecialista" "SEPOG-RO (Curso de Formação, Especialista)"
  , Tuple "sepogroformacaotecnico" "SEPOG-RO (Curso de Formação, Técnico)"
  , Tuple "sepogroformacaotecnicoti" "SEPOG-RO (Curso de Formação, Técnico de TI)"
  , Tuple "sepogrotecnico" "SEPOG-RO (Técnico em Políticas Públicas)"
  , Tuple "sepogrotecnicoti" "SEPOG-RO (Técnico em TI)"
  , Tuple "serespeagente" "SERES-PE (Agente)"
  , Tuple "serproanalista" "Serpro (Analista)"
  , Tuple "sesaualmedio" "SESAU-AL (Nível Médio)"
  , Tuple "sesaualsuperior" "SESAU-AL (Nível Superior)"
  , Tuple "sesmtadministrador" "SES-MT (Administrador)"
  , Tuple "sesmtadvogado" "SES-MT (Advogado)"
  , Tuple "sesmtcontador" "SES-MT (Contador)"
  , Tuple "sesmtestatistico" "SES-MT (Estatístico)"
  , Tuple "sesmttecnico" "SES-MT (Nível Médio, Conhecimentos Gerais)"
  , Tuple "sestoadministrador" "SES-TO (Administrador Hospitalar)"
  , Tuple "sestoassistente" "SES-TO (Assistente de Serviços de Saúde)"
  , Tuple "sestoexecutivo" "SES-TO (Executivo em Saúde)"
  , Tuple "sestogestor" "SES-TO (Gestor em Saúde)"
  , Tuple "sjcadministracao" "Pref. São José dos Campos (Analista, Administração)"
  , Tuple "sjcagente" "Pref. São José dos Campos (Agentes de Saúde e Educação)"
  , Tuple "sjcanalista" "Pref. São José dos Campos (Analista, Conhecimentos Gerais)"
  , Tuple "sjcanalistaadm" "Pref. São José dos Campos (Analista, Administração)"
  , Tuple "sjcanalistacontabil" "Pref. São José dos Campos (Analista, Contábeis)"
  , Tuple "sjcanalistadireito" "Pref. São José dos Campos (Analista, Direito)"
  , Tuple "sjcanalistasaude" "Pref. São José dos Campos (Analista em Saúde)"
  , Tuple "sjcassistente" "Pref. São José dos Campos (Assistente em Gestão)"
  , Tuple "sjcauditor" "Pref. São José dos Campos (Auditor Tributário)"
  , Tuple "sjccontabeis" "Pref. São José dos Campos (Analista, Contábeis)"
  , Tuple "sjcprocurador" "Pref. São José dos Campos (Procurador)"
  , Tuple "sjcprofessor" "Pref. São José dos Campos (Professor, Português)"
  , Tuple "sjcprofessori" "Pref. São José dos Campos (Professor I, Conhecimentos Gerais)"
  , Tuple "sjcprofessorii" "Pref. São José dos Campos (Professor II, Conhecimentos Gerais)"
  , Tuple "sjcsaudeanalista" "Pref. São José dos Campos (Analista em Saúde)"
  , Tuple "sjcsaudetecnico" "Pref. São José dos Campos (Assistente Técnico em Saúde)"
  , Tuple "sjcservicos" "Pref. São José dos Campos (Agente de Serviços Gerais)"
  , Tuple "sjctecnico" "Pref. São José dos Campos (Técnico Tributário)"
  , Tuple "sjctecnicosaude" "Pref. São José dos Campos (Assistente Técnico em Saúde)"
  , Tuple "sludfadministrador" "SLU-DF (Analista, Administração)"
  , Tuple "sludfcontador" "SLU-DF (Analista Contábil)"
  , Tuple "smespprofessor" "SME-SP (Professor, Fundamental II e Médio)"
  , Tuple "smespprofessorinfantil" "SME-SP (Professor, Infantil e Fundamental I)"
  , Tuple "smfcuiabaauditor" "SMF Cuiabá (Auditor Fiscal)"
  , Tuple "smfcuiabadireito" "SMF Cuiabá (Auditor, Direito Tributário)"
  , Tuple "smfcuiabagestao" "SMF Cuiabá (Auditor, Gestão Tributária)"
  , Tuple "smfrjanalista" "SMF-RJ (Analista de Planejamento)"
  , Tuple "smfrjanalistafinanceiro" "SMF-RJ (Analista de Planejamento, Prova 2)"
  , Tuple "smfrjfiscal" "SMF-RJ (Fiscal de Rendas)"
  , Tuple "smfrjfiscaltributario" "SMF-RJ (Fiscal de Rendas, Prova 2)"
  , Tuple "sspamassistente" "SSP-AM (Assistente Operacional)"
  , Tuple "sspamtecnico" "SSP-AM (Técnico de Nível Superior)"
  , Tuple "stj" "STJ"
  , Tuple "stjadministrativo" "STJ (Analista Administrativo)"
  , Tuple "stjanalista" "STJ (Analista Administrativo)"
  , Tuple "stjapoio" "STJ (Analista, Apoio Especializado)"
  , Tuple "stjcontadoria" "STJ (Analista Contadoria)"
  , Tuple "stjinspetor" "STJ (Inspetor da Polícia Judicial)"
  , Tuple "stjoficial" "STJ (Oficial de Justiça)"
  , Tuple "stjseguranca" "STJ (Analista Segurança)"
  , Tuple "stjtecnico" "STJ (Técnico)"
  , Tuple "stjtecnicosistemas" "STJ (Técnico, Apoio Especializado)"
  , Tuple "stmadministracao" "STM (Analista, Administração)"
  , Tuple "stmadministrativo" "STM (Analista Administrativo)"
  , Tuple "stmagente" "STM (Agente da Polícia Judicial)"
  , Tuple "stmcontabilidade" "STM (Analista, Contabilidade)"
  , Tuple "stmestatistica" "STM (Analista, Estatística)"
  , Tuple "stmprogramacao" "STM (Técnico, Programação)"
  , Tuple "stmrevisor" "STM (Analista, Revisão de Texto)"
  , Tuple "stmtecnico" "STM (Técnico Judiciário)"
  , Tuple "stmtecnicocontabil" "STM (Técnico, Contabilidade)"
  , Tuple "stnauditor" "STN (Auditor Federal de Finanças)"
  , Tuple "stnauditorcontabil" "STN (Auditor Federal, Contábil)"
  , Tuple "stnauditorcontratacoes" "STN (Auditor Federal, Contratações)"
  , Tuple "stnauditoreconomia" "STN (Auditor Federal, Econômico-Financeira)"
  , Tuple "sudeneadministracao" "SUDENE (Analista, Administração)"
  , Tuple "sudeneagente" "SUDENE (Agente Administrativo)"
  , Tuple "sudenecontador" "SUDENE (Contador)"
  , Tuple "sudenecontrole" "SUDENE (Analista, Controle Interno)"
  , Tuple "sudeneestatistico" "SUDENE (Estatístico)"
  , Tuple "sudenejuridico" "SUDENE (Analista, Jurídicas)"
  , Tuple "susepmercados" "SUSEP (Analista, Mercados)"
  , Tuple "tbgauditoria" "TBG (Analista, Auditoria)"
  , Tuple "tbgcontabil" "TBG (Analista Contábil)"
  , Tuple "tbggestao" "TBG (Analista, Gestão)"
  , Tuple "tbgjuridico" "TBG (Analista Jurídico)"
  , Tuple "tbgtecnico" "TBG (Técnico)"
  , Tuple "tcdfanalista" "TC-DF (Analista Administrativo)"
  , Tuple "tcdfauditor" "TCDF (Auditor)"
  , Tuple "tcdfauditorpsicologia" "TCDF (Auditor, Psicologia)"
  , Tuple "tcdfauditorti" "TCDF (Auditor, TI)"
  , Tuple "tcdfprocurador" "MPC-DF (Procurador)"
  , Tuple "tcdfprocurador2" "MPC-DF (Procurador)"
  , Tuple "tcdfti" "TC-DF (Auditor, TI)"
  , Tuple "tceacanalista" "TCE-AC (Analista)"
  , Tuple "tceacanalistaadm" "TCE-AC (Analista Administrativo)"
  , Tuple "tceacanalistacontabil" "TCE-AC (Analista Contábil)"
  , Tuple "tceacanalistati" "TCE-AC (Analista de TI)"
  , Tuple "tceacauditor" "TCE-AC (Auditor)"
  , Tuple "tceacauditoradm" "TCE-AC (Auditor, Administração)"
  , Tuple "tceacauditorcontabil" "TCE-AC (Auditor, Contabilidade)"
  , Tuple "tceacministerial" "TCE-AC (Analista Ministerial)"
  , Tuple "tceacministerialadm" "TCE-AC (Analista Ministerial, Administração)"
  , Tuple "tceactecnico" "TCE-AC (Técnico)"
  , Tuple "tceactecnicoti" "TCE-AC (Técnico de TI)"
  , Tuple "tceamauditor" "TCE-AM (Auditor Técnico)"
  , Tuple "tceamauditorgov" "TCE-AM (Auditor, Auditoria Governamental)"
  , Tuple "tceamauditormpc" "TCE-AM (Auditor, Ministério Público de Contas)"
  , Tuple "tcebaanalista" "TCE-BA (Analista de Controle Externo)"
  , Tuple "tcebaauditor" "TCE-BA (Auditor de Controle Externo)"
  , Tuple "tceesauditor" "TCE-ES (Auditor de Controle Externo)"
  , Tuple "tceesconselheiro" "TCE-ES (Conselheiro Substituto)"
  , Tuple "tcegocontabil" "TCE-GO (Analista, Contábeis)"
  , Tuple "tcegocontrole" "TCE-GO (Analista, Controle Externo)"
  , Tuple "tcegojuridico" "TCE-GO (Analista, Jurídica)"
  , Tuple "tcemgadministracao" "TCE-MG (Administração)"
  , Tuple "tcemgcontabeis" "TCE-MG (Ciências Contábeis)"
  , Tuple "tcemgdireito" "TCE-MG (Direito)"
  , Tuple "tcemsanalista" "TCE-MS (Analista)"
  , Tuple "tcemsauditor" "TCE-MS (Auditor)"
  , Tuple "tcemsauditorcontabil" "TCE-MS (Auditor, Contabilidade)"
  , Tuple "tcemsprocurador" "MPC-MS (Procurador)"
  , Tuple "tcepaadministracao" "TCE-PA (Auditor, Administração)"
  , Tuple "tcepaadministrativa" "TCE-PA (Auditor, Administrativa)"
  , Tuple "tcepaatuaria" "TCE-PA (Auditor, Atuária)"
  , Tuple "tcepaauditor" "TCE-PA (Auditor)"
  , Tuple "tcepaauxiliar" "TCE-PA (Auxiliar)"
  , Tuple "tcepaauxiliarinformatica" "TCE-PA (Auxiliar de Informática)"
  , Tuple "tcepaauxiliartecnico" "TCE-PA (Auxiliar Técnico)"
  , Tuple "tcepacontabilidade" "TCE-PA (Contabilidade)"
  , Tuple "tcepacontador" "TCE-PA (Auditor, Contabilidade)"
  , Tuple "tcepadados" "TCE-PA (Auditor, Ciência de Dados)"
  , Tuple "tcepadireito" "TCE-PA (Direito)"
  , Tuple "tcepaeconomia" "TCE-PA (Auditor, Economia)"
  , Tuple "tcepaestatistica" "TCE-PA (Estatística)"
  , Tuple "tcepafiscalcontabil" "TCE-PA (Auditor, Fiscalização Contábil)"
  , Tuple "tcepafiscaldireito" "TCE-PA (Auditor, Fiscalização Direito)"
  , Tuple "tcepafiscalizacaocontabil" "TCE-PA (Auditor Fiscalização, Contabilidade)"
  , Tuple "tcepafiscalizacaodireito" "TCE-PA (Auditor Fiscalização, Direito)"
  , Tuple "tcepafiscalizacaoestatistica" "TCE-PA (Auditor Fiscalização, Estatística)"
  , Tuple "tcepagestao" "TCE-PA (Auditor, Gestão Governamental)"
  , Tuple "tcepajuridico" "TCE-PA (Auditor, Direito)"
  , Tuple "tcepaprocuradoria" "TCE-PA (Auditor, Procuradoria)"
  , Tuple "tcepbagente" "TCE-PB (Agente de Documentação)"
  , Tuple "tcepbauditor" "TCE-PB (Auditor)"
  , Tuple "tcepbmedico" "TCE-PB (Médico)"
  , Tuple "tcepeanalista" "TCE-PE (Analista)"
  , Tuple "tcepeauditor" "TCE-PE (Auditor)"
  , Tuple "tcepegestao" "TCE-PE (Gestão)"
  , Tuple "tcepejulgamento" "TCE-PE (Analista de Julgamento)"
  , Tuple "tcepeprocurador" "TCE-PE (Procurador)"
  , Tuple "tcepiassistente" "TCE-PI (Assistente de Administração)"
  , Tuple "tcepiauditor" "TCE-PI (Auditor de Controle Externo)"
  , Tuple "tceprauditor" "TCE-PR (Auditor)"
  , Tuple "tceprauditor2" "TCE-PR (Auditor)"
  , Tuple "tceprauditoradm" "TCE-PR (Auditor, Administração)"
  , Tuple "tceprauditorcontabil" "TCE-PR (Auditor, Contabilidade)"
  , Tuple "tceprauditoreconomia" "TCE-PR (Auditor, Economia)"
  , Tuple "tceprauditorjuridico" "TCE-PR (Auditor, Jurídico)"
  , Tuple "tcerjanalista" "TCE-RJ (Analista)"
  , Tuple "tcerjauditor" "TCE-RJ (Auditor Substituto)"
  , Tuple "tcerjcontabil" "TCE-RJ (Contabilidade)"
  , Tuple "tcerjcontrole" "TCE-RJ (Controle Interno)"
  , Tuple "tcerjdireito" "TCE-RJ (Direito)"
  , Tuple "tcerjprocurador" "MPC-RJ (Procurador)"
  , Tuple "tcerjti" "TCE-RJ (TI)"
  , Tuple "tcernadministracao" "TCE-RN (Auditor, Administração)"
  , Tuple "tcernanalista" "TCE-RN (Analista Administrativo)"
  , Tuple "tcernanalistati" "TCE-RN (Analista, TI)"
  , Tuple "tcernassessor" "TCE-RN (Assessor Jurídico)"
  , Tuple "tcernatuaria" "TCE-RN (Auditor, Atuária)"
  , Tuple "tcernauditorti" "TCE-RN (Auditor, TI)"
  , Tuple "tcerninspetor" "TCE-RN (Inspetor)"
  , Tuple "tcernmedico" "TCE-RN (Médico)"
  , Tuple "tceroauditoradministracao" "TCE-RO (Auditor, Administração)"
  , Tuple "tceroauditorcontabil" "TCE-RO (Auditor, Contabilidade)"
  , Tuple "tceroauditordireito" "TCE-RO (Auditor, Direito)"
  , Tuple "tceroprocurador" "MPC-RO (Procurador)"
  , Tuple "tcerranalista" "TCE-RR (Analista Administrativo)"
  , Tuple "tcerratuarial" "TCE-RR (Auditor, Atuária)"
  , Tuple "tcerrauditor" "TCE-RR (Auditor de Controle Externo)"
  , Tuple "tcerrconselheiro" "TCE-RR (Conselheiro Substituto)"
  , Tuple "tcerrcontabeis" "TCE-RR (Auditor, Contábeis)"
  , Tuple "tcerrdados" "TCE-RR (Auditor, Dados)"
  , Tuple "tcerrjuridicas" "TCE-RR (Auditor, Jurídicas)"
  , Tuple "tcerrtecnico" "TCE-RR (Técnico Administrativo)"
  , Tuple "tcersauditor" "TCE-RS (Auditor de Controle Externo)"
  , Tuple "tcersauditorcontabil" "TCE-RS (Auditor, Contábeis)"
  , Tuple "tcescadministracao" "TCE-SC (Auditor, Administração)"
  , Tuple "tcescatuaria" "TCE-SC (Auditor, Atuária)"
  , Tuple "tcescauditor" "TCE-SC (Auditor)"
  , Tuple "tcesccontabil" "TCE-SC (Auditor, Contabilidade)"
  , Tuple "tcescdireito" "TCE-SC (Auditor, Direito)"
  , Tuple "tcesceconomia" "TCE-SC (Auditor, Economia)"
  , Tuple "tcescti" "TCE-SC (Auditor, Computação)"
  , Tuple "tceseanalista" "TCE-SE (Analista)"
  , Tuple "tcespagente" "TCE-SP (Agente da Fiscalização)"
  , Tuple "tcespauxiliar" "TCE-SP (Auxiliar da Fiscalização)"
  , Tuple "tcetoanalista" "TCE-TO (Analista Técnico)"
  , Tuple "tcetoanalistacontabil" "TCE-TO (Analista, Contábeis)"
  , Tuple "tcetoanalistadireito" "TCE-TO (Analista, Direito)"
  , Tuple "tcetoanalistaletras" "TCE-TO (Analista, Letras)"
  , Tuple "tcetoassistente" "TCE-TO (Assistente de Controle Externo)"
  , Tuple "tcetoauditor" "TCE-TO (Auditor de Controle Externo)"
  , Tuple "tcetoauditoradministracao" "TCE-TO (Auditor, Administração)"
  , Tuple "tcetoauditorcontabil" "TCE-TO (Auditor, Contábeis)"
  , Tuple "tcetoauditordireito" "TCE-TO (Auditor, Direito)"
  , Tuple "tcmbaauditor" "TCM-BA (Auditor)"
  , Tuple "tcmspadministracao" "TCM-SP (Agente de Fiscalização, Administração)"
  , Tuple "tcmspcontabil" "TCM-SP (Agente de Fiscalização, Contábeis)"
  , Tuple "tcmspeconomia" "TCM-SP (Agente de Fiscalização, Economia)"
  , Tuple "tcmspformacao" "TCM-SP (Curso de Formação)"
  , Tuple "tcmspjuridico" "TCM-SP (Agente de Fiscalização, Jurídicas)"
  , Tuple "tcrnauditor" "TCE-RN (Auditor)"
  , Tuple "tcu" "TCU"
  , Tuple "tcuauditor" "TCU (Auditor Federal de Controle Externo)"
  , Tuple "tcuauditorti" "TCU (Auditor, TI)"
  , Tuple "tcuprocurador" "MPTCU (Procurador)"
  , Tuple "telebrasadministrativo" "Telebras (Administrativo)"
  , Tuple "telebrasadministrativo2" "Telebras (Administrativo)"
  , Tuple "telebrasadvogado" "Telebras (Advogado)"
  , Tuple "telebrasadvogado2" "Telebras (Advogado)"
  , Tuple "telebrasanalista" "Telebras (Analista)"
  , Tuple "telebrasanalista2" "Telebras (Analista)"
  , Tuple "telebrasassistente2" "Telebras (Assistente)"
  , Tuple "telebrasauditor2" "Telebras (Auditor)"
  , Tuple "telebrascomercial" "Telebras (Comercial)"
  , Tuple "telebrascomercial2" "Telebras (Comercial)"
  , Tuple "telebrascontador" "Telebras (Contador)"
  , Tuple "telebrascontador2" "Telebras (Contador)"
  , Tuple "telebrasestatistico" "Telebras (Estatístico)"
  , Tuple "telebrasfinancas" "Telebras (Finanças)"
  , Tuple "telebrasfinancas2" "Telebras (Finanças)"
  , Tuple "telebrastecnico" "Telebras (Técnico)"
  , Tuple "tjalanalista" "TJ-AL (Analista Judiciário)"
  , Tuple "tjalestatistico" "TJ-AL (Analista, Estatística)"
  , Tuple "tjaloficial" "TJ-AL (Oficial de Justiça)"
  , Tuple "tjaltecnico" "TJ-AL (Técnico Judiciário)"
  , Tuple "tjamadministrador" "TJ-AM (Analista, Administração)"
  , Tuple "tjamadvogado" "TJ-AM (Analista, Direito)"
  , Tuple "tjamanalista" "TJ-AM (Analista Judiciário)"
  , Tuple "tjamassistente" "TJ-AM (Assistente Judiciário)"
  , Tuple "tjamassistentetecnico" "TJ-AM (Assistente Técnico Judiciário)"
  , Tuple "tjamauxiliar" "TJ-AM (Auxiliar Judiciário)"
  , Tuple "tjamcontabilidade" "TJ-AM (Analista, Contabilidade)"
  , Tuple "tjamestatistica" "TJ-AM (Analista, Estatística)"
  , Tuple "tjamjuiz" "TJ-AM (Juiz)"
  , Tuple "tjamoficial" "TJ-AM (Oficial de Justiça)"
  , Tuple "tjamseguranca" "TJ-AM (Segurança do Trabalho)"
  , Tuple "tjapadministrador" "TJ-AP (Analista, Administração)"
  , Tuple "tjapanalista" "TJ-AP (Analista Judiciário)"
  , Tuple "tjapcontador" "TJ-AP (Analista, Contador)"
  , Tuple "tjapcontrole" "TJ-AP (Analista, Controle Interno)"
  , Tuple "tjapestatistico" "TJ-AP (Analista, Estatística)"
  , Tuple "tjapjuiz" "TJ-AP (Juiz)"
  , Tuple "tjapmandados" "TJ-AP (Analista, Execução de Mandados)"
  , Tuple "tjaptecnico" "TJ-AP (Técnico Judiciário)"
  , Tuple "tjbaanalistaadm" "TJ-BA (Analista Administrativo)"
  , Tuple "tjbaanalistaadministracao" "TJ-BA (Analista, Administração)"
  , Tuple "tjbaanalistajud" "TJ-BA (Analista Judiciário)"
  , Tuple "tjbacontador" "TJ-BA (Analista, Contabilidade)"
  , Tuple "tjbaescrevente" "TJ-BA (Técnico, Escrevente)"
  , Tuple "tjbaestatistico" "TJ-BA (Analista, Estatística)"
  , Tuple "tjbajuiz" "TJ-BA (Juiz)"
  , Tuple "tjbatecnicoadm" "TJ-BA (Técnico Administrativo)"
  , Tuple "tjcejuiz" "TJ-CE (Juiz)"
  , Tuple "tjcetecnico" "TJ-CE (Técnico Judiciário)"
  , Tuple "tjcetecnicoadm" "TJ-CE (Técnico Judiciário)"
  , Tuple "tjdft" "TJDFT"
  , Tuple "tjdftadministracao" "TJDFT (Analista, Administração)"
  , Tuple "tjdftcartorios" "TJDFT (Cartórios)"
  , Tuple "tjdftcartoriosremocao" "TJDFT (Cartórios, Remoção)"
  , Tuple "tjdftcontador" "TJDFT (Analista, Contabilidade)"
  , Tuple "tjdftdados" "TJDFT (Analista de Dados)"
  , Tuple "tjdftestatistico" "TJDFT (Analista, Estatística)"
  , Tuple "tjdftjuiz" "TJDFT (Juiz)"
  , Tuple "tjdftjuiz2" "TJDFT (Juiz)"
  , Tuple "tjdftoficial" "TJDFT (Oficial de Justiça)"
  , Tuple "tjdfttecnico" "TJDFT (Técnico Judiciário)"
  , Tuple "tjesadministracao" "TJ-ES (Analista, Administração)"
  , Tuple "tjesadministrativa" "TJ-ES (Analista Administrativo)"
  , Tuple "tjesapoiodireito" "TJ-ES (Analista, Direito)"
  , Tuple "tjescartorios" "TJ-ES (Cartórios, Remoção)"
  , Tuple "tjescartoriosprovimento" "TJ-ES (Cartórios, Provimento)"
  , Tuple "tjescomissario" "TJ-ES (Comissário da Infância)"
  , Tuple "tjescontabilidade" "TJ-ES (Analista, Contabilidade)"
  , Tuple "tjescontador" "TJ-ES (Contador)"
  , Tuple "tjesestatistica" "TJ-ES (Analista, Estatística)"
  , Tuple "tjesexecucaopenal" "TJ-ES (Analista, Execução Penal)"
  , Tuple "tjesjuiz" "TJ-ES (Juiz)"
  , Tuple "tjesletras" "TJ-ES (Analista, Letras)"
  , Tuple "tjestaquigrafia" "TJ-ES (Analista, Taquigrafia)"
  , Tuple "tjgoadministrador" "TJ-GO (Analista, Administração)"
  , Tuple "tjgoanalista" "TJ-GO (Analista Judiciário)"
  , Tuple "tjgoapoio" "TJ-GO (Analista, Apoio Judiciário)"
  , Tuple "tjgocontador" "TJ-GO (Analista, Contador)"
  , Tuple "tjgojuiz" "TJ-GO (Juiz)"
  , Tuple "tjgooficial" "TJ-GO (Oficial de Justiça)"
  , Tuple "tjmajuiz" "TJ-MA (Juiz)"
  , Tuple "tjmsanalista" "TJ-MS (Analista Judiciário)"
  , Tuple "tjmsanalistameio" "TJ-MS (Analista, Área Meio)"
  , Tuple "tjmscartorios" "TJ-MS (Cartórios, Provimento)"
  , Tuple "tjmscartoriosremocao" "TJ-MS (Cartórios, Remoção)"
  , Tuple "tjmscontador" "TJ-MS (Analista Contábil)"
  , Tuple "tjmsestatistico" "TJ-MS (Estatístico)"
  , Tuple "tjmsjuiz" "TJ-MS (Juiz)"
  , Tuple "tjmtadministracao" "TJ-MT (Analista, Administração)"
  , Tuple "tjmtanalista" "TJ-MT (Analista Judiciário)"
  , Tuple "tjmtcontador" "TJ-MT (Analista, Contábeis)"
  , Tuple "tjmtjuiz" "TJ-MT (Juiz)"
  , Tuple "tjmtoficial" "TJ-MT (Oficial de Justiça)"
  , Tuple "tjmttecnico" "TJ-MT (Técnico Judiciário)"
  , Tuple "tjpaadministracao" "TJ-PA (Analista, Administração)"
  , Tuple "tjpaadministrativa" "TJ-PA (Analista Administrativo)"
  , Tuple "tjpaadministrativo" "TJ-PA (Analista Administrativo)"
  , Tuple "tjpaanalistasistemas" "TJ-PA (Analista, Sistemas)"
  , Tuple "tjpaauxiliar" "TJ-PA (Auxiliar Judiciário)"
  , Tuple "tjpacontabeis" "TJ-PA (Analista, Contábeis)"
  , Tuple "tjpacontador" "TJ-PA (Analista, Contábeis)"
  , Tuple "tjpaestatistica" "TJ-PA (Analista, Estatística)"
  , Tuple "tjpaestatistico" "TJ-PA (Analista, Estatística)"
  , Tuple "tjpafiscal" "TJ-PA (Fiscal de Arrecadação)"
  , Tuple "tjpajuiz" "TJ-PA (Juiz)"
  , Tuple "tjpaoficialjustica" "TJ-PA (Oficial de Justiça)"
  , Tuple "tjpaprogramador" "TJ-PA (Programador)"
  , Tuple "tjpbjuiz" "TJ-PB (Juiz)"
  , Tuple "tjpecartorios" "TJ-PE (Cartórios)"
  , Tuple "tjpecartoriosremocao" "TJ-PE (Cartórios, Remoção)"
  , Tuple "tjpejuiz" "TJ-PE (Juiz)"
  , Tuple "tjpiadministrativo" "TJ-PI (Analista Administrativo)"
  , Tuple "tjpiauditor" "TJ-PI (Auditor)"
  , Tuple "tjpicontador" "TJ-PI (Contador)"
  , Tuple "tjpiescrivao" "TJ-PI (Escrivão Judicial)"
  , Tuple "tjpijudicial" "TJ-PI (Analista Judicial)"
  , Tuple "tjpioficial" "TJ-PI (Oficial de Justiça)"
  , Tuple "tjprjuiz" "TJ-PR (Juiz)"
  , Tuple "tjrjanalista" "TJ-RJ (Analista Judiciário)"
  , Tuple "tjrjassistente" "TJ-RJ (Analista, Serviço Social)"
  , Tuple "tjrjcomissario" "TJ-RJ (Comissário de Justiça)"
  , Tuple "tjrjcontador" "TJ-RJ (Analista, Contador)"
  , Tuple "tjrjoficial" "TJ-RJ (Oficial de Justiça)"
  , Tuple "tjrjtecnico" "TJ-RJ (Técnico Judiciário)"
  , Tuple "tjrnanalista" "TJ-RN (Analista Judiciário)"
  , Tuple "tjrncontador" "TJ-RN (Analista, Contabilidade)"
  , Tuple "tjrnoficial" "TJ-RN (Oficial de Justiça)"
  , Tuple "tjrntecnico" "TJ-RN (Técnico Judiciário)"
  , Tuple "tjroadministrador" "TJ-RO (Analista, Administração)"
  , Tuple "tjrocontador" "TJ-RO (Analista, Contador)"
  , Tuple "tjroeconomista" "TJ-RO (Analista, Economia)"
  , Tuple "tjroestatistico" "TJ-RO (Analista, Estatística)"
  , Tuple "tjrooficial" "TJ-RO (Oficial de Justiça)"
  , Tuple "tjrotecnico" "TJ-RO (Técnico Judiciário)"
  , Tuple "tjrradvogado" "TJ-RR (Analista, Direito)"
  , Tuple "tjrranalista" "TJ-RR (Analista, Apoio à Gestão)"
  , Tuple "tjrrcontador" "TJ-RR (Analista, Contabilidade)"
  , Tuple "tjrrestatistico" "TJ-RR (Analista, Estatística)"
  , Tuple "tjrrtecnico" "TJ-RR (Técnico Judiciário)"
  , Tuple "tjrsanalista" "TJ-RS (Analista Administrativo)"
  , Tuple "tjrsanalistajud" "TJ-RS (Analista Judiciário)"
  , Tuple "tjrsoficial" "TJ-RS (Oficial de Justiça)"
  , Tuple "tjrstecnico" "TJ-RS (Técnico Judiciário)"
  , Tuple "tjscanalista" "TJ-SC (Analista Administrativo)"
  , Tuple "tjscanalistaadm" "TJ-SC (Analista Administrativo)"
  , Tuple "tjscanalistajuridico" "TJ-SC (Analista Jurídico)"
  , Tuple "tjsccartorios" "TJ-SC (Cartórios)"
  , Tuple "tjsccartoriosremocao" "TJ-SC (Cartórios, Remoção)"
  , Tuple "tjscjuiz" "TJ-SC (Juiz)"
  , Tuple "tjscjuiz2" "TJ-SC (Juiz, 2024)"
  , Tuple "tjscoficial" "TJ-SC (Oficial de Justiça)"
  , Tuple "tjscoficialinfancia" "TJ-SC (Oficial da Infância e Juventude)"
  , Tuple "tjsctecnico" "TJ-SC (Técnico Judiciário)"
  , Tuple "tjseanalista" "TJ-SE (Analista Judiciário)"
  , Tuple "tjsecartorios" "TJ-SE (Cartórios, Provimento)"
  , Tuple "tjsecartoriosremocao" "TJ-SE (Cartórios, Remoção)"
  , Tuple "tjseestatistico" "TJ-SE (Analista, Estatística)"
  , Tuple "tjsejuiz" "TJ-SE (Juiz)"
  , Tuple "tjsetecnico" "TJ-SE (Técnico Judiciário)"
  , Tuple "tjtocontador" "TJ-TO (Contador)"
  , Tuple "tjtoinformatica" "TJ-TO (Técnico, Informática)"
  , Tuple "tjtojuiz" "TJ-TO (Juiz)"
  , Tuple "tjtotecnico" "TJ-TO (Técnico Judiciário)"
  , Tuple "trebaadministrativo" "TRE-BA (Analista Administrativo)"
  , Tuple "trebacontador" "TRE-BA (Analista, Contabilidade)"
  , Tuple "trebaseguranca" "TRE-BA (Técnico, Segurança)"
  , Tuple "trebatecnico" "TRE-BA (Técnico Judiciário)"
  , Tuple "trebatecnicocontabil" "TRE-BA (Técnico, Contabilidade)"
  , Tuple "trepeadministrativo" "TRE-PE (Analista Administrativo)"
  , Tuple "trepeanalista" "TRE-PE (Analista Judiciário)"
  , Tuple "trepecontabilidade" "TRE-PE (Analista, Contabilidade)"
  , Tuple "trepetecnico" "TRE-PE (Técnico)"
  , Tuple "tretoadministrativo" "TRE-TO (Analista Administrativo)"
  , Tuple "tretocontador" "TRE-TO (Analista, Contabilidade)"
  , Tuple "tretotecnico" "TRE-TO (Técnico Judiciário)"
  , Tuple "trf1administrativo" "TRF-1 (Analista Administrativo)"
  , Tuple "trf1agente" "TRF-1 (Agente de Polícia Judicial)"
  , Tuple "trf1contador" "TRF-1 (Analista, Contabilidade)"
  , Tuple "trf1dados" "TRF-1 (Analista, Dados)"
  , Tuple "trf1inspetor" "TRF-1 (Inspetor de Polícia Judicial)"
  , Tuple "trf1judiciaria" "TRF-1 (Analista Judiciário)"
  , Tuple "trf1juiz" "TRF-1 (Juiz Federal)"
  , Tuple "trf1juiz2" "TRF-1 (Juiz Federal)"
  , Tuple "trf1oficial" "TRF-1 (Oficial de Justiça)"
  , Tuple "trf1seguranca" "TRF-1 (Técnico, Segurança)"
  , Tuple "trf1tecnico" "TRF-1 (Técnico Judiciário)"
  , Tuple "trf1tecnicocontabil" "TRF-1 (Técnico, Contabilidade)"
  , Tuple "trf2juiz" "TRF-2 (Juiz Federal)"
  , Tuple "trf3juiz" "TRF-3 (Juiz Federal)"
  , Tuple "trf5juiz" "TRF5 (Juiz)"
  , Tuple "trf6analista" "TRF6 (Analista Administrativo)"
  , Tuple "trf6contador" "TRF6 (Analista, Contabilidade)"
  , Tuple "trf6estatistico" "TRF6 (Analista, Estatística)"
  , Tuple "trf6judiciaria" "TRF6 (Analista Judiciário)"
  , Tuple "trf6juiz" "TRF-6 (Juiz Federal)"
  , Tuple "trf6medico" "TRF6 (Analista, Medicina)"
  , Tuple "trf6policiajudicial" "TRF6 (Agente de Polícia Judicial)"
  , Tuple "trf6tecnico" "TRF6 (Técnico Administrativo)"
  , Tuple "trf6tecnicocontabil" "TRF6 (Técnico, Contabilidade)"
  , Tuple "trt10contador" "TRT-10 (Analista, Contabilidade)"
  , Tuple "trt10estatistico" "TRT-10 (Analista, Estatística)"
  , Tuple "trt10policia" "TRT-10 (Polícia Judicial)"
  , Tuple "trt10tecnico" "TRT-10 (Técnico Judiciário)"
  , Tuple "trt10ti" "TRT-10 (Analista, TI)"
  , Tuple "trt13analistaadm" "TRT-13 (Analista Administrativo)"
  , Tuple "trt13contador" "TRT-13 (Analista, Contador)"
  , Tuple "trt13estatistico" "TRT-13 (Analista, Estatística)"
  , Tuple "trt13oficial" "TRT-13 (Oficial de Justiça)"
  , Tuple "trt13policial" "TRT-13 (Polícia Judicial)"
  , Tuple "trt13tecnico" "TRT-13 (Técnico Judiciário)"
  , Tuple "trt16analista" "TRT-16 (Analista Administrativo)"
  , Tuple "trt16contador" "TRT-16 (Analista, Contabilidade)"
  , Tuple "trt16estatistico" "TRT-16 (Analista, Estatística)"
  , Tuple "trt16oficial" "TRT-16 (Oficial de Justiça)"
  , Tuple "trt16tecnico" "TRT-16 (Técnico Judiciário)"
  , Tuple "trt24administrativo" "TRT-24 (Analista Administrativo)"
  , Tuple "trt24analista" "TRT-24 (Analista Judiciário)"
  , Tuple "trt24contabilidade" "TRT-24 (Analista, Contabilidade)"
  , Tuple "trt24estatistica" "TRT-24 (Analista, Estatística)"
  , Tuple "trt24oficial" "TRT-24 (Oficial de Justiça)"
  , Tuple "trt24tecnico" "TRT-24 (Técnico Judiciário)"
  , Tuple "trt7administrativo" "TRT-7 (Analista Administrativo)"
  , Tuple "trt7apoio" "TRT-7 (Analista, Apoio Especializado)"
  , Tuple "trt7contador" "TRT-7 (Analista, Contabilidade)"
  , Tuple "trt7tecnico" "TRT-7 (Técnico Judiciário)"
  , Tuple "trt7tecnicoti" "TRT-7 (Técnico, TI)"
  , Tuple "trt8administrativo" "TRT-8 (Analista Administrativo)"
  , Tuple "trt8contador" "TRT-8 (Analista, Contabilidade)"
  , Tuple "trt8estatistico" "TRT-8 (Analista, Estatística)"
  , Tuple "trt8oficial" "TRT-8 (Oficial de Justiça)"
  , Tuple "trtscadministrativo" "TRT-12 (Analista Administrativo)"
  , Tuple "trtscanalista" "TRT-12 (Analista Judiciário)"
  , Tuple "trtscoficial" "TRT-12 (Oficial de Justiça)"
  , Tuple "trtsctecnico" "TRT-12 (Técnico Judiciário)"
  , Tuple "tstanalista" "TST (Analista)"
  , Tuple "tsttecnico" "TST (Técnico)"
  , Tuple "vitoriaanalista" "Pref. Vitória (Analista, Administrador)"
  , Tuple "vitoriaauditor" "Pref. Vitória (Auditor de Controle Interno)"
  , Tuple "vitoriaauditorcontabil" "Pref. Vitória (Auditor, Contábeis)"
  , Tuple "vitoriaauditorjuridico" "Pref. Vitória (Auditor, Jurídicas)"
  , Tuple "vitoriacontador" "Pref. Vitória (Analista, Contador)"
  , Tuple "vitoriaestatistico" "Pref. Vitória (Analista, Estatístico)"
  , Tuple "vitoriaguarda" "Pref. Vitória (Guarda Municipal)"
  , Tuple "vitoriaprocurador" "Pref. Vitória (Procurador)"
  , Tuple "vitoriaprofessor" "Pref. Vitória (Professor, Português)"
  ]

fgvYears :: Map String (Array Int)
fgvYears = Map.fromFoldable
  [ Tuple "abreuelimaassistente" [ 2024 ]
  , Tuple "abreuelimacontrole" [ 2024 ]
  , Tuple "abreuelimaenfermagem" [ 2024 ]
  , Tuple "abreuelimaprocurador" [ 2025 ]
  , Tuple "adabfiscal" [ 2024 ]
  , Tuple "adabtecnico" [ 2024 ]
  , Tuple "agemgprocurador" [ 2022 ]
  , Tuple "agenersaanalista" [ 2023 ]
  , Tuple "agenersaassistente" [ 2023 ]
  , Tuple "agenersaespecialista" [ 2023 ]
  , Tuple "agesanadministrativo" [ 2025 ]
  , Tuple "agesancontrole" [ 2025 ]
  , Tuple "albaadministrador" [ 2014 ]
  , Tuple "albaassessor" [ 2014 ]
  , Tuple "albaauditor" [ 2014 ]
  , Tuple "albacontabilidade" [ 2014 ]
  , Tuple "albacontador" [ 2014 ]
  , Tuple "albarevisor" [ 2014 ]
  , Tuple "albatecnico" [ 2014 ]
  , Tuple "aleamagente" [ 2025 ]
  , Tuple "aleamanalista" [ 2025 ]
  , Tuple "aleamassessor" [ 2025 ]
  , Tuple "aleamcontador" [ 2025 ]
  , Tuple "aleamcontrole" [ 2025 ]
  , Tuple "aleamprocurador" [ 2025 ]
  , Tuple "aleamsistemas" [ 2025 ]
  , Tuple "alemaadministrador" [ 2023 ]
  , Tuple "alemaadvogado" [ 2023 ]
  , Tuple "alemaagente" [ 2013, 2023 ]
  , Tuple "alemaauxiliar" [ 2013 ]
  , Tuple "alemaconsultor" [ 2013, 2023 ]
  , Tuple "alemaconsultororcamento" [ 2013 ]
  , Tuple "alemaconsultortributario" [ 2013 ]
  , Tuple "alemacontador" [ 2023 ]
  , Tuple "alemacontrolador" [ 2023 ]
  , Tuple "alemaeconomista" [ 2023 ]
  , Tuple "alemafinancas" [ 2023 ]
  , Tuple "alemarevisor" [ 2023 ]
  , Tuple "alemarh" [ 2023 ]
  , Tuple "alepadministrador" [ 2024 ]
  , Tuple "alepadvogado" [ 2024 ]
  , Tuple "alepassessor" [ 2024 ]
  , Tuple "alepcontador" [ 2024 ]
  , Tuple "alepeconomista" [ 2024 ]
  , Tuple "alepprocurador" [ 2024 ]
  , Tuple "aleprevisor" [ 2024 ]
  , Tuple "aleptecnico" [ 2024 ]
  , Tuple "aleptecnicoadm" [ 2024 ]
  , Tuple "aleptecnicocontabil" [ 2024 ]
  , Tuple "alerjcontador" [ 2017 ]
  , Tuple "alerjdebates" [ 2017 ]
  , Tuple "alerjelaboracao" [ 2026 ]
  , Tuple "alerjespecialista" [ 2017, 2026 ]
  , Tuple "alerjespecialistamedio" [ 2026 ]
  , Tuple "alerjorcamento" [ 2026 ]
  , Tuple "alerjprocurador" [ 2017, 2026 ]
  , Tuple "alerjrecursoshumanos" [ 2026 ]
  , Tuple "aleroadvocacia" [ 2026 ]
  , Tuple "aleroadvogado" [ 2018 ]
  , Tuple "aleroanalista" [ 2018, 2026 ]
  , Tuple "aleroanalistacontabil" [ 2018 ]
  , Tuple "aleroanalistaestatistica" [ 2018 ]
  , Tuple "aleroanalistaprocesso" [ 2018 ]
  , Tuple "aleroanalistarevisao" [ 2018 ]
  , Tuple "aleroanalistati" [ 2026 ]
  , Tuple "aleroareaadministrativa" [ 2026 ]
  , Tuple "aleroassistente" [ 2018, 2026 ]
  , Tuple "aleroassistentecontabil" [ 2018 ]
  , Tuple "aleroassistenteeletro" [ 2018 ]
  , Tuple "aleroassistenteinformatica" [ 2018 ]
  , Tuple "aleroconsultor" [ 2018, 2026 ]
  , Tuple "aleroconsultororcamento" [ 2018, 2026 ]
  , Tuple "alerocontabilidade" [ 2026 ]
  , Tuple "aleroestatistica" [ 2026 ]
  , Tuple "aleromatematica" [ 2026 ]
  , Tuple "aleroprocessolegislativo" [ 2026 ]
  , Tuple "alerorevisor" [ 2026 ]
  , Tuple "alerotecnicocontabil" [ 2026 ]
  , Tuple "alerotecnicoinformatica" [ 2026 ]
  , Tuple "alescadministrador" [ 2024 ]
  , Tuple "alescanalista" [ 2024 ]
  , Tuple "alesccontador" [ 2024 ]
  , Tuple "alescdireito" [ 2024 ]
  , Tuple "alesceconomista" [ 2024 ]
  , Tuple "aletoadministrador" [ 2024 ]
  , Tuple "aletoanalista" [ 2024 ]
  , Tuple "aletocontador" [ 2024 ]
  , Tuple "aletodireito" [ 2024 ]
  , Tuple "aletoeconomista" [ 2024 ]
  , Tuple "aletojuridico" [ 2024 ]
  , Tuple "aletopolicial" [ 2024 ]
  , Tuple "aletoprocurador" [ 2024 ]
  , Tuple "aletorevisor" [ 2024 ]
  , Tuple "aletotecnico" [ 2024 ]
  , Tuple "almtalmoxarife" [ 2013 ]
  , Tuple "almtcontador" [ 2013 ]
  , Tuple "almtoperador" [ 2013 ]
  , Tuple "almtprocurador" [ 2013 ]
  , Tuple "almttecnico" [ 2013 ]
  , Tuple "almttecnicosuperior" [ 2013 ]
  , Tuple "amazuladvogado" [ 2026 ]
  , Tuple "amazulanalista" [ 2026 ]
  , Tuple "amazulassistente" [ 2026 ]
  , Tuple "amazulauditor" [ 2026 ]
  , Tuple "amazulcontador" [ 2026 ]
  , Tuple "amazulestatistico" [ 2026 ]
  , Tuple "amazulnegocios" [ 2026 ]
  , Tuple "amazulrh" [ 2026 ]
  , Tuple "amazulsecretariado" [ 2026 ]
  , Tuple "amazultecnicocontabil" [ 2026 ]
  , Tuple "angrabercarista" [ 2019 ]
  , Tuple "angradesportos" [ 2019 ]
  , Tuple "angradocente" [ 2019 ]
  , Tuple "angradocentearte" [ 2019 ]
  , Tuple "angrainspetor" [ 2019 ]
  , Tuple "angramonitor" [ 2019 ]
  , Tuple "banestesanalista" [ 2023 ]
  , Tuple "banestesanalistati" [ 2021 ]
  , Tuple "banestessecuritario" [ 2023 ]
  , Tuple "banestestecnico" [ 2023 ]
  , Tuple "bbtsanalista" [ 2023 ]
  , Tuple "bbtstecnico" [ 2023 ]
  , Tuple "bnbanalista" [ 2014 ]
  , Tuple "cagersauditor" [ 2025 ]
  , Tuple "cagersauditortarde" [ 2025 ]
  , Tuple "camarasalvadoradministrativo" [ 2018 ]
  , Tuple "camarasalvadoradvogado" [ 2018 ]
  , Tuple "camarasalvadorassistente" [ 2018 ]
  , Tuple "camarasalvadorcontratos" [ 2018 ]
  , Tuple "camarasalvadorcontroladoria" [ 2018 ]
  , Tuple "camarasalvadordesenvolvimento" [ 2018 ]
  , Tuple "camarasalvadorlegislativo" [ 2018 ]
  , Tuple "camarasalvadorouvidoria" [ 2018 ]
  , Tuple "camarasalvadorpessoas" [ 2018 ]
  , Tuple "camarasalvadorqualidade" [ 2018 ]
  , Tuple "camarasalvadortaquigrafia" [ 2018 ]
  , Tuple "camarasalvadortramitacao" [ 2018 ]
  , Tuple "canaaadministrativo" [ 2025 ]
  , Tuple "canaaagente" [ 2025 ]
  , Tuple "canaacontrole" [ 2025 ]
  , Tuple "canaaenfermeiro" [ 2025 ]
  , Tuple "canaafundamental" [ 2025 ]
  , Tuple "canaageral" [ 2025 ]
  , Tuple "canaapedagogo" [ 2025 ]
  , Tuple "canaaprocurador" [ 2025 ]
  , Tuple "canaaprofessor" [ 2025 ]
  , Tuple "canaasaude" [ 2025 ]
  , Tuple "canaaseguranca" [ 2025 ]
  , Tuple "canaatecnico" [ 2025 ]
  , Tuple "caraguatatubaadvogado" [ 2024 ]
  , Tuple "caraguatatubaagente" [ 2024 ]
  , Tuple "caraguatatubaauxiliar" [ 2024 ]
  , Tuple "caraguatatubacontabilidade" [ 2024 ]
  , Tuple "caraguatatubacontador" [ 2024 ]
  , Tuple "caraguatatubacontrolador" [ 2024 ]
  , Tuple "caraguatatubafiscal" [ 2024 ]
  , Tuple "caraguatatubamotorista" [ 2024 ]
  , Tuple "caraguatatubapeb" [ 2024 ]
  , Tuple "caraguatatubaposturas" [ 2024 ]
  , Tuple "caraguatatubaprocurador" [ 2024 ]
  , Tuple "caraguatatubatributos" [ 2024 ]
  , Tuple "caruaruadministracao" [ 2015 ]
  , Tuple "caruarucontabilidade" [ 2015 ]
  , Tuple "caruarudireito" [ 2015 ]
  , Tuple "caruarutecnico" [ 2015 ]
  , Tuple "cbmamoficial" [ 2022 ]
  , Tuple "cbmamsoldado" [ 2022 ]
  , Tuple "cbmerjcadete" [ 2022, 2024 ]
  , Tuple "cdeputadoscoff" [ 2024 ]
  , Tuple "cdeputadosconsultorarea1" [ 2023 ]
  , Tuple "cdeputadosconsultorarea10" [ 2024 ]
  , Tuple "cdeputadosconsultorarea12" [ 2024 ]
  , Tuple "cdeputadosconsultorarea13" [ 2023 ]
  , Tuple "cdeputadosconsultorarea14" [ 2024 ]
  , Tuple "cdeputadosconsultorarea15" [ 2024 ]
  , Tuple "cdeputadosconsultorarea16" [ 2023 ]
  , Tuple "cdeputadosconsultorarea17" [ 2023 ]
  , Tuple "cdeputadosconsultorarea19" [ 2024 ]
  , Tuple "cdeputadosconsultorarea2" [ 2023 ]
  , Tuple "cdeputadosconsultorarea20" [ 2023 ]
  , Tuple "cdeputadosconsultorarea21" [ 2023 ]
  , Tuple "cdeputadosconsultorarea22" [ 2024 ]
  , Tuple "cdeputadosconsultorarea3" [ 2024 ]
  , Tuple "cdeputadosconsultorarea4" [ 2024 ]
  , Tuple "cdeputadosconsultorarea5" [ 2024 ]
  , Tuple "cdeputadosconsultorarea7" [ 2023 ]
  , Tuple "cdeputadosconsultorarea8" [ 2023 ]
  , Tuple "cdeputadosconsultorarea9" [ 2023 ]
  , Tuple "cdeputadosconsultorgerais" [ 2023 ]
  , Tuple "cdeputadoscontador" [ 2023 ]
  , Tuple "cdeputadosgerais" [ 2023 ]
  , Tuple "cdeputadosinformatica" [ 2023 ]
  , Tuple "cdeputadosmaterial" [ 2023 ]
  , Tuple "cdeputadossaude" [ 2023 ]
  , Tuple "cdeputadostecnica" [ 2023 ]
  , Tuple "cdeputadostecnicagerais" [ 2023 ]
  , Tuple "cgemaauditor" [ 2014 ]
  , Tuple "cgemaauditorbasicos" [ 2014 ]
  , Tuple "cgepbauditor" [ 2024 ]
  , Tuple "cgepbgovernamental" [ 2024 ]
  , Tuple "cgepbobras" [ 2024 ]
  , Tuple "cgescadministracao" [ 2023 ]
  , Tuple "cgescauditor" [ 2023 ]
  , Tuple "cgesccontabeis" [ 2023 ]
  , Tuple "cgescdireito" [ 2023 ]
  , Tuple "cgesceconomia" [ 2023 ]
  , Tuple "cgespauditor" [ 2025 ]
  , Tuple "cgespauditoria" [ 2025 ]
  , Tuple "cgespcontabilidade" [ 2025 ]
  , Tuple "cgespcorreicao" [ 2025 ]
  , Tuple "cgespobras" [ 2025 ]
  , Tuple "cgmcuiabaauditor" [ 2025 ]
  , Tuple "cgmrjcontador" [ 2023 ]
  , Tuple "cgmrjtecnico" [ 2023 ]
  , Tuple "cguauditor" [ 2022 ]
  , Tuple "cguauditorcontabil" [ 2022 ]
  , Tuple "cguauditorcorreicao" [ 2022 ]
  , Tuple "cgutecnico" [ 2022 ]
  , Tuple "cmaanalista" [ 2021 ]
  , Tuple "cmaanalistalegislativo" [ 2021 ]
  , Tuple "cmaassistente" [ 2021 ]
  , Tuple "cmaassistentelegislativo" [ 2021 ]
  , Tuple "cmacontador" [ 2021 ]
  , Tuple "cmaprocurador" [ 2021 ]
  , Tuple "cmaredator" [ 2021 ]
  , Tuple "cmataquigrafo" [ 2021 ]
  , Tuple "cmforadvogado" [ 2024 ]
  , Tuple "cmforagente" [ 2024 ]
  , Tuple "cmforconsultoradm" [ 2024 ]
  , Tuple "cmforconsultordh" [ 2024 ]
  , Tuple "cmforconsultorlegislativo" [ 2024 ]
  , Tuple "cmforconsultororcamento" [ 2024 ]
  , Tuple "cmforcontador" [ 2024 ]
  , Tuple "cmforengenheiro" [ 2024 ]
  , Tuple "cmforgestaopessoas" [ 2024 ]
  , Tuple "cmforredacao" [ 2024 ]
  , Tuple "cmforrevisao" [ 2024 ]
  , Tuple "cmrecifeassessor" [ 2014 ]
  , Tuple "cmrecifeassistente" [ 2014 ]
  , Tuple "cmrecifeconsultor" [ 2014 ]
  , Tuple "cmrecifeconsultorseg" [ 2014 ]
  , Tuple "cmrecifecontador" [ 2014 ]
  , Tuple "cmrecifegestor" [ 2014 ]
  , Tuple "cmspadministracao" [ 2024 ]
  , Tuple "cmspcontador" [ 2024 ]
  , Tuple "cmspeconomia" [ 2024 ]
  , Tuple "cmspprocurador" [ 2024 ]
  , Tuple "cmsprevisao" [ 2024 ]
  , Tuple "cmsptaquigrafia" [ 2024 ]
  , Tuple "cmsptecnico" [ 2024 ]
  , Tuple "cmsptecnicocontabil" [ 2024 ]
  , Tuple "codebaadministrador" [ 2016 ]
  , Tuple "codebaadvogado" [ 2016 ]
  , Tuple "codebacontador" [ 2016 ]
  , Tuple "codebaeconomista" [ 2016 ]
  , Tuple "codebagestao" [ 2016 ]
  , Tuple "codebaguarda" [ 2016 ]
  , Tuple "codebatecnico" [ 2016 ]
  , Tuple "codemigadvogado" [ 2015 ]
  , Tuple "codemiganalista" [ 2015 ]
  , Tuple "codemigcontador" [ 2015 ]
  , Tuple "codemigestrategico" [ 2015 ]
  , Tuple "codemigestrategicoprojetos" [ 2015 ]
  , Tuple "codemignegocios" [ 2015 ]
  , Tuple "codemigparticipacoes" [ 2015 ]
  , Tuple "codemigprojetos" [ 2015 ]
  , Tuple "compesaadministrador" [ 2014 ]
  , Tuple "compesaadvogado" [ 2016 ]
  , Tuple "compesaagente" [ 2014 ]
  , Tuple "compesaanalista" [ 2018 ]
  , Tuple "compesaanalistapessoas" [ 2018 ]
  , Tuple "compesaassistente" [ 2014, 2016, 2018 ]
  , Tuple "compesaassistenteti" [ 2016 ]
  , Tuple "compesacomercial" [ 2014 ]
  , Tuple "compesacontabilidade" [ 2014 ]
  , Tuple "compesacontador" [ 2016 ]
  , Tuple "compesaeconomista" [ 2014, 2016 ]
  , Tuple "compesagestaopessoas" [ 2014 ]
  , Tuple "compesatecnicocontabil" [ 2018 ]
  , Tuple "conderadministrador" [ 2013 ]
  , Tuple "conderadvogado" [ 2013 ]
  , Tuple "condercontador" [ 2013 ]
  , Tuple "condertecnicoadm" [ 2013 ]
  , Tuple "condertecnicocontabil" [ 2013 ]
  , Tuple "cprmanalista" [ 2025 ]
  , Tuple "cprmassistente" [ 2025 ]
  , Tuple "cprmcontabil" [ 2025 ]
  , Tuple "cprmdireito" [ 2025 ]
  , Tuple "cprmpesquisador" [ 2025 ]
  , Tuple "csjt" [ 2023 ]
  , Tuple "cuiabaadministrador" [ 2015 ]
  , Tuple "cuiabaauditor" [ 2016 ]
  , Tuple "cuiabaauditortarde" [ 2016 ]
  , Tuple "cuiabafazendaauditor" [ 2014 ]
  , Tuple "cuiabafazendatributario" [ 2014 ]
  , Tuple "cuiabasaudemedico" [ 2015 ]
  , Tuple "cuiabasaudetecnico" [ 2015 ]
  , Tuple "cvmanalista" [ 2024 ]
  , Tuple "cvmanalistagestao" [ 2024 ]
  , Tuple "cvminspetor" [ 2024 ]
  , Tuple "cvminspetorcontabil" [ 2024 ]
  , Tuple "dataprevadministracao" [ 2024 ]
  , Tuple "dataprevadministrador" [ 2026 ]
  , Tuple "dataprevadvogado" [ 2024, 2026 ]
  , Tuple "dataprevauxiliar" [ 2024 ]
  , Tuple "dataprevcontabil" [ 2026 ]
  , Tuple "dataprevcontabilidade" [ 2024 ]
  , Tuple "dataprevfinanceiro" [ 2024, 2026 ]
  , Tuple "dnitanalista" [ 2024 ]
  , Tuple "dpdfanalista" [ 2014 ]
  , Tuple "dpepedefensor" [ 2025 ]
  , Tuple "dperjdefensor" [ 2021, 2026 ]
  , Tuple "dperjestatistico" [ 2019 ]
  , Tuple "dperjjuridico" [ 2019 ]
  , Tuple "dperjtecnico" [ 2019 ]
  , Tuple "dperjtecnicosuperior" [ 2019 ]
  , Tuple "dperoadministracao" [ 2015 ]
  , Tuple "dperoadministrador" [ 2025 ]
  , Tuple "dperocontabil" [ 2015, 2025 ]
  , Tuple "dperojuridico" [ 2015, 2025 ]
  , Tuple "dperooficial" [ 2015 ]
  , Tuple "dperoredacao" [ 2025 ]
  , Tuple "dperotecnicoadm" [ 2015, 2025 ]
  , Tuple "dperotecnicocontabil" [ 2015, 2025 ]
  , Tuple "dpersadministracao" [ 2023 ]
  , Tuple "dpersanalista" [ 2023 ]
  , Tuple "dperscontador" [ 2023 ]
  , Tuple "dperstecnico" [ 2023 ]
  , Tuple "dpgemsdefensor" [ 2022 ]
  , Tuple "dpgerjadministrador" [ 2014 ]
  , Tuple "dpgerjcontador" [ 2014 ]
  , Tuple "dpgerjdefensor" [ 2023 ]
  , Tuple "dpgerjestatistico" [ 2014 ]
  , Tuple "dpgerjjuridico" [ 2014 ]
  , Tuple "dpgerjtecnico" [ 2014 ]
  , Tuple "dpmtadministrador" [ 2015 ]
  , Tuple "dpmtadvogado" [ 2015 ]
  , Tuple "dpmtassistente" [ 2015 ]
  , Tuple "dpmtcontador" [ 2015 ]
  , Tuple "dpmtgabinete" [ 2015 ]
  , Tuple "ebserhadvogado" [ 2025 ]
  , Tuple "ebserhassistencial" [ 2025 ]
  , Tuple "ebserhassistente" [ 2025 ]
  , Tuple "ebserheconomia" [ 2025 ]
  , Tuple "ebserhgestao" [ 2025 ]
  , Tuple "ebserhmedico" [ 2025 ]
  , Tuple "ebserhmedico2" [ 2026 ]
  , Tuple "ebserhtecnicosaude" [ 2025 ]
  , Tuple "enamjuiz" [ 2024 ]
  , Tuple "enamjuizreaplicacao" [ 2024 ]
  , Tuple "epeadministracao" [ 2024 ]
  , Tuple "epeadvogado" [ 2024 ]
  , Tuple "epecontabilidade" [ 2024 ]
  , Tuple "epegovernanca" [ 2024 ]
  , Tuple "epepesquisa" [ 2024 ]
  , Tuple "eperh" [ 2024 ]
  , Tuple "fbnassistente" [ 2013 ]
  , Tuple "fbnassistentetarde" [ 2013 ]
  , Tuple "fbntecnico" [ 2013 ]
  , Tuple "fhemigadministrador" [ 2023 ]
  , Tuple "fhemigauxiliar" [ 2023 ]
  , Tuple "fhemigcontador" [ 2023 ]
  , Tuple "fhemigdireito" [ 2023 ]
  , Tuple "fpsadvogado" [ 2013 ]
  , Tuple "fpsanalista" [ 2013 ]
  , Tuple "fpsauditor" [ 2013 ]
  , Tuple "fpsauxiliar" [ 2013 ]
  , Tuple "fpsservicosgerais" [ 2013 ]
  , Tuple "funarteassistenteadm" [ 2014 ]
  , Tuple "funarteplanejamento" [ 2014 ]
  , Tuple "gestorsegurancario" [ 2025 ]
  , Tuple "ibgeanalista" [ 2016 ]
  , Tuple "ibgedesenvolvimento" [ 2016 ]
  , Tuple "ibgedisciplinar" [ 2016 ]
  , Tuple "ibgeeducacao" [ 2016 ]
  , Tuple "ibgeestatistica" [ 2016 ]
  , Tuple "ibgegestao" [ 2016 ]
  , Tuple "ibgelogistica" [ 2016 ]
  , Tuple "ibgeorcamento" [ 2016 ]
  , Tuple "ibgepessoal" [ 2016 ]
  , Tuple "ibgeprojetos" [ 2016 ]
  , Tuple "ibgetecnico" [ 2016 ]
  , Tuple "ineaadvogado" [ 2013 ]
  , Tuple "ineacontador" [ 2013 ]
  , Tuple "ineaestatistico" [ 2013 ]
  , Tuple "ineatecnico" [ 2013 ]
  , Tuple "iphananalista" [ 2025 ]
  , Tuple "jaboataoprofessori" [ 2023 ]
  , Tuple "jaboataoprofessorii" [ 2023 ]
  , Tuple "macaeanalista" [ 2024 ]
  , Tuple "macaeassistentesocial" [ 2024 ]
  , Tuple "macaeauditorfiscal" [ 2024 ]
  , Tuple "macaeauxiliar" [ 2024 ]
  , Tuple "macaecontador" [ 2024 ]
  , Tuple "macaecontrole" [ 2024 ]
  , Tuple "macaedentista" [ 2026 ]
  , Tuple "macaemedico" [ 2024 ]
  , Tuple "macaeprev" [ 2024 ]
  , Tuple "macaeprevadm" [ 2024 ]
  , Tuple "macaeprevarquivo" [ 2024 ]
  , Tuple "macaeprevassistente" [ 2024 ]
  , Tuple "macaeprevatuaria" [ 2024 ]
  , Tuple "macaeprevauditoria" [ 2024 ]
  , Tuple "macaeprevcontabil" [ 2024 ]
  , Tuple "macaeprevdireito" [ 2024 ]
  , Tuple "macaepreveconomia" [ 2024 ]
  , Tuple "macaeprevinformatica" [ 2024 ]
  , Tuple "macaeprevouvidoria" [ 2024 ]
  , Tuple "macaeprocurador" [ 2024 ]
  , Tuple "macaeprofessor" [ 2024 ]
  , Tuple "macaeprofessorc" [ 2024 ]
  , Tuple "macaetecnico" [ 2026 ]
  , Tuple "mpalanalista" [ 2018 ]
  , Tuple "mpalanalistajuridico" [ 2018 ]
  , Tuple "mpalauditor" [ 2018 ]
  , Tuple "mpalcontador" [ 2018 ]
  , Tuple "mpaltecnico" [ 2018 ]
  , Tuple "mpaltecnicoti" [ 2018 ]
  , Tuple "mpbaanalista" [ 2017 ]
  , Tuple "mpbaassistente" [ 2017 ]
  , Tuple "mpbaestatistico" [ 2017 ]
  , Tuple "mpbaletras" [ 2017 ]
  , Tuple "mpesadministrador" [ 2026 ]
  , Tuple "mpesagente" [ 2026 ]
  , Tuple "mpesatuarial" [ 2026 ]
  , Tuple "mpescontador" [ 2026 ]
  , Tuple "mpeseconomista" [ 2026 ]
  , Tuple "mpesestatistico" [ 2026 ]
  , Tuple "mpesinovacao" [ 2026 ]
  , Tuple "mpespromotor" [ 2025 ]
  , Tuple "mpgoanalistacontabil" [ 2022 ]
  , Tuple "mpgoanalistajuridico" [ 2022 ]
  , Tuple "mpgoassistente" [ 2022 ]
  , Tuple "mpgopromotor" [ 2022, 2024 ]
  , Tuple "mpgosecretario" [ 2022 ]
  , Tuple "mpmsanalista" [ 2013 ]
  , Tuple "mpmscontador" [ 2013 ]
  , Tuple "mpmsdireito" [ 2013 ]
  , Tuple "mpmsmotorista" [ 2013 ]
  , Tuple "mpmstecnico" [ 2013 ]
  , Tuple "mpmstecnicoadm" [ 2013 ]
  , Tuple "mpmstecnicoii" [ 2013 ]
  , Tuple "mpmtpromotor" [ 2026 ]
  , Tuple "mprjanalista" [ 2016, 2019, 2025 ]
  , Tuple "mprjnotificacao" [ 2016, 2025 ]
  , Tuple "mprjoficial" [ 2019 ]
  , Tuple "mprjprocessual" [ 2016, 2019, 2025 ]
  , Tuple "mprjpromotor" [ 2025, 2026 ]
  , Tuple "mprjtecnico" [ 2016, 2019, 2025 ]
  , Tuple "mpscadministracao" [ 2022 ]
  , Tuple "mpscanalista" [ 2022 ]
  , Tuple "mpscauxiliar" [ 2022 ]
  , Tuple "mpsccontabilidade" [ 2022 ]
  , Tuple "mpspanalista" [ 2023 ]
  , Tuple "mpspoficial" [ 2023 ]
  , Tuple "mpuanalistageral" [ 2025 ]
  , Tuple "mpuatuarial" [ 2025 ]
  , Tuple "mpudireito" [ 2025 ]
  , Tuple "mpueconomia" [ 2025 ]
  , Tuple "mpuperito" [ 2025 ]
  , Tuple "mpupolicia" [ 2025 ]
  , Tuple "mputecnicoadm" [ 2025 ]
  , Tuple "mreoficial" [ 2016 ]
  , Tuple "navbrasilpedagogo" [ 2026 ]
  , Tuple "niteroiagente" [ 2015, 2023 ]
  , Tuple "niteroiarquiteto" [ 2023 ]
  , Tuple "niteroicontador" [ 2015, 2024 ]
  , Tuple "niteroicontrole" [ 2024 ]
  , Tuple "niteroidireito" [ 2024 ]
  , Tuple "niteroifiscal" [ 2015, 2023 ]
  , Tuple "niteroigestao" [ 2024 ]
  , Tuple "niteroiposturas" [ 2015 ]
  , Tuple "nittransadministrador" [ 2025 ]
  , Tuple "nittransadvogado" [ 2025 ]
  , Tuple "nittransagente" [ 2025 ]
  , Tuple "nittransassistente" [ 2025 ]
  , Tuple "nittranscontador" [ 2025 ]
  , Tuple "novaiguacuanalista" [ 2024 ]
  , Tuple "novaiguacuauditor" [ 2024 ]
  , Tuple "novaiguacucontador" [ 2024 ]
  , Tuple "osascoagentefunerario" [ 2014 ]
  , Tuple "osascoagentetransito" [ 2014 ]
  , Tuple "osascoajudante" [ 2014 ]
  , Tuple "osascoanalistarh" [ 2014 ]
  , Tuple "osascoanestesista" [ 2014 ]
  , Tuple "osascoatendente" [ 2014 ]
  , Tuple "osascoauxiliarcopa" [ 2014 ]
  , Tuple "osascoauxiliarservicos" [ 2014 ]
  , Tuple "osascobibliotecario" [ 2014 ]
  , Tuple "osascocardiologista" [ 2014 ]
  , Tuple "osascocarpinteiro" [ 2014 ]
  , Tuple "osascodefesacivil" [ 2014 ]
  , Tuple "osascoenfermeiroobstetrico" [ 2014 ]
  , Tuple "osascofiscalposturas" [ 2014 ]
  , Tuple "osascofiscaltributario" [ 2014 ]
  , Tuple "osascoguardacivil" [ 2014 ]
  , Tuple "osascomotoristaambulancia" [ 2014 ]
  , Tuple "osascomotoristafuneraria" [ 2014 ]
  , Tuple "osascomotoristaleves" [ 2014 ]
  , Tuple "osascomotoristapesados" [ 2014 ]
  , Tuple "osascooficialadm" [ 2014 ]
  , Tuple "osascooficialescola" [ 2014 ]
  , Tuple "osascoprofessorauditiva" [ 2014 ]
  , Tuple "osascoprofessorpdi" [ 2014 ]
  , Tuple "osascoprofessorpebi" [ 2014 ]
  , Tuple "osascotecnicoenfermagem" [ 2014 ]
  , Tuple "osascovigia" [ 2014 ]
  , Tuple "pauliniaagente" [ 2016 ]
  , Tuple "pauliniacontador" [ 2016 ]
  , Tuple "pauliniadiretor" [ 2016 ]
  , Tuple "pauliniafiscal" [ 2016 ]
  , Tuple "pauliniaguarda" [ 2015 ]
  , Tuple "pauliniaprocurador" [ 2016 ]
  , Tuple "pbhagente" [ 2023 ]
  , Tuple "pbhanalistaadm" [ 2023 ]
  , Tuple "pbhanalistacontabil" [ 2023 ]
  , Tuple "pbhanalistaeconomia" [ 2023 ]
  , Tuple "pbhauditor" [ 2024 ]
  , Tuple "pbhauditoradm" [ 2024 ]
  , Tuple "pbhengenheiro" [ 2023 ]
  , Tuple "pcam" [ 2022 ]
  , Tuple "pcamescrivao" [ 2022 ]
  , Tuple "pcaminvestigador" [ 2022 ]
  , Tuple "pcamperito" [ 2022 ]
  , Tuple "pcmgdelegado" [ 2025 ]
  , Tuple "pcmginvestigador" [ 2025 ]
  , Tuple "pcmgmedico" [ 2025 ]
  , Tuple "pcmgperito" [ 2025 ]
  , Tuple "pcpidelegado" [ 2026 ]
  , Tuple "pcpragente" [ 2026 ]
  , Tuple "pcprdelegado" [ 2026 ]
  , Tuple "pcprpapiloscopista" [ 2026 ]
  , Tuple "pcrjauxiliar" [ 2022 ]
  , Tuple "pcrjinspetor" [ 2022 ]
  , Tuple "pcrjinvestigador" [ 2022 ]
  , Tuple "pcrjperito" [ 2021 ]
  , Tuple "pcrjtecnico" [ 2022 ]
  , Tuple "pcrnagente" [ 2021 ]
  , Tuple "pcrndelegado" [ 2021 ]
  , Tuple "pcscdelegado" [ 2024 ]
  , Tuple "pcscpsicologo" [ 2024 ]
  , Tuple "pgeacprocurador" [ 2026 ]
  , Tuple "pgeroadministrador" [ 2015 ]
  , Tuple "pgeroanalista" [ 2015 ]
  , Tuple "pgerocontador" [ 2015 ]
  , Tuple "pgerorelacoes" [ 2015 ]
  , Tuple "pgerotecnico" [ 2015 ]
  , Tuple "pgmniteroianalista" [ 2023 ]
  , Tuple "pgmniteroicontador" [ 2023 ]
  , Tuple "pgmniteroiprocurador" [ 2014, 2023 ]
  , Tuple "pgmniteroitecnico" [ 2023 ]
  , Tuple "pgmrioadministrativa" [ 2025 ]
  , Tuple "pgmrioanalista" [ 2025 ]
  , Tuple "pgmriogestao" [ 2025 ]
  , Tuple "pmacoficial" [ 2023 ]
  , Tuple "pmacsaude" [ 2023 ]
  , Tuple "pmamoficial" [ 2022 ]
  , Tuple "pmamsaude" [ 2022 ]
  , Tuple "pmamsoldado" [ 2022 ]
  , Tuple "pmcesoldado" [ 2021 ]
  , Tuple "pmerjcabo" [ 2025 ]
  , Tuple "pmerjmedico" [ 2025 ]
  , Tuple "pmerjoficial" [ 2021, 2024 ]
  , Tuple "pmerjsoldado" [ 2024 ]
  , Tuple "pmespcabo" [ 2023 ]
  , Tuple "pmespoficial" [ 2021, 2025 ]
  , Tuple "pmespsoldado" [ 2022, 2024, 2025 ]
  , Tuple "pmfadministrador" [ 2014 ]
  , Tuple "pmffiscal" [ 2014 ]
  , Tuple "pmpboficial" [ 2021 ]
  , Tuple "pmtocadete" [ 2025 ]
  , Tuple "pmtomusico" [ 2025 ]
  , Tuple "pmtopraca" [ 2025 ]
  , Tuple "prefsjcguarda" [ 2023, 2024 ]
  , Tuple "procempaadvogado" [ 2014 ]
  , Tuple "procempaassistente" [ 2014 ]
  , Tuple "procempacontador" [ 2014 ]
  , Tuple "procempafinanceiro" [ 2014 ]
  , Tuple "procempalogistica" [ 2014 ]
  , Tuple "procemparh" [ 2014 ]
  , Tuple "receita" [ 2023 ]
  , Tuple "recifeagente" [ 2015 ]
  , Tuple "recifeanalista" [ 2014 ]
  , Tuple "recifeauditor" [ 2014 ]
  , Tuple "recifeauditorb" [ 2014 ]
  , Tuple "rfbauditor" [ 2023 ]
  , Tuple "rfbformacao" [ 2025 ]
  , Tuple "salvadoragentefiscal" [ 2019 ]
  , Tuple "salvadoranalista" [ 2019 ]
  , Tuple "salvadorcoordenador" [ 2026 ]
  , Tuple "salvadorespecialista" [ 2019 ]
  , Tuple "salvadorfiscal" [ 2019 ]
  , Tuple "salvadorguarda" [ 2019 ]
  , Tuple "salvadorprofessor" [ 2019, 2026 ]
  , Tuple "salvadortecnico" [ 2019 ]
  , Tuple "salvadortransito" [ 2019 ]
  , Tuple "santoandreagente" [ 2022 ]
  , Tuple "saolourencoprofessor" [ 2024 ]
  , Tuple "saolourencoprofessormulti" [ 2024 ]
  , Tuple "sasdhassistente" [ 2018 ]
  , Tuple "sasdhauxiliar" [ 2018 ]
  , Tuple "seadapauxiliar" [ 2022 ]
  , Tuple "seadapcuidador" [ 2022 ]
  , Tuple "seadappedagogo" [ 2023 ]
  , Tuple "seadapperito" [ 2022 ]
  , Tuple "seadapprofessor" [ 2022 ]
  , Tuple "seadaptecnico" [ 2022 ]
  , Tuple "seadaptradutor" [ 2022 ]
  , Tuple "seadseespecialista" [ 2025 ]
  , Tuple "seadsemodulo1" [ 2026 ]
  , Tuple "seadsemodulo4" [ 2026 ]
  , Tuple "seadsemodulo5" [ 2026 ]
  , Tuple "seapbaagente" [ 2024 ]
  , Tuple "seapprauditor" [ 2025 ]
  , Tuple "seapprauditortarde" [ 2025 ]
  , Tuple "seasicanalista" [ 2025 ]
  , Tuple "secadtoprofessor" [ 2023 ]
  , Tuple "seducamassistente" [ 2014 ]
  , Tuple "seducamcontador" [ 2014 ]
  , Tuple "seducamestatistico" [ 2014 ]
  , Tuple "seducammerendeiro" [ 2014 ]
  , Tuple "seducamprofessor" [ 2014 ]
  , Tuple "seecrnprofessor" [ 2025 ]
  , Tuple "seemganalista" [ 2023 ]
  , Tuple "seemginspetor" [ 2023 ]
  , Tuple "seemgprofessor" [ 2023 ]
  , Tuple "seemgtecnico" [ 2023 ]
  , Tuple "seepeespecial" [ 2016 ]
  , Tuple "seepeespecialsuperior" [ 2016 ]
  , Tuple "seepeprofissional" [ 2016 ]
  , Tuple "sefazamanalistati" [ 2022 ]
  , Tuple "sefazamarrecadacao" [ 2022 ]
  , Tuple "sefazamassistente" [ 2022 ]
  , Tuple "sefazamauditorfinancas" [ 2022, 2024 ]
  , Tuple "sefazamauditorfinancasp2" [ 2022 ]
  , Tuple "sefazamauditorfiscal" [ 2022 ]
  , Tuple "sefazamauditorfiscalp2" [ 2022 ]
  , Tuple "sefazamtecnico" [ 2022 ]
  , Tuple "sefazamtecnicop2" [ 2022 ]
  , Tuple "sefazbaagente" [ 2022 ]
  , Tuple "sefazbaagenteti" [ 2022 ]
  , Tuple "sefazbaagentetrib" [ 2022 ]
  , Tuple "sefazes" [ 2021 ]
  , Tuple "sefazesconsultor" [ 2022 ]
  , Tuple "sefazesconsultorcontabil" [ 2022 ]
  , Tuple "sefazesconsultoreconomia" [ 2022 ]
  , Tuple "sefazmtfiscal" [ 2023 ]
  , Tuple "sefazmtfiscaltarde" [ 2023 ]
  , Tuple "sefinroauditor" [ 2018 ]
  , Tuple "sefinrocontador" [ 2018 ]
  , Tuple "sefinrotecnico" [ 2018 ]
  , Tuple "sefmgauditor" [ 2023 ]
  , Tuple "sefmgauditoria" [ 2023 ]
  , Tuple "sefmgtributacao" [ 2023 ]
  , Tuple "segepmaauxiliar" [ 2012 ]
  , Tuple "segepmadelegado" [ 2012 ]
  , Tuple "segepmaescrivao" [ 2012 ]
  , Tuple "segepmainvestigador" [ 2012 ]
  , Tuple "segepmasoldado" [ 2012 ]
  , Tuple "sejapmaagente" [ 2013 ]
  , Tuple "semadassistente" [ 2022 ]
  , Tuple "semadassistente30h" [ 2022 ]
  , Tuple "semadcondutor" [ 2022 ]
  , Tuple "semadmedico" [ 2022 ]
  , Tuple "semadmotolancia" [ 2022 ]
  , Tuple "semusniagente" [ 2025 ]
  , Tuple "semusnijuridico" [ 2025 ]
  , Tuple "senadoadvogado" [ 2022 ]
  , Tuple "senadoanalista" [ 2022 ]
  , Tuple "senadoanalistacontabil" [ 2022 ]
  , Tuple "senadoanalistaprocesso" [ 2022 ]
  , Tuple "senadoconsultorcivil" [ 2022 ]
  , Tuple "senadoconsultorconstitucional" [ 2022 ]
  , Tuple "senadoconsultordh" [ 2022 ]
  , Tuple "senadoconsultoreconomico" [ 2022 ]
  , Tuple "senadoconsultorfinanceiro" [ 2022 ]
  , Tuple "senadoconsultorpenal" [ 2022 ]
  , Tuple "senadoconsultorprevidencia" [ 2022 ]
  , Tuple "senadoconsultorpronunciamentos" [ 2022 ]
  , Tuple "senadoconsultortrabalho" [ 2022 ]
  , Tuple "senadoconsultortributario" [ 2022 ]
  , Tuple "senadopolicial" [ 2022 ]
  , Tuple "senadoredacao" [ 2022 ]
  , Tuple "seplagniteroianalista" [ 2018 ]
  , Tuple "seplagniteroiauditor" [ 2018 ]
  , Tuple "seplagniteroicontroladoria" [ 2018 ]
  , Tuple "seplagniteroigovernanca" [ 2018 ]
  , Tuple "seplagniteroiinovacao" [ 2018 ]
  , Tuple "seplagniteroiintegridade" [ 2018 ]
  , Tuple "seplagniteroipoliticas" [ 2018 ]
  , Tuple "seplagniteroiprocessos" [ 2018 ]
  , Tuple "seplagniteroiti" [ 2018 ]
  , Tuple "sepogroanalista" [ 2017 ]
  , Tuple "sepogroespecialista" [ 2017 ]
  , Tuple "sepogroformacaoanalista" [ 2018 ]
  , Tuple "sepogroformacaoanalistati" [ 2018 ]
  , Tuple "sepogroformacaoespecialista" [ 2018 ]
  , Tuple "sepogroformacaotecnico" [ 2018 ]
  , Tuple "sepogroformacaotecnicoti" [ 2018 ]
  , Tuple "sepogrotecnico" [ 2017 ]
  , Tuple "sepogrotecnicoti" [ 2017 ]
  , Tuple "sesmtadministrador" [ 2024 ]
  , Tuple "sesmtadvogado" [ 2024 ]
  , Tuple "sesmtcontador" [ 2024 ]
  , Tuple "sesmtestatistico" [ 2024 ]
  , Tuple "sesmttecnico" [ 2024 ]
  , Tuple "sestoadministrador" [ 2026 ]
  , Tuple "sestoassistente" [ 2026 ]
  , Tuple "sestoexecutivo" [ 2026 ]
  , Tuple "sestogestor" [ 2026 ]
  , Tuple "sjcadministracao" [ 2025 ]
  , Tuple "sjcagente" [ 2023 ]
  , Tuple "sjcanalista" [ 2024 ]
  , Tuple "sjcanalistaadm" [ 2024 ]
  , Tuple "sjcanalistacontabil" [ 2024 ]
  , Tuple "sjcanalistadireito" [ 2024 ]
  , Tuple "sjcanalistasaude" [ 2025 ]
  , Tuple "sjcassistente" [ 2024, 2025 ]
  , Tuple "sjcauditor" [ 2024 ]
  , Tuple "sjccontabeis" [ 2025 ]
  , Tuple "sjcprocurador" [ 2024 ]
  , Tuple "sjcprofessor" [ 2026 ]
  , Tuple "sjcprofessori" [ 2023 ]
  , Tuple "sjcprofessorii" [ 2023 ]
  , Tuple "sjcsaudeanalista" [ 2023 ]
  , Tuple "sjcsaudetecnico" [ 2023 ]
  , Tuple "sjcservicos" [ 2024 ]
  , Tuple "sjctecnico" [ 2024 ]
  , Tuple "sjctecnicosaude" [ 2025 ]
  , Tuple "smespprofessor" [ 2023 ]
  , Tuple "smespprofessorinfantil" [ 2023 ]
  , Tuple "smfcuiabaauditor" [ 2024 ]
  , Tuple "smfcuiabadireito" [ 2024 ]
  , Tuple "smfcuiabagestao" [ 2024 ]
  , Tuple "smfrjanalista" [ 2023 ]
  , Tuple "smfrjanalistafinanceiro" [ 2023 ]
  , Tuple "smfrjfiscal" [ 2023 ]
  , Tuple "smfrjfiscaltributario" [ 2023 ]
  , Tuple "sspamassistente" [ 2015, 2022 ]
  , Tuple "sspamtecnico" [ 2015, 2022 ]
  , Tuple "stnauditor" [ 2024 ]
  , Tuple "stnauditorcontabil" [ 2024 ]
  , Tuple "stnauditorcontratacoes" [ 2024 ]
  , Tuple "stnauditoreconomia" [ 2024 ]
  , Tuple "sudeneadministracao" [ 2013 ]
  , Tuple "sudeneagente" [ 2013 ]
  , Tuple "sudenecontador" [ 2013 ]
  , Tuple "sudenecontrole" [ 2013 ]
  , Tuple "sudeneestatistico" [ 2013 ]
  , Tuple "sudenejuridico" [ 2013 ]
  , Tuple "tceamauditor" [ 2021 ]
  , Tuple "tceamauditorgov" [ 2021 ]
  , Tuple "tceamauditormpc" [ 2021 ]
  , Tuple "tcebaanalista" [ 2013 ]
  , Tuple "tcebaauditor" [ 2023 ]
  , Tuple "tceesauditor" [ 2023 ]
  , Tuple "tceesconselheiro" [ 2023 ]
  , Tuple "tcegocontabil" [ 2024 ]
  , Tuple "tcegocontrole" [ 2024 ]
  , Tuple "tcegojuridico" [ 2024 ]
  , Tuple "tcepaadministracao" [ 2024 ]
  , Tuple "tcepaatuaria" [ 2024 ]
  , Tuple "tcepaauxiliartecnico" [ 2024 ]
  , Tuple "tcepacontador" [ 2024 ]
  , Tuple "tcepadados" [ 2024 ]
  , Tuple "tcepaeconomia" [ 2024 ]
  , Tuple "tcepafiscalcontabil" [ 2024 ]
  , Tuple "tcepafiscaldireito" [ 2024 ]
  , Tuple "tcepagestao" [ 2024 ]
  , Tuple "tcepajuridico" [ 2024 ]
  , Tuple "tcepeanalista" [ 2025, 2026 ]
  , Tuple "tcepeauditor" [ 2025 ]
  , Tuple "tcepegestao" [ 2025, 2026 ]
  , Tuple "tcepejulgamento" [ 2025 ]
  , Tuple "tcepeprocurador" [ 2025 ]
  , Tuple "tcepiassistente" [ 2021 ]
  , Tuple "tcepiauditor" [ 2021, 2025 ]
  , Tuple "tcerjauditor" [ 2015 ]
  , Tuple "tcerranalista" [ 2025 ]
  , Tuple "tcerratuarial" [ 2025 ]
  , Tuple "tcerrauditor" [ 2025 ]
  , Tuple "tcerrconselheiro" [ 2025 ]
  , Tuple "tcerrcontabeis" [ 2025 ]
  , Tuple "tcerrdados" [ 2025 ]
  , Tuple "tcerrjuridicas" [ 2025 ]
  , Tuple "tcerrtecnico" [ 2025 ]
  , Tuple "tcescadministracao" [ 2026 ]
  , Tuple "tcescatuaria" [ 2026 ]
  , Tuple "tcesccontabil" [ 2026 ]
  , Tuple "tcescdireito" [ 2026 ]
  , Tuple "tcesceconomia" [ 2026 ]
  , Tuple "tcescti" [ 2026 ]
  , Tuple "tceseanalista" [ 2015 ]
  , Tuple "tcespagente" [ 2023 ]
  , Tuple "tcespauxiliar" [ 2023 ]
  , Tuple "tcetoanalista" [ 2022 ]
  , Tuple "tcetoanalistacontabil" [ 2022 ]
  , Tuple "tcetoanalistadireito" [ 2022 ]
  , Tuple "tcetoanalistaletras" [ 2022 ]
  , Tuple "tcetoassistente" [ 2022 ]
  , Tuple "tcetoauditor" [ 2022 ]
  , Tuple "tcetoauditoradministracao" [ 2022 ]
  , Tuple "tcetoauditorcontabil" [ 2022 ]
  , Tuple "tcetoauditordireito" [ 2022 ]
  , Tuple "tcmspadministracao" [ 2015 ]
  , Tuple "tcmspcontabil" [ 2015 ]
  , Tuple "tcmspeconomia" [ 2015 ]
  , Tuple "tcmspformacao" [ 2015, 2016, 2017, 2023 ]
  , Tuple "tcmspjuridico" [ 2015 ]
  , Tuple "tcuauditor" [ 2022 ]
  , Tuple "tjalanalista" [ 2018 ]
  , Tuple "tjalestatistico" [ 2018 ]
  , Tuple "tjaloficial" [ 2018 ]
  , Tuple "tjaltecnico" [ 2018 ]
  , Tuple "tjamadministrador" [ 2013 ]
  , Tuple "tjamadvogado" [ 2013 ]
  , Tuple "tjamanalista" [ 2013 ]
  , Tuple "tjamassistente" [ 2013 ]
  , Tuple "tjamassistentetecnico" [ 2013 ]
  , Tuple "tjamauxiliar" [ 2013 ]
  , Tuple "tjamjuiz" [ 2013 ]
  , Tuple "tjamoficial" [ 2013 ]
  , Tuple "tjapadministrador" [ 2024 ]
  , Tuple "tjapanalista" [ 2024 ]
  , Tuple "tjapcontador" [ 2024 ]
  , Tuple "tjapcontrole" [ 2024 ]
  , Tuple "tjapestatistico" [ 2024 ]
  , Tuple "tjapjuiz" [ 2022 ]
  , Tuple "tjapmandados" [ 2024 ]
  , Tuple "tjaptecnico" [ 2024 ]
  , Tuple "tjbaanalistaadm" [ 2015 ]
  , Tuple "tjbaanalistaadministracao" [ 2015 ]
  , Tuple "tjbaanalistajud" [ 2015 ]
  , Tuple "tjbacontador" [ 2015 ]
  , Tuple "tjbaescrevente" [ 2015 ]
  , Tuple "tjbaestatistico" [ 2015 ]
  , Tuple "tjbatecnicoadm" [ 2015 ]
  , Tuple "tjcejuiz" [ 2025 ]
  , Tuple "tjcetecnico" [ 2019 ]
  , Tuple "tjcetecnicoadm" [ 2019 ]
  , Tuple "tjdft" [ 2022 ]
  , Tuple "tjdftadministracao" [ 2022 ]
  , Tuple "tjdftcontador" [ 2022 ]
  , Tuple "tjdftdados" [ 2022 ]
  , Tuple "tjdftestatistico" [ 2022 ]
  , Tuple "tjdftoficial" [ 2022 ]
  , Tuple "tjdfttecnico" [ 2022 ]
  , Tuple "tjescartorios" [ 2025 ]
  , Tuple "tjescartoriosprovimento" [ 2025 ]
  , Tuple "tjesjuiz" [ 2023 ]
  , Tuple "tjgoadministrador" [ 2014 ]
  , Tuple "tjgoanalista" [ 2014 ]
  , Tuple "tjgoapoio" [ 2014 ]
  , Tuple "tjgocontador" [ 2014 ]
  , Tuple "tjgojuiz" [ 2023, 2026 ]
  , Tuple "tjgooficial" [ 2014 ]
  , Tuple "tjmsanalista" [ 2022, 2024, 2026 ]
  , Tuple "tjmsanalistameio" [ 2024 ]
  , Tuple "tjmscartorios" [ 2026 ]
  , Tuple "tjmscartoriosremocao" [ 2026 ]
  , Tuple "tjmscontador" [ 2024 ]
  , Tuple "tjmsestatistico" [ 2024 ]
  , Tuple "tjmsjuiz" [ 2023, 2025 ]
  , Tuple "tjmtadministracao" [ 2024 ]
  , Tuple "tjmtanalista" [ 2024 ]
  , Tuple "tjmtcontador" [ 2024 ]
  , Tuple "tjmtjuiz" [ 2024 ]
  , Tuple "tjmtoficial" [ 2024 ]
  , Tuple "tjmttecnico" [ 2024 ]
  , Tuple "tjpejuiz" [ 2022, 2024, 2026 ]
  , Tuple "tjpiadministrativo" [ 2015 ]
  , Tuple "tjpiauditor" [ 2015 ]
  , Tuple "tjpicontador" [ 2015 ]
  , Tuple "tjpiescrivao" [ 2015 ]
  , Tuple "tjpijudicial" [ 2015 ]
  , Tuple "tjpioficial" [ 2015 ]
  , Tuple "tjprjuiz" [ 2021, 2023, 2026 ]
  , Tuple "tjrjanalista" [ 2026 ]
  , Tuple "tjrjassistente" [ 2014 ]
  , Tuple "tjrjcomissario" [ 2014, 2026 ]
  , Tuple "tjrjcontador" [ 2026 ]
  , Tuple "tjrjoficial" [ 2014, 2026 ]
  , Tuple "tjrjtecnico" [ 2014, 2026 ]
  , Tuple "tjrnanalista" [ 2023 ]
  , Tuple "tjrncontador" [ 2023 ]
  , Tuple "tjrnoficial" [ 2023 ]
  , Tuple "tjrntecnico" [ 2023 ]
  , Tuple "tjroadministrador" [ 2015 ]
  , Tuple "tjrocontador" [ 2015 ]
  , Tuple "tjroeconomista" [ 2015 ]
  , Tuple "tjroestatistico" [ 2015 ]
  , Tuple "tjrooficial" [ 2015 ]
  , Tuple "tjrotecnico" [ 2015 ]
  , Tuple "tjrradvogado" [ 2024 ]
  , Tuple "tjrranalista" [ 2024 ]
  , Tuple "tjrrcontador" [ 2024 ]
  , Tuple "tjrrestatistico" [ 2024 ]
  , Tuple "tjrrtecnico" [ 2024 ]
  , Tuple "tjrsanalista" [ 2025 ]
  , Tuple "tjrsanalistajud" [ 2025 ]
  , Tuple "tjrsoficial" [ 2020 ]
  , Tuple "tjrstecnico" [ 2025 ]
  , Tuple "tjscanalista" [ 2015, 2018 ]
  , Tuple "tjscanalistaadm" [ 2024 ]
  , Tuple "tjscanalistajuridico" [ 2018, 2024 ]
  , Tuple "tjsccartorios" [ 2021 ]
  , Tuple "tjsccartoriosremocao" [ 2021 ]
  , Tuple "tjscjuiz" [ 2022, 2024, 2025 ]
  , Tuple "tjscjuiz2" [ 2024 ]
  , Tuple "tjscoficial" [ 2018, 2024 ]
  , Tuple "tjscoficialinfancia" [ 2018 ]
  , Tuple "tjsctecnico" [ 2015, 2018, 2024 ]
  , Tuple "tjseanalista" [ 2023 ]
  , Tuple "tjsecartorios" [ 2023 ]
  , Tuple "tjsecartoriosremocao" [ 2023 ]
  , Tuple "tjseestatistico" [ 2023 ]
  , Tuple "tjsejuiz" [ 2024 ]
  , Tuple "tjsetecnico" [ 2023 ]
  , Tuple "tjtocontador" [ 2022 ]
  , Tuple "tjtoinformatica" [ 2022 ]
  , Tuple "tjtojuiz" [ 2025 ]
  , Tuple "tjtotecnico" [ 2022 ]
  , Tuple "trf1administrativo" [ 2024 ]
  , Tuple "trf1agente" [ 2024 ]
  , Tuple "trf1contador" [ 2024 ]
  , Tuple "trf1dados" [ 2024 ]
  , Tuple "trf1inspetor" [ 2024 ]
  , Tuple "trf1judiciaria" [ 2024 ]
  , Tuple "trf1juiz" [ 2025 ]
  , Tuple "trf1juiz2" [ 2023 ]
  , Tuple "trf1oficial" [ 2024 ]
  , Tuple "trf1tecnico" [ 2024 ]
  , Tuple "trf1tecnicocontabil" [ 2024 ]
  , Tuple "trf2juiz" [ 2026 ]
  , Tuple "trf3juiz" [ 2025 ]
  , Tuple "trf5juiz" [ 2025 ]
  , Tuple "trf6juiz" [ 2025 ]
  , Tuple "trt13" [ 2022 ]
  , Tuple "trt13analistaadm" [ 2022 ]
  , Tuple "trt13contador" [ 2022 ]
  , Tuple "trt13estatistico" [ 2022 ]
  , Tuple "trt13oficial" [ 2022 ]
  , Tuple "trt13policial" [ 2022 ]
  , Tuple "trt13tecnico" [ 2022 ]
  , Tuple "trt16" [ 2022 ]
  , Tuple "trt16analista" [ 2022 ]
  , Tuple "trt16contador" [ 2022 ]
  , Tuple "trt16estatistico" [ 2022 ]
  , Tuple "trt16oficial" [ 2022 ]
  , Tuple "trt16tecnico" [ 2022 ]
  , Tuple "trt24administrativo" [ 2025 ]
  , Tuple "trt24analista" [ 2025 ]
  , Tuple "trt24contabilidade" [ 2025 ]
  , Tuple "trt24estatistica" [ 2025 ]
  , Tuple "trt24oficial" [ 2025 ]
  , Tuple "trt24tecnico" [ 2025 ]
  , Tuple "trtscadministrativo" [ 2017 ]
  , Tuple "trtscanalista" [ 2017 ]
  , Tuple "trtscoficial" [ 2017 ]
  , Tuple "trtsctecnico" [ 2017 ]
  , Tuple "vitoriaanalista" [ 2024 ]
  , Tuple "vitoriaauditor" [ 2024 ]
  , Tuple "vitoriaauditorcontabil" [ 2024 ]
  , Tuple "vitoriaauditorjuridico" [ 2024 ]
  , Tuple "vitoriacontador" [ 2024 ]
  , Tuple "vitoriaestatistico" [ 2024 ]
  , Tuple "vitoriaguarda" [ 2024 ]
  , Tuple "vitoriaprocurador" [ 2024 ]
  , Tuple "vitoriaprofessor" [ 2024 ]
  ]
