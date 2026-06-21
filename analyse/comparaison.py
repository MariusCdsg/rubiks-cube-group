

from scipy.stats import binom
import matplotlib.pyplot as plt
import pandas as pd
import numpy as np
import math

dfs = {}
disponible = sorted([2,3,4,6,8,10,12,14,16,20,30] + [5,7,9,11,13,17])

for n in disponible:
    dfn = pd.read_csv(f"../exports/resultatsn{n}.txt")
    # dfn = pd.read_csv(f"additional5.txt",
    # dfn = pd.read_csv("additional3.txt",
    # dfn = pd.read_csv("comparaison3casse.txt",
    # dfn = pd.read_csv("comparaison3.txt",
    sep=",",
    decimal=",",
    comment="#",
    names=["n", "ordre"],
    header=None,
    )

    dfs[n] = dfn


def statistiques_ordres():
    ns = []

    medianes = []
    p90 = []
    p99 = []
    p999 = []
    maximums = []

    
    for n in disponible:
        if n<17:

            ordre = dfs[n]["ordre"].dropna()

            ns.append(n)

            medianes.append(np.percentile(ordre, 50))
            p90.append(np.percentile(ordre, 90))
            p99.append(np.percentile(ordre, 99))
            p999.append(np.percentile(ordre, 99.9))
            maximums.append(ordre.max())

    fig, ax = plt.subplots(figsize=(10, 6))

    ax.plot(ns, medianes, "o-", label="Médiane")
    # ax.plot(ns, p90, "s-", label="90 %")
    ax.plot(ns, p99, "^-", label="99 %")
    # ax.plot(ns, p999, "d-", label="99.9 %")
    ax.plot(ns, maximums, "*-", label="Maximum")

    ax.set_yscale("log")

    ax.set_xlabel("n")
    ax.set_ylabel("Ordre")
    ax.set_title("Ordres maximal, 90ème centile, médiane, en fonction de n")
    ax.grid(True, which="both", alpha=0.3)
    ax.legend()

    plt.tight_layout()
    # plt.savefig("ordres_max3.png")
    plt.show()

# statistiques_ordres()

data_recopie = {
    1: 1,
    2: 170911549183,
    3: 33894540622394,
    4: 4346957030144256,
    5: 133528172514624,
    6: 140621059298755526,
    7: 153245517148800,
    8: 294998638981939200,
    9: 55333752398428896,
    10: 65250897836352192,
    11: 44590694400,
    12: 2330232827455554048,
    14: 23298374383021440,
    15: 14385471333209856,
    16: 150731886270873600,
    18: 520622849158124832,
    20: 198732245664927744,
    21: 39337151559333120,
    22: 927085127270400,
    24: 3293932519796244480,
    28: 97419760907673600,
    30: 2033284208966740224,
    33: 15874019662233600,
    35: 65526218912563200,
    36: 3186202597973176320,
    40: 1136258380254412800,
    42: 737199776831097600,
    44: 100120377950208000,
    45: 197329441659727104,
    48: 911497647410380800,
    55: 4854321355161600,
    56: 671205306846412800,
    60: 4601524692892925952,
    63: 264371433705308160,
    66: 404051175250329600,
    70: 353490834273730560,
    72: 1681092660339671040,
    77: 187238109413376000,
    80: 13349383726694400,
    84: 1697725818678067200,
    90: 1925069051617383168,
    99: 104367909135974400,
    105: 232824419423354880,
    110: 4854321355161600,
    112: 128726200221696000,
    120: 1947044011463147520,
    126: 425696352223887360,
    132: 637129677854960000,
    140: 223125413717606400,
    144: 714192029378150400,
    154: 187238109413376000,
    165: 213590139627110400,
    168: 1050269239266508800,
    180: 2453889005738311680,
    198: 759701292082790400,
    210: 1339232732046950400,
    231: 374476218826752000,
    240: 407156203664179200,
    252: 689877080447385600,
    280: 68653973451571200,
    315: 99309879652515840,
    330: 213590139627110400,
    336: 257452400443392000,
    360: 571019888909352960,
    420: 961155628321996800,
    462: 374476218826752000,
    495: 174755568785817600,
    504: 238381852262400000,
    630: 395380140162416640,
    720: 120144453540249600,
    840: 240288907080499200,
    990: 174755568785817600,
    1260: 51490480088678400,
}

data_recalcul = {
    4: 4346957030144256,
    12: 2330232827455554048,
    28: 97419760907673600,
    20: 151839445189791744,
    8: 294998638981939200,
    140: 223125413717606400,
    60: 4199961633799421952,
    40: 835897246403788800,
    36: 3768152294808760320,
    24: 3293932519796244480,
    16: 150731886270873600,
    44: 100120377950208000,
    84: 1697725818678067200,
    420: 961155628321996800,
    120: 1947044011463147520,
    48: 911497647410380800,
    132: 637129677864960000,
    6: 140621059298755526,
    21: 39337151559333120,
    42: 737199776831097600,
    3: 33894540622394,
    15: 14385471333209856,
    30: 1373347158867028224,
    105: 232824419423354880,
    210: 1053174509332070400,
    9: 55333752398428896,
    18: 1371824848124089632,
    33: 15874019662233600,
    66: 404051175250329600,
    63: 264371433705308160,
    126: 854783686296207360,
    45: 197329441659727104,
    90: 1764876446897050368,
    72: 1981453794190295040,
    315: 99309879652515840,
    630: 395380140162416640,
    180: 2320395168471367680,
    360: 571019888909352960,
    144: 714192029378150400,
    99: 104367909135974400,
    198: 759701292082790400,
    252: 689877080447385600,
    10: 34178553690432192,
    35: 65526218912563200,
    70: 210461722916290560,
    5: 133528172514624,
    80: 13349383726694400,
    55: 4854321355161600,
    110: 4854321355161600,
    240: 407156203664179200,
    165: 213590139627110400,
    330: 213590139627110400,
    2: 170911549183,
    7: 153245517148800,
    14: 23298374383021440,
    1: 1,
    11: 44590694400,
    22: 927085127270400,
    720: 120144453540249600,
    495: 174755568785817600,
    990: 174755568785817600,
    1260: 51490480088678400,
    56: 671205306846412800,
    280: 68653973451571200,
    168: 1050269239266508800,
    112: 128726200221696000,
    77: 187238109413376000,
    154: 187238109413376000,
    840: 240288907080499200,
    336: 257452400443392000,
    231: 374476218826752000,
    462: 374476218826752000,
    504: 238381852262400000
}


def comparaison_loglog(df, theorie):

    obs = df["ordre"].value_counts().sort_index()

    x = np.array(sorted(set(theorie.keys()) | set(obs.index)), dtype=float)

    y_theo = np.array([theorie.get(int(k), 0) for k in x], dtype=float)
    y_obs  = np.array([obs.get(int(k), 0) for k in x], dtype=float)

    s1 = y_theo.sum()
    s2 = y_obs.sum()
    if s1 > 0:
        y_theo = y_theo / s1
    if s2 > 0:
        y_obs = y_obs / s2

    mask = (x > 0) & (y_theo > 0) & (y_obs > 0)

    plt.figure(figsize=(8, 6))
    plt.loglog(x[mask], y_theo[mask], "o-", label="Théorie")
    plt.loglog(x[mask], y_obs[mask], "s-", label="Expérience")

    plt.xlabel("ordre")
    plt.ylabel("fréquence")
    plt.title("Comparaison théorie / expérience")
    plt.grid(True, which="both", alpha=0.3)
    plt.legend()
    plt.tight_layout()
    # plt.savefig("distributions.png")
    plt.show()



def distribution_loglog(df_n, titre=None, savepath=None):
    # Comptage des ordres
    obs = df_n["ordre"].value_counts().sort_index()

    x = np.array(obs.index, dtype=float)
    y_obs = np.array(obs.values, dtype=float)

    # Normalisation en fréquences
    total = y_obs.sum()
    if total > 0:
        y_obs = y_obs / total

    # On enlève les valeurs non positives pour le log-log
    mask = (x > 0) & (y_obs > 0)

    plt.figure(figsize=(8, 6))
    plt.loglog(x[mask], y_obs[mask], "s-")

    plt.xlabel("ordre")
    plt.ylabel("fréquence")
    plt.title(titre if titre is not None else "Distribution des ordres en log-log")
    plt.grid(True, which="both", alpha=0.3)
    plt.legend()
    plt.tight_layout()
    
    plt.savefig("distibution_n.png")

    if savepath is not None:
        plt.savefig(savepath, dpi=300, bbox_inches="tight")

    plt.show()


n = 20
distribution_loglog(dfs[n], titre=f"Distribution des ordres pour n = {n}")

def somme_dict(dict):
    sum = 0
    for key in dict.keys():
        sum += dict[key]
    return sum


card_cube = math.factorial(8) * math.factorial(12) * 2**10 * 3**7
# assert(somme_dict(data_recopie) - card_cube == 0)
# exactement -100 00000

assert(somme_dict(data_recalcul) - card_cube == 0)

def bernouilli_sup(n,p,m):
    return binom.sf(m - 1, n, p)   # P(X >= m)

def estimation(data, ordre):

    n = len(dfn)
    frequence = data[ordre] / n
    frequence = data[ordre] / somme_dict(data)
    nb_observation = frequence * n
    nb_observation = len(dfn[dfn["ordre"] == ordre])

    estimation = bernouilli_sup(n, frequence, nb_observation)

    return estimation


def ecart_quadratique(data):

    n = len(dfn)
    somme = 0
    nb_configuration = somme_dict(data)
    k_effective = 0
    for ordre in data.keys():
        nb_observation = len(dfn[dfn["ordre"] == ordre])
        nb_attendu = n * data[ordre]/nb_configuration

        k_effective += 1

        ajout = (nb_observation - nb_attendu) ** 2 / nb_attendu

        somme += ajout

    return somme, k_effective

# print(f"ecart quadratique : {ecart_quadratique(data_recopie)}")
# print(f"ecart quadratique : {ecart_quadratique(data_recalcul)}")

def markov(data):

    q_obs, k_effective = ecart_quadratique()
    return (k_effective-1) / q_obs
    

