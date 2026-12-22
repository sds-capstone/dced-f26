import numpy as np
import pandas as pd


from sklearn.preprocessing import StandardScaler, PowerTransformer
from sklearn.cluster import AgglomerativeClustering
from sklearn.metrics import silhouette_score
from scipy.stats import kruskal


# assigning variables and constants

SEED = 76

demographic_vars = [
    'American Indian/Alaskan Native Enrolled',
    'Asian Enrolled',
    'Black/African-American Enrolled',
    'Children in Foster Care Enrolled',
    'Economically Disadvantaged Enrolled',
    'English Learners Enrolled',
    'Hispanic/Latino of Any Race Enrolled',
    'Homeless Enrolled',
    'Military Connected Enrolled',
    'Native Hawaiian/Other Pacific Islander Enrolled',
    'Students with Disabilities Enrolled',
    'Two or More Races Enrolled',
    'White Enrolled',
    'Overage Enrolled'
]

outcome_vars = [
    'Four-Year Graduation Rate',
    'Five-Year Graduation Rate',
    '6-Month Postsecondary Enrollment (2023-24 Graduates)',
    'Percent 3rd Graders Meeting or Exceeding ELA Requirements',
    'Percent 8th Graders Meeting or Exceeding Algebra Requirements',
    'Chronically Absent (K-12)',
    'Chronically Truant (Compulsory Age)',
    'CLASS - Pre-K Classroom Organization',
    'CLASS - Pre-K Emotional Support',
    'CLASS - Pre-K Instructional Support'
]

skewed_features = [
    'White Enrolled',
    'Two or More Races Enrolled',
    'Asian Enrolled',
    'Black/African-American Enrolled',
    'Economically Disadvantaged Enrolled',
    'English Learners Enrolled',
    'Hispanic/Latino of Any Race Enrolled',
    'Homeless Enrolled',
    'Overage Enrolled',
    'Students with Disabilities Enrolled'
]

replacements = {
    '<1': 0.5,
    '<0.1': 0.05,
    '<5': 2.5,
    '>95': 97.5,
    'n<10': np.nan,
    'DS': np.nan
}




# summary function

def make_summary(data, variables, cluster_col = 'cluster'):
    summaries = []

    for var in variables:
        summary = (
            data.groupby(cluster_col)[var]
            .agg(['mean', 'median', 'std', 'count'])
            .reset_index()
        )

        summary['variables'] = var
        summaries.append(summary)
    
    return pd.concat(summaries, ignore_index=True)[[
        cluster_col, 'variables', 'mean', 'median', 'std', 'count'
    ]]


# clustering function

def run_clustering(data_path, min_clusters = 3, max_clusters = 10):
    schools_og = pd.read_csv(data_path)

    # Remove duplicated categorical variable not used in analysis
    schools_og = schools_og[
    schools_og['variable'] != 'Public charter'
    ].copy()

    # Reshape data into wide format
    schools_wide = schools_og.pivot(
    index='school_code',
    columns='variable',
    values='percent'
    ).reset_index()

    schools_numeric = schools_wide.copy()
    variable_cols = schools_numeric.columns.drop('school_code')

    for col in variable_cols:
        schools_numeric[col] = (
                schools_numeric[col]
                .replace(replacements)
            )
        schools_numeric[col] = pd.to_numeric(
                schools_numeric[col],
                errors='coerce'
            )

    missing_values = [
        v for v in demographic_vars + outcome_vars if v not in schools_numeric.columns
        if v not in schools_numeric.columns
    ]

    if missing_values:
        raise ValueError(f"The following variables are missing from the dataset: {', '.join(missing_values)}")


    demographic_vars_model = [
        v for v in demographic_vars 
        if v != 'Military Connected Enrolled' 
    ]

    demographics = schools_numeric[demographic_vars_model].copy()

    # impute missing values with median

    demographics = demographics.fillna(demographics.median())

    if demographics.isna().any().any():
        raise ValueError(
            "One or more demographic variables contain only missing values."
        )

  # transform

    features_to_transform = [
      v for v in skewed_features
      if v in demographics.columns
  ]

    transformer = PowerTransformer(method = 'yeo-johnson')
    demographics[features_to_transform] = transformer.fit_transform(demographics[features_to_transform])

    # standardize

    scaler = StandardScaler()
    demographics_scaled = pd.DataFrame(scaler.fit_transform(demographics), columns = demographics.columns)

    # run clustering + silhoutte scores


    silhouette_results = []

    max_k = min(max_clusters, len(demographics_scaled) - 1)

    for k in range(min_clusters, max_k + 1):

        model = AgglomerativeClustering(
            n_clusters=k,
            linkage='ward'
        )

        labels = model.fit_predict(demographics_scaled)

        score = silhouette_score(
            demographics_scaled,
            labels
        )

        silhouette_results.append({
            'n_clusters': k,
            'silhouette_score': score
        })

    silhouette_results = pd.DataFrame(silhouette_results)

    # Select the number of clusters with the highest score

    best_k = int(
        silhouette_results.loc[
            silhouette_results['silhouette_score'].idxmax(),
            'n_clusters'
        ]
    )

    best_silhouette = silhouette_results['silhouette_score'].max()

    agg_clustering = AgglomerativeClustering(
        n_clusters=best_k,
        linkage='ward'
    )

    labels = agg_clustering.fit_predict(
        demographics_scaled
    )

    # Number clusters starting at 1

    schools_numeric['cluster'] = labels + 1


    cluster_sizes = (
        schools_numeric['cluster']
        .value_counts()
        .sort_index()
        .rename_axis('cluster')
        .reset_index(name='n_schools')
    )


    demographic_summary = make_summary(
        schools_numeric,
        demographic_vars_model
    )


    outcome_summary = make_summary(
        schools_numeric,
        outcome_vars
    )



    kruskal_results = []

    for outcome in outcome_vars:

        groups = [
            group[outcome].dropna().values
            for _, group in schools_numeric.groupby('cluster')
        ]

        groups = [g for g in groups if len(g) > 0]

        if len(groups) >= 2:

            statistic, p_value = kruskal(*groups)

        else:

            statistic, p_value = np.nan, np.nan

        kruskal_results.append({
            'outcome': outcome,
            'H_statistic': statistic,
            'p_value': p_value
        })

    kruskal_results = pd.DataFrame(kruskal_results)

  

    zscore_columns = []

    for outcome in outcome_vars:

        cluster_mean = (
            schools_numeric.groupby('cluster')[outcome]
            .transform('mean')
        )

        cluster_std = (
            schools_numeric.groupby('cluster')[outcome]
            .transform('std')
        )

        zscore_col = f'{outcome}_zscore'

        schools_numeric[zscore_col] = (
            schools_numeric[outcome] - cluster_mean
        ) / cluster_std.replace(0, np.nan)

        zscore_columns.append(zscore_col)

    # Overall absolute difference from cluster averages

    schools_numeric['overall_difference'] = (
        schools_numeric[zscore_columns]
        .abs()
        .sum(axis=1, min_count=1)
    )

    # Account for outcomes where lower values are better

    lower_is_better = [
        'Chronically Absent (K-12)',
        'Chronically Truant (Compulsory Age)'
    ]

    performance_scores = schools_numeric[zscore_columns].copy()

    for outcome in lower_is_better:

        col = f'{outcome}_zscore'

        performance_scores[col] = -performance_scores[col]

    schools_numeric['overall_performance'] = (
        performance_scores.mean(axis=1)
    )

    return {
    'schools': schools_numeric,
    'demographic_summary': demographic_summary,
    'outcome_summary': outcome_summary,
    'cluster_sizes': cluster_sizes,
    'kruskal_results': kruskal_results,
    'silhoutte': best_silhouette,
    'silhouette_results': silhouette_results,
    'n_clusters': best_k,
    'demographics_scaled': demographics_scaled
}



