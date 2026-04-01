import pandas as pd


def dataframe_from_dict(data: dict, columns: list[str]) -> pd.DataFrame:
    """Create a DataFrame from a dictionary with tuple keys and Series values.

    Each dictionary entry is expanded into rows where the tuple strings fill
    the leading columns, the Series values fill the last column, and the
    Series index becomes the DataFrame index.

    Args:
        data: Dictionary where keys are tuples of strings and values are
              pandas Series.
        columns: List of column names for the resulting DataFrame.
                 The first len(tuple) names correspond to the tuple elements,
                 and the last name corresponds to the Series values.

    Returns:
        DataFrame indexed by the Series index.

    Example:
        >>> idx = pd.Index([2020, 2021, 2022], name="year")
        >>> data = {
        ...     ("US", "revenue"): pd.Series([100, 200, 300], index=idx),
        ...     ("UK", "cost"):    pd.Series([50, 80, 120], index=idx),
        ... }
        >>> df = dataframe_from_dict(data, columns=["country", "type", "amount"])
        >>> print(df)
              country     type  amount
        year
        2020       US  revenue     100
        2021       US  revenue     200
        2022       US  revenue     300
        2020       UK     cost      50
        2021       UK     cost      80
        2022       UK     cost     120
    """
    if not data:
        return pd.DataFrame(columns=columns)

    rows = []
    for key, series in data.items():
        for idx_val, val in series.items():
            rows.append((*key, val, idx_val))

    df = pd.DataFrame(rows, columns=[*columns, "__index__"])
    df = df.set_index("__index__")
    df.index.name = next(iter(data.values())).index.name
    return df
