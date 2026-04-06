def filter_dict_keys_by_last_string(data, match_string):
    """Filter dictionary keys where the last element of the tuple key matches the given string.

    Args:
        data: Dictionary with tuple-of-3-strings keys.
        match_string: String to match against the last element of each key.

    Returns:
        Dictionary containing only entries whose key's last element equals match_string.
    """
    return {key: value for key, value in data.items() if key[2] == match_string}
