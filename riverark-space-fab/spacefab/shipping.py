"""Shipping rate calculator, carrier tracking URLs, and packing-slip formatting."""

from __future__ import annotations

from typing import Any, Dict, List

BOX_TARE_GRAMS = 95.0

SHIPPING_METHODS: Dict[str, Dict[str, Any]] = {
    "usps_ground": {
        "id": "usps_ground",
        "carrier": "USPS",
        "label": "USPS Ground Advantage",
        "eta": "3–5 business days",
        "base_usd": 5.25,
        "per_100g_usd": 0.45,
        "tracking_url": "https://tools.usps.com/go/TrackConfirmAction?tLabels={tracking}",
    },
    "usps_priority": {
        "id": "usps_priority",
        "carrier": "USPS",
        "label": "USPS Priority Mail",
        "eta": "2–3 business days",
        "base_usd": 9.50,
        "per_100g_usd": 0.65,
        "tracking_url": "https://tools.usps.com/go/TrackConfirmAction?tLabels={tracking}",
    },
    "ups_ground": {
        "id": "ups_ground",
        "carrier": "UPS",
        "label": "UPS Ground",
        "eta": "2–4 business days",
        "base_usd": 8.75,
        "per_100g_usd": 0.50,
        "tracking_url": "https://www.ups.com/track?tracknum={tracking}",
    },
    "local_pickup": {
        "id": "local_pickup",
        "carrier": "LOCAL",
        "label": "Local Maker Pickup",
        "eta": "Ready upon print completion",
        "base_usd": 0.0,
        "per_100g_usd": 0.0,
        "tracking_url": "",
    },
}


def quote_shipping_options(filament_grams: float) -> List[Dict[str, Any]]:
    parcel_grams = max(50.0, float(filament_grams) + BOX_TARE_GRAMS)
    weight_blocks = max(0.0, (parcel_grams - 150.0) / 100.0)
    options: List[Dict[str, Any]] = []
    for key, cfg in SHIPPING_METHODS.items():
        price = round(cfg["base_usd"] + weight_blocks * cfg["per_100g_usd"], 2)
        options.append(
            {
                "id": key,
                "carrier": cfg["carrier"],
                "label": cfg["label"],
                "eta": cfg["eta"],
                "price_usd": price,
                "parcel_grams": round(parcel_grams, 0),
            }
        )
    return options


def get_shipping_price(method_id: str, filament_grams: float) -> Dict[str, Any]:
    opts = {o["id"]: o for o in quote_shipping_options(filament_grams)}
    return opts.get(method_id) or opts["usps_ground"]


def carrier_tracking_url(carrier: str, tracking_number: str) -> str:
    if not tracking_number:
        return ""
    c = (carrier or "").upper()
    if c == "USPS":
        return f"https://tools.usps.com/go/TrackConfirmAction?tLabels={tracking_number}"
    if c == "UPS":
        return f"https://www.ups.com/track?tracknum={tracking_number}"
    if c == "FEDEX":
        return f"https://www.fedex.com/fedextrack/?trknbr={tracking_number}"
    return ""
