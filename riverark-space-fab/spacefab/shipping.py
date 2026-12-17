"""Shipping rate calculator, combined-box packer, and carrier tracking URLs."""

from __future__ import annotations

from typing import Any, Dict, List

BOX_TARE_GRAMS = 95.0
FREE_GROUND_THRESHOLD_USD = 75.0

BOX_TIERS: List[Dict[str, Any]] = [
    {
        "id": "poly_mailer",
        "label": "Padded Poly Mailer (9x6x2 in)",
        "max_volume_cm3": 220.0,
        "max_grams": 220.0,
        "tare_grams": 38.0,
        "surcharge_usd": 0.0,
    },
    {
        "id": "small_box",
        "label": "Small Parcel Box (7x5x4 in)",
        "max_volume_cm3": 950.0,
        "max_grams": 750.0,
        "tare_grams": 95.0,
        "surcharge_usd": 0.0,
    },
    {
        "id": "medium_box",
        "label": "Medium Parcel Box (10x8x5 in)",
        "max_volume_cm3": 3200.0,
        "max_grams": 2200.0,
        "tare_grams": 155.0,
        "surcharge_usd": 1.75,
    },
    {
        "id": "large_box",
        "label": "Large Parcel Box (14x10x6 in)",
        "max_volume_cm3": 999999.0,
        "max_grams": 999999.0,
        "tare_grams": 240.0,
        "surcharge_usd": 3.50,
    },
]

SHIPPING_METHODS: Dict[str, Dict[str, Any]] = {
    "usps_ground": {
        "id": "usps_ground",
        "carrier": "USPS",
        "label": "USPS Ground Advantage",
        "eta": "3-5 business days",
        "base_usd": 5.25,
        "per_100g_usd": 0.45,
        "tracking_url": "https://tools.usps.com/go/TrackConfirmAction?tLabels={tracking}",
    },
    "usps_priority": {
        "id": "usps_priority",
        "carrier": "USPS",
        "label": "USPS Priority Mail",
        "eta": "2-3 business days",
        "base_usd": 9.50,
        "per_100g_usd": 0.65,
        "tracking_url": "https://tools.usps.com/go/TrackConfirmAction?tLabels={tracking}",
    },
    "ups_ground": {
        "id": "ups_ground",
        "carrier": "UPS",
        "label": "UPS Ground",
        "eta": "2-4 business days",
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


def select_box_tier(total_volume_cm3: float, total_filament_grams: float) -> Dict[str, Any]:
    """Select the smallest shipping parcel container that fits the packed print volume & weight."""
    # Account for 1.8x packing air/padding overhead around printed parts
    packed_vol = float(total_volume_cm3) * 1.8
    grams = float(total_filament_grams)
    for tier in BOX_TIERS:
        if packed_vol <= tier["max_volume_cm3"] and grams <= tier["max_grams"]:
            return dict(tier)
    return dict(BOX_TIERS[-1])


def quote_shipping_options(
    filament_grams: float,
    total_volume_cm3: float = 0.0,
    subtotal_usd: float = 0.0,
) -> List[Dict[str, Any]]:
    box = select_box_tier(total_volume_cm3 or (filament_grams * 0.9), filament_grams)
    tare = BOX_TARE_GRAMS if total_volume_cm3 <= 0 else float(box["tare_grams"])
    surcharge = 0.0 if total_volume_cm3 <= 0 else float(box["surcharge_usd"])
    parcel_grams = max(50.0, float(filament_grams) + tare)
    weight_blocks = max(0.0, (parcel_grams - 150.0) / 100.0)
    qualifies_free_ground = subtotal_usd >= FREE_GROUND_THRESHOLD_USD

    options: List[Dict[str, Any]] = []
    for key, cfg in SHIPPING_METHODS.items():
        if key == "local_pickup":
            price = 0.0
        else:
            price = round(cfg["base_usd"] + surcharge + weight_blocks * cfg["per_100g_usd"], 2)
            if key == "usps_ground" and qualifies_free_ground:
                price = 0.0
        options.append(
            {
                "id": key,
                "carrier": cfg["carrier"],
                "label": cfg["label"],
                "eta": cfg["eta"],
                "price_usd": price,
                "parcel_grams": round(parcel_grams, 0),
                "box_tier": box["id"],
                "box_label": box["label"],
                "free_applied": key == "usps_ground" and qualifies_free_ground,
            }
        )
    return options


def quote_combined_cart_shipping(
    line_items: List[Dict[str, Any]],
    shipping_method: str = "usps_ground",
    print_subtotal_usd: float = 0.0,
) -> Dict[str, Any]:
    """Calculate single-box combined shipping + savings vs shipping every item separately."""
    total_grams = sum(float(x.get("grams", 0.0)) for x in line_items)
    total_vol = sum(float(x.get("volume_cm3", 0.0)) for x in line_items)
    total_units = sum(max(1, int(x.get("quantity", 1))) for x in line_items)

    box = select_box_tier(total_vol or (total_grams * 0.9), total_grams)
    options = quote_shipping_options(
        filament_grams=total_grams,
        total_volume_cm3=total_vol or (total_grams * 0.9),
        subtotal_usd=print_subtotal_usd,
    )
    opt_map = {o["id"]: o for o in options}
    selected = opt_map.get(shipping_method) or opt_map["usps_ground"]

    # Baseline cost if each cart line were shipped in its own separate box
    separate_ship_usd = 0.0
    for item in line_items:
        item_opts = {o["id"]: o for o in quote_shipping_options(float(item.get("grams", 0.0)))}
        sep_opt = item_opts.get(shipping_method) or item_opts["usps_ground"]
        separate_ship_usd += float(sep_opt["price_usd"])
    # Also count extra handling ($3.50/box) saved when bundling >1 item into 1 box
    extra_boxes_saved = max(0, len(line_items) - 1)
    handling_saved = round(extra_boxes_saved * 3.50, 2)
    shipping_saved = round(max(0.0, separate_ship_usd - float(selected["price_usd"])), 2)
    combined_savings_usd = round(shipping_saved + handling_saved, 2)

    free_remaining = round(max(0.0, FREE_GROUND_THRESHOLD_USD - print_subtotal_usd), 2)
    return {
        "box_tier": box["id"],
        "box_label": box["label"],
        "total_filament_grams": round(total_grams, 1),
        "total_volume_cm3": round(total_vol, 1),
        "parcel_grams": selected["parcel_grams"],
        "total_units": total_units,
        "selected": selected,
        "options": options,
        "separate_shipping_usd": round(separate_ship_usd, 2),
        "shipping_savings_usd": shipping_saved,
        "handling_savings_usd": handling_saved,
        "combined_savings_usd": combined_savings_usd,
        "free_ground_threshold_usd": FREE_GROUND_THRESHOLD_USD,
        "free_ground_remaining_usd": free_remaining,
        "free_ground_unlocked": free_remaining <= 0.0,
    }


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
