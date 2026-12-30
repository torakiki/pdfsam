/*
 * Created on 20 giu 2016
 * Copyright 2017 by Sober Lemur S.r.l. (info@soberlemur.com).
 * This file is part of Sejda.
 *
 * Sejda is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Affero General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * Sejda is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Affero General Public License for more details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with Sejda.  If not, see <http://www.gnu.org/licenses/>.
 */
package org.pdfsam.model.task;

import jakarta.validation.Valid;
import jakarta.validation.constraints.NotEmpty;
import jakarta.validation.constraints.NotNull;
import org.apache.commons.lang3.builder.EqualsBuilder;
import org.apache.commons.lang3.builder.HashCodeBuilder;
import org.apache.commons.lang3.builder.ToStringBuilder;
import org.sejda.commons.collection.NullSafeSet;
import org.sejda.model.input.PdfSource;
import org.sejda.model.pdf.page.PagesSelection;
import org.sejda.model.pdf.page.PredefinedSetOfPages;
import org.sejda.model.rotation.Rotation;

import java.util.Arrays;
import java.util.List;
import java.util.Set;

import static java.util.Objects.requireNonNull;
import static java.util.Optional.ofNullable;

/**
 * Input source for a rotation task
 *
 * @author Andrea Vacondio
 */
public class PdfRotationInput implements PagesSelection {

    @Valid
    @NotNull
    public final PdfSource<?> source;
    @Valid
    @NotNull
    public final Rotation rotation;
    @Valid
    private final Rotation evenPageRotation;
    @Valid
    @NotEmpty
    private final Set<PagesSelection> pageSelection = new NullSafeSet<>();

    /**
     * @param pages the pages selection to apply the rotation. If no page selection is specified, all pages are rotated
     */
    public PdfRotationInput(PdfSource<?> source, Rotation rotation, PagesSelection... pages) {
        this(source, rotation, pages, null);
    }

    /**
     * Creates an input with different rotations for odd and even pages, using one-based document page numbers.
     * The page selection restricts which pages are rotated; an empty selection means all pages.
     */
    public static PdfRotationInput alternating(PdfSource<?> source, Rotation oddPageRotation, Rotation evenPageRotation,
            PagesSelection... pages) {
        return new PdfRotationInput(source, oddPageRotation, pages,
                requireNonNull(evenPageRotation, "An even page rotation is expected"));
    }

    private PdfRotationInput(PdfSource<?> source, Rotation rotation, PagesSelection[] pages, Rotation evenPageRotation) {
        requireNonNull(rotation, "A rotation is expected");
        requireNonNull(source, "A valid source is expected");
        this.source = source;
        this.rotation = rotation;
        this.evenPageRotation = evenPageRotation;
        this.pageSelection.addAll(ofNullable(pages).filter(p -> p.length > 0).map(Arrays::asList)
                .orElseGet(() -> List.of(PredefinedSetOfPages.ALL_PAGES)));
    }

    /**
     * @return the rotation for a selected, one-based document page number
     */
    public Rotation rotationForPage(int page) {
        return evenPageRotation != null && page % 2 == 0 ? evenPageRotation : rotation;
    }

    @Override
    public Set<Integer> getPages(int totalNumberOfPage) {
        Set<Integer> set = new NullSafeSet<>();
        pageSelection.stream().flatMap(s -> s.getPages(totalNumberOfPage).stream()).forEach(set::add);
        return set;
    }

    @Override
    public String toString() {
        return new ToStringBuilder(this).append("source", source).append("pageSelection", pageSelection)
                .append("rotation", rotation).append("evenPageRotation", evenPageRotation).toString();
    }

    @Override
    public int hashCode() {
        return new HashCodeBuilder().append(source).append(pageSelection).append(rotation).append(evenPageRotation)
                .toHashCode();
    }

    @Override
    public boolean equals(Object other) {
        if (this == other) {
            return true;
        }
        if (!(other instanceof PdfRotationInput input)) {
            return false;
        }
        return new EqualsBuilder().append(source, input.source).append(rotation, input.rotation)
                .append(evenPageRotation, input.evenPageRotation).append(pageSelection, input.pageSelection).isEquals();
    }
}
